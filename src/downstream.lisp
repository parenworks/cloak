;;;; downstream.lisp - Downstream client connections for CLoak
;;;; Accepts IRC client connections and handles authentication/routing.

(in-package #:cloak.downstream)

;;; --- Downstream Client ---

(defclass downstream-client ()
  ((socket :initarg :socket :accessor client-socket)
   (stream :initarg :stream :accessor client-stream)
   (nick :initform nil :accessor client-nick)
   (user :initform nil :accessor client-user)
   (ident :initform nil :accessor client-ident
          :documentation "The username from the IRC USER command. Used to distinguish clients.")
   (authenticated-p :initform nil :accessor client-authenticated-p)
   (network :initform nil :accessor client-network
            :documentation "Which upstream network this client is attached to.")
   (last-playback :initform 0 :accessor client-last-playback
                  :documentation "Universal time of last buffer playback.")
   (caps :initform nil :accessor client-caps
         :documentation "IRCv3 capabilities the client successfully negotiated (e.g. server-time, batch).")
   (cap-negotiating-p :initform nil :accessor client-cap-negotiating-p
                      :documentation "T while the client is mid CAP negotiation (between CAP LS and CAP END).")
   (user-received-p :initform nil :accessor client-user-received-p
                    :documentation "T once the USER command has been received; auth completes once CAP negotiation also ends.")
   (read-thread :initform nil :accessor client-read-thread)
   (setup-deadline :initform nil :accessor client-setup-deadline)
   (setup-phase :initform :handshake :accessor client-setup-phase)
   (attached-at :initform nil :accessor client-attached-at)
   (lock :initform (bt:make-lock "client-lock") :accessor client-lock)
   ;; Callbacks
   (message-handler :initarg :message-handler :accessor client-message-handler
                    :initform nil)
   (disconnect-handler :initarg :disconnect-handler :accessor client-disconnect-handler
                       :initform nil))
  (:documentation "An IRC client connected to the bouncer."))

;;; --- Pending client setup ---

(defparameter *max-pending-clients* 32)
(defparameter *handshake-seconds* 10)
(defparameter *registration-seconds* 30)
(defvar *pending-clients* nil)
(defvar *pending-lock* (bt:make-lock "pending downstream clients"))
(defvar *expired-handshakes* 0)
(defvar *expired-registrations* 0)
(defvar *at-capacity* 0)
(defvar *last-accepted* nil)
(defvar *last-poll* nil)
(defvar *bound-address* nil)

(defun setup-deadline (seconds)
  (+ (get-internal-real-time) (* seconds internal-time-units-per-second)))

(defun client-complete-registration (client)
  "Claim CLIENT for the bouncer unless shutdown or expiry won the race."
  (bt:with-lock-held (*pending-lock*)
    (unless (eq :expired (client-setup-deadline client))
      (setf *pending-clients* (delete client *pending-clients*)
            (client-setup-deadline client) nil
            (client-attached-at client) (get-universal-time)
            (client-authenticated-p client) t))))

(defun expire-pending-clients (&key all)
  ;; Interrupt I/O, not Lisp threads. Only the owner closes the SSL stream
  ;; and descriptor. The lock prevents shutdown racing a recycled fd.
  (bt:with-lock-held (*pending-lock*)
    (let ((now (get-internal-real-time)))
      (dolist (client *pending-clients*)
        (let ((deadline (client-setup-deadline client)))
          (when (and (numberp deadline) (or all (<= deadline now)))
            (unless all
              (if (eq :handshake (client-setup-phase client))
                  (progn (incf *expired-handshakes*)
                         (cloak.operations:record-event :listener "TLS handshake expired"))
                  (progn (incf *expired-registrations*)
                         (cloak.operations:record-event :listener "IRC registration expired"))))
            (setf (client-setup-deadline client) :expired)
            (ignore-errors
              (iolib:shutdown (client-socket client) :read t :write t)))))
      (when all (mapcar #'client-read-thread *pending-clients*)))))

;;; --- Client Send ---

(defun client-send (client raw-line)
  "Send RAW-LINE to CLIENT."
  (handler-case
      (bt:with-lock-held ((client-lock client))
        (when (client-stream client)
          (write-string raw-line (client-stream client))
          (write-char #\Return (client-stream client))
          (write-char #\Newline (client-stream client))
          (force-output (client-stream client))))
    (error () (client-disconnect client))))

(defun client-disconnect (client)
  "Disconnect CLIENT cleanly."
  (bt:with-lock-held (*pending-lock*)
    (setf *pending-clients* (delete client *pending-clients*)))
  ;; EOF and service shutdown may race. Only one caller owns the detach.
  (multiple-value-bind (stream socket handler)
      (bt:with-lock-held ((client-lock client))
        (values (shiftf (client-stream client) nil)
                (shiftf (client-socket client) nil)
                (shiftf (client-disconnect-handler client) nil)))
    (when stream (ignore-errors (close stream :abort (not (client-authenticated-p client)))))
    (when (and socket (not (eq stream socket))) (ignore-errors (close socket)))
    (when handler (funcall handler client))))

;;; --- Client Read Loop ---

(defun client--read-loop (client)
  "Read and dispatch messages from an IRC client."
  (handler-case
      (loop while (client-stream client)
            for line = (handler-case
                           (read-line (client-stream client) nil nil)
                         (error () nil))
            while line
            do (let ((trimmed (string-right-trim '(#\Return #\Newline) line)))
                 (when (plusp (length trimmed))
                   (client--handle-line client trimmed))))
    (error (e)
      (cloak-log "[CLoak] Client read error: ~a~%" e))))

(defun client--handle-line (client line)
  "Parse and handle a raw IRC LINE from a client."
  (let ((msg (parse-message line)))
    (cond
      ;; Pre-auth: collect PASS, NICK, USER
      ((not (client-authenticated-p client))
       (client--handle-registration client msg line))
      ;; Post-auth: forward to bouncer
      ((client-message-handler client)
       (funcall (client-message-handler client) client line msg)))))

(defun client--handle-registration (client msg line)
  "Handle registration messages (PASS/NICK/USER) from CLIENT."
  (let ((command (cloak.protocol:irc-message-command msg)))
    (cond
      ((string= command "PASS")
       ;; Store password for auth check; format: user/network:password
       (setf (slot-value client 'user)
             (first (cloak.protocol:irc-message-params msg))))
      ((string= command "NICK")
       (setf (client-nick client)
             (first (cloak.protocol:irc-message-params msg))))
      ((string= command "USER")
       ;; Store the ident (username from USER command) for per-client tracking
       (let ((ident (first (cloak.protocol:irc-message-params msg))))
         (when ident
           (setf (client-ident client) ident)))
       ;; USER received - try to authenticate
       (when (client-message-handler client)
         (funcall (client-message-handler client) client line msg)))
      ((string= command "CAP")
       ;; Forward CAP negotiation
       (when (client-message-handler client)
         (funcall (client-message-handler client) client line msg)))
      ((string= command "QUIT")
       (client-disconnect client)))))

;;; --- Listener ---

(defvar *listener-socket* nil)
(defvar *listener-thread* nil)
(defvar *listener-context* nil)

(defun listener-snapshot ()
  "Report accept-loop progress separately from socket binding and external TLS."
  (bt:with-lock-held (*pending-lock*)
    (let* ((thread *listener-thread*)
           (alive (and thread (bt:thread-alive-p thread)))
           (fresh (and *last-poll*
                       (< (- (get-internal-real-time) *last-poll*)
                          (* 4 internal-time-units-per-second)))))
      (list :address *bound-address* :tls (not (null *listener-context*))
            :state (cond ((not (and *listener-socket* alive)) :stopped)
                         ((not fresh) :stalled)
                         ((>= (length *pending-clients*) *max-pending-clients*) :full)
                         (t :polling))
            :limit *max-pending-clients* :pending (length *pending-clients*)
            :handshakes (count :handshake *pending-clients* :key #'client-setup-phase)
            :last *last-accepted* :rejected *at-capacity*
            :tls-timeouts *expired-handshakes* :irc-timeouts *expired-registrations*))))

(defun serve-client (client context on-connect)
  "Run setup and subsequent reads on the same client thread."
  (unwind-protect
       (handler-case
           (let ((socket (client-socket client)))
             (setf (client-stream client)
                   (if context
                       (cl+ssl:with-global-context (context)
                         (cl+ssl:make-ssl-server-stream
                          (iolib:socket-os-fd socket)
                          :external-format '(:utf-8 :eol-style :crlf)))
                       socket))
             (bt:with-lock-held (*pending-lock*)
               (when (eq :expired (client-setup-deadline client))
                 (return-from serve-client))
               (setf (client-setup-phase client) :registration
                     (client-setup-deadline client) (setup-deadline *registration-seconds*)))
             (cloak-log "[CLoak] Client connected from ~a~%" (iolib:remote-host socket))
             ;; Install the registration handler before reading pipelined input.
             (when on-connect (funcall on-connect client))
             (when (client-stream client) (client--read-loop client)))
         (error (e)
           (cloak-log "[CLoak] Client setup failed: ~a~%" (type-of e))))
    (client-disconnect client)))

(defun start-client-worker (socket context on-connect)
  (let ((client (make-instance 'downstream-client :socket socket :stream nil)))
    (unwind-protect
         (progn
           (bt:with-lock-held (*pending-lock*)
             (setf *last-accepted* (get-universal-time))
             (when (>= (length *pending-clients*) *max-pending-clients*)
               (incf *at-capacity*)
               (return-from start-client-worker))
             (setf (client-setup-deadline client) (setup-deadline *handshake-seconds*))
             (push client *pending-clients*))
           (setf (client-read-thread client)
                 (bt:make-thread (lambda () (serve-client client context on-connect))
                                 :name "cloak-client")))
      (unless (client-read-thread client) (client-disconnect client)))))

(defun listener--accept-loop (socket context on-connect)
  (loop while (eq socket *listener-socket*)
        do (expire-pending-clients)
           (handler-case
               (let ((peer (iolib:accept-connection socket :wait 1)))
                 (bt:with-lock-held (*pending-lock*)
                   (setf *last-poll* (get-internal-real-time)))
                 (when peer (start-client-worker peer context on-connect)))
             (error (e)
               (cloak-log "[CLoak] Accept error: ~a~%" e)
               (sleep 0.1)))))

(defun start-listener (host port &key tls-cert tls-key
                                      on-connect)
  "Start listening for IRC client connections on HOST:PORT.
ON-CONNECT is called with each new downstream-client."
  (cloak-log "[CLoak] Starting listener on ~a:~d~a~%"
          host port (if tls-cert " (TLS)" ""))
  (when *listener-socket* (error "CLoak listener already running"))
  (let ((sock (iolib:make-socket :connect :passive
                                 :address-family :internet
                                 :type :stream
                                 :external-format '(:utf-8 :eol-style :crlf)
                                 :ipv6 nil)))
    (unwind-protect
         (progn
           ;; Load the full certificate chain before advertising readiness.
           (when tls-cert
             (setf *listener-context*
                   (cl+ssl:make-context :certificate-chain-file tls-cert
                                        :private-key-file tls-key
                                        :verify-mode cl+ssl:+ssl-verify-none+)))
           (setf (iolib:socket-option sock :reuse-address) t)
           (iolib:bind-address sock
                               (if (string= host "0.0.0.0")
                                   iolib:+ipv4-unspecified+
                                   (iolib:lookup-hostname host))
                               :port port)
           (iolib:listen-on sock :backlog 128)
           (setf *bound-address* (format nil "~a:~d" host port)
                 *last-poll* (get-internal-real-time))
           (cloak.operations:record-event :listener "Listener started" *bound-address*)
           (setf *listener-socket* sock
                 *listener-thread*
                 (bt:make-thread
                  (lambda () (listener--accept-loop sock *listener-context* on-connect))
                  :name "cloak-listener")))
      (unless *listener-thread*
        (setf *listener-socket* nil)
        (ignore-errors (close sock))
        (when *listener-context* (cl+ssl:ssl-ctx-free (shiftf *listener-context* nil)))))))

(defun stop-listener ()
  "Stop the client listener."
  (let ((socket (shiftf *listener-socket* nil)))
    (when socket
      (bt:join-thread (shiftf *listener-thread* nil))
      (close socket)
      (dolist (worker (expire-pending-clients :all t))
        (bt:join-thread worker))
      (when *listener-context*
        (cl+ssl:ssl-ctx-free (shiftf *listener-context* nil)))))
  (cloak-log "[CLoak] Listener stopped~%"))
