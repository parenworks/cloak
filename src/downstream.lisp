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
   (lock :initform (bt:make-lock "client-lock") :accessor client-lock)
   ;; Callbacks
   (message-handler :initarg :message-handler :accessor client-message-handler
                    :initform nil)
   (disconnect-handler :initarg :disconnect-handler :accessor client-disconnect-handler
                       :initform nil))
  (:documentation "An IRC client connected to the bouncer."))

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
  ;; EOF and service shutdown may race. Only one caller owns the detach.
  (multiple-value-bind (stream socket handler)
      (bt:with-lock-held ((client-lock client))
        (values (shiftf (client-stream client) nil)
                (shiftf (client-socket client) nil)
                (shiftf (client-disconnect-handler client) nil)))
    (when stream (ignore-errors (close stream)))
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
      (cloak-log "[CLoak] Client read error: ~a~%" e)))
  (client-disconnect client))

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

(defun start-listener (host port &key tls-cert tls-key
                                      on-connect)
  "Start listening for IRC client connections on HOST:PORT.
ON-CONNECT is called with each new downstream-client."
  (cloak-log "[CLoak] Starting listener on ~a:~d~a~%"
          host port (if tls-cert " (TLS)" ""))
  (let ((sock (iolib:make-socket :connect :passive
                                 :address-family :internet
                                 :type :stream
                                 :external-format '(:utf-8 :eol-style :crlf)
                                 :ipv6 nil)))
    (setf (iolib:socket-option sock :reuse-address) t)
    (iolib:bind-address sock
                        (if (string= host "0.0.0.0")
                            iolib:+ipv4-unspecified+
                            (iolib:lookup-hostname host))
                        :port port)
    (iolib:listen-on sock :backlog 5)
    (setf *listener-socket* sock)
    (setf *listener-thread*
          (bt:make-thread
           (lambda ()
             (listener--accept-loop *listener-socket*
                                    :tls-cert tls-cert
                                    :tls-key tls-key
                                    :on-connect on-connect))
           :name "cloak-listener"))))

(defun stop-listener ()
  "Stop the client listener."
  (when *listener-socket*
    (ignore-errors (close *listener-socket*))
    (setf *listener-socket* nil))
  (cloak-log "[CLoak] Listener stopped~%"))

(defun listener--accept-loop (server-socket &key tls-cert tls-key on-connect)
  "Accept loop for incoming IRC client connections."
  (let ((ssl-ctx (when tls-cert
                   ;; Build a context with the FULL chain so clients receive the
                   ;; intermediate cert(s). :certificate (SSL_use_certificate_file)
                   ;; sends only the leaf, which breaks verification for clients
                   ;; that don't already have the intermediate cached.
                   (cl+ssl:make-context
                    :certificate-chain-file tls-cert
                    :private-key-file tls-key
                    :verify-mode cl+ssl:+ssl-verify-none+))))
   (handler-case
      (loop while server-socket
            for client-sock = (handler-case
                                  (iolib:accept-connection server-socket :wait t)
                                (error (e)
                                  (cloak-log "[CLoak] Accept wait error: ~a~%" e)
                                  nil))
            when client-sock
              do (handler-case
                     (let* ((stream (if ssl-ctx
                                       (cl+ssl:with-global-context (ssl-ctx)
                                         (cl+ssl:make-ssl-server-stream
                                          (iolib:socket-os-fd client-sock)
                                          :external-format '(:utf-8 :eol-style :crlf)))
                                       client-sock))
                            (client (make-instance 'downstream-client
                                      :socket client-sock
                                      :stream stream)))
                       (cloak-log "[CLoak] Client connected from ~a~%"
                               (iolib:remote-host client-sock))
                       ;; Start client read thread
                       (setf (client-read-thread client)
                             (bt:make-thread
                              (lambda () (client--read-loop client))
                              :name "cloak-client"))
                       ;; Notify bouncer
                       (when on-connect
                         (funcall on-connect client)))
                   (error (e)
                     (cloak-log "[CLoak] Accept error: ~a~%" e)
                     (ignore-errors (close client-sock)))))
    (error (e)
      (cloak-log "[CLoak] Listener error: ~a~%" e)))))
