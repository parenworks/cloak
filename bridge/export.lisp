;;;; Only the bouncer side has access to IRC. The socket never reads requests.
(in-package #:cloak.bridge)

(defclass history-module (cloak.modules:module)
  ((listener :accessor listener)
   (worker :accessor worker)
   (path :accessor path)
   (running :initform nil :accessor running)))

(defun allowed-target-p (name)
  (and (<= 2 (length name) 64)
       (find (char name 0) "#@")
       (every (lambda (c) (or (alphanumericp c) (find c "-_."))) (subseq name 1))
       (not (member name '("@nickserv" "@chanserv" "@operserv" "@memoserv"
                           "@hostserv" "@botserv" "@q" "@authserv")
                    :test #'string-equal))))

(defun scope (bouncer)
  (let* ((user (uiop:getenv "CLOAK_BRIDGE_USER"))
         (network (uiop:getenv "CLOAK_BRIDGE_NETWORK"))
         (targets (remove "" (uiop:split-string (or (uiop:getenv "CLOAK_BRIDGE_TARGETS") "")
                                                :separator '(#\Space)) :test #'equal))
         (config (cloak.bouncer:bouncer-config bouncer)))
    ;; Buffer keys use slash delimiters. Reject ambiguous configurations.
    (unless (and (plusp (length user)) (plusp (length network))
                 (loop for u in (cloak.config:config-users config)
                       never (or (find #\/ (cloak.config:user-name u))
                                 (some (lambda (n) (find #\/ (cloak.config:network-name n)))
                                       (cloak.config:user-networks u))))
                 (let ((u (cloak.config:find-user user config))
                       (n (cloak.config:find-network user network config)))
                   (and u n (equal user (cloak.config:user-name u))
                        (equal network (cloak.config:network-name n))))
                 (<= 1 (length targets) 8)
                 (every #'allowed-target-p targets))
      (error "Configure one CLoak account/network and 1-8 explicit #channel or @nick targets."))
    (values user network (remove-duplicates targets :test #'string-equal))))

(defun project-message (entry target)
  (let* ((msg (cloak.protocol:parse-message (cloak.buffer:stored-message-raw entry)))
         (source (cloak.protocol:irc-message-source msg))
         (sender (cloak.protocol:source-nick source))
         (params (cloak.protocol:irc-message-params msg))
         (to (first params))
         (text (second params)))
    (when (and (equal "PRIVMSG" (cloak.protocol:irc-message-command msg))
               (= 2 (length params)) (plusp (length to)) (plusp (length sender))
               (find #\! source) (not (find #\@ sender))
               (every #'graphic-char-p sender) (<= (length text) 4096)
               (not (find #\Soh text))
               (if (char= #\# (char target 0))
                   (string-equal target to)
                   (and (not (find (char to 0) "#&+!"))
                        (or (string-equal target sender :start1 1)
                            (string-equal target to :start1 1)))))
      (object "time" (- (cloak.buffer:stored-message-time entry) 2208988800)
              "sender" sender "text" (remove-if-not #'graphic-char-p text)))))

(defun conversation (bouncer user network target)
  (let* ((key (cloak.bouncer::bouncer--buffer-key
               user network (string-left-trim "@" target)))
         (buffer (gethash key (cloak.bouncer:bouncer-buffers bouncer))))
    (coerce
     (when buffer
       (loop for entry in (reverse (cloak.buffer:buffer-messages-all buffer))
             for message = (project-message entry target)
             when message collect message into history and count t into count
             until (= count 100)
             finally (return (nreverse history))))
     'vector)))

(defun send-snapshot (peer bouncer user network targets)
  (let ((conversations (object)))
    (dolist (target targets)
      (setf (gethash target conversations) (conversation bouncer user network target)))
    (let ((out (sock:socket-make-stream peer :output t :element-type 'character
                                            :external-format :utf-8 :buffering :full)))
      (write-line (json:stringify (object "network" network "conversations" conversations)) out)
      (finish-output out))))

(defun export-loop (mod bouncer user network targets)
  (let ((server (listener mod)))
    (loop while (running mod)
          when (sb-sys:wait-until-fd-usable (sock:socket-file-descriptor server) :input 0.25)
            do (let ((peer (sock:socket-accept server)))
                 (unwind-protect
                      (handler-case
                          (sb-ext:with-timeout 2
                            (send-snapshot peer bouncer user network targets))
                        (sb-ext:timeout () nil)
                        (error () (cloak.protocol:cloak-log "[CLoak] History export unavailable~%")))
                   (sock:socket-close peer :abort t))))))

(defmethod cloak.modules:on-load ((mod history-module) bouncer)
  (multiple-value-bind (user network targets) (scope bouncer)
    (let ((file (socket-path))
          (server (make-instance 'sock:local-socket :type :stream))
          (bound nil))
      (unwind-protect
           (progn
             (sock:socket-bind server file)
             (setf bound t)
             (sb-posix:chmod file #o600)
             (sock:socket-listen server 4)
             (setf (listener mod) server (path mod) file (running mod) t
                   (worker mod) (bt:make-thread
                                 (lambda () (export-loop mod bouncer user network targets))
                                 :name "cloak-history")))
        (unless (slot-boundp mod 'worker)
          (sock:socket-close server)
          (when bound (sb-posix:unlink file)))))))

(defmethod cloak.modules:on-unload ((mod history-module) bouncer)
  (setf (running mod) nil)
  (bt:join-thread (worker mod))
  (sock:socket-close (listener mod))
  (sb-posix:unlink (path mod))
  (call-next-method))

(cloak.modules:register-module "history-bridge" 'history-module
  :description "Read-only, scoped conversation snapshots over a private local socket")
