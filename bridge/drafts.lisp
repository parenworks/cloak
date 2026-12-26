;;;; The only operation on this endpoint is proposing a draft. Approval
;;;; belongs to the person in their IRC client, not to a second RPC.
(in-package #:cloak.bridge)
(export 'serve-drafts)

(defun caline-p ()
  (equal (uiop:getenv "CLOAK_DRAFT_UI") "caline"))

(defun draft-tools ()
  (vector
   (object "name" "irc_propose_message"
           "description" (format nil "Open one unsent channel draft in ~A for human review. Never sends. Only propose on user request. Do not retry automatically."
                                 (if (caline-p) "Caline Secure" "Clatter"))
           "annotations" (object "readOnlyHint" nil "destructiveHint" nil
                                 "idempotentHint" nil "openWorldHint" nil)
           "inputSchema"
           (object "type" "object" "additionalProperties" nil
                   "required" #("network" "target" "text")
                   "properties"
                   (object "network" (object "type" "string" "minLength" 1 "maxLength" 64)
                           "target" (object "type" "string" "pattern" "^#[A-Za-z0-9._-]{1,63}$")
                           "text" (object "type" "string" "minLength" 1 "maxLength" 300
                                          "description" "One plain line, at most 300 UTF-8 bytes. No commands."))))))

(defun draft-call-p (name args)
  (and (equal name "irc_propose_message") (hash-table-p args) (= 3 (hash-table-count args))
       (loop for key in '("network" "target" "text") for limit in '(64 64 300)
             for field = (gethash key args)
             always (and (stringp field) (<= 1 (length field) limit)
                         (notany (lambda (c) (or (< (char-code c) 32)
                                                 (<= 127 (char-code c) 159))) field)))
       (char= #\# (char (gethash "target" args) 0))
       (let ((text (string-left-trim " " (gethash "text" args))))
         (and (plusp (length text)) (char/= #\/ (char text 0))
              (<= (length (sb-ext:string-to-octets (gethash "text" args)
                                                  :external-format :utf-8)) 300)))))

(defun propose-draft (name args)
  (declare (ignore name))
  (let ((socket (make-instance 'sock:local-socket :type :stream))
        (unknown "Check the IRC client for a pending draft. No acknowledgement; do not retry automatically."))
    (unwind-protect
         (handler-case
             (sb-ext:with-timeout 4
               (sock:socket-connect socket (private-socket-path "CLOAK_DRAFT_DIR" "draft.sock"))
               (let ((stream (sock:socket-make-stream socket :input t :output t
                                                       :element-type 'character :external-format :utf-8)))
                 (write-line (json:stringify (vector (gethash "network" args)
                                                     (gethash "target" args)
                                                     (gethash "text" args))) stream)
                 (finish-output stream)
                 (let ((reply (read-line stream nil)))
                   (cond ((equal reply "pending")
                          (content (if (caline-p)
                                       "Unsent draft in Devin. Use Caline Secure: Review IRC Draft."
                                       "Unsent draft awaiting review in Emacs. Use M-x cloak-draft-review.")))
                         ((equal reply "busy") (content "A draft is already pending for this channel." t))
                         ((equal reply "invalid") (content "Invalid text or destination outside draft scope." t))
                         ((equal reply "offline") (content "The IRC client is not connected and joined to this channel." t))
                         (t (content unknown t))))))
           (sb-ext:timeout () (content unknown t))
           (error (condition)
             (content (if (typep condition 'sock:socket-error)
                          "Cannot reach the draft socket. Check the IRC client before retrying."
                          "Draft service unavailable. Check the IRC client before retrying.") t)))
      (sock:socket-close socket :abort t))))

(defun serve-drafts ()
  (serve-tools (if (caline-p) "caline-drafts" "cloak-drafts") (draft-tools) #'draft-call-p #'propose-draft
               *standard-input* *standard-output*))
