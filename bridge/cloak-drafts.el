;;; cloak-drafts.el --- Review proposed IRC messages in Clatter -*- lexical-binding: t; -*-

;; One private socket for proposals only. Never evaluate client input or
;; insert it in a channel prompt, where RET could send it inadvertently.

(require 'clatter-ui)
(require 'json)
(require 'subr-x)

(defvar cloak-draft--server nil)
(defvar cloak-draft--socket nil)
(defvar cloak-draft--network nil)
(defvar cloak-draft--channels nil)
(defvar cloak-draft--pending nil)
(defvar-local cloak-draft--item nil)
(cl-defstruct cloak-draft network target nick text connection process channel expires timer)

(defun cloak-draft--valid-text-p (text)
  (and (stringp text) (not (string-blank-p text))
       (<= (string-bytes (encode-coding-string text 'utf-8-unix)) 300)
       (not (string-prefix-p "/" (string-trim-left text)))
       (not (cl-some (lambda (c)
                       (memq (get-char-code-property c 'general-category)
                             '(Cc Cf Cs Zl Zp)))
                     text))))

(defun cloak-draft--joined-p (item)
  (let* ((network (cloak-draft-network item))
         (target (cloak-draft-target item))
         (nick (cloak-draft-nick item))
         (conn (cloak-draft-connection item))
         (proc (cloak-draft-process item))
         (channel (cloak-draft-channel item)))
    (and conn proc (stringp nick) (not (string-empty-p nick))
         (equal network cloak-draft--network) (member target cloak-draft--channels)
         (eq conn (clatter-get-connection network))
         (equal network (clatter-connection-network-id conn))
         (eq :connected (clatter-connection-state conn))
         (eq proc (clatter-connection-process conn))
         (memq (process-status proc) '(open run))
         (<= (- (float-time) (or (clatter-connection-last-activity conn) (float-time)))
             clatter-ping-timeout)
         (equal nick (clatter-connection-nick conn))
         (buffer-live-p channel) (eq channel (clatter-get-buffer network target))
         (with-current-buffer channel
           (and (eq clatter--buffer-type 'channel) (equal network clatter--network)
                (equal target clatter--target) (assoc-string nick (clatter-nick-list channel) t))))))

(defun cloak-draft--forget ()
  (when cloak-draft--item
    (cancel-timer (cloak-draft-timer cloak-draft--item))
    (setq cloak-draft--pending (rassq-delete-all (current-buffer) cloak-draft--pending)
          cloak-draft--item nil)))

(defun cloak-draft--discard (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (cloak-draft--forget)
      (kill-buffer buffer))))

(defun cloak-draft-discard ()
  "Discard the current proposal without sending anything."
  (interactive)
  (unless cloak-draft--item (user-error "No pending IRC draft"))
  (cloak-draft--discard (current-buffer)))

(defun cloak-draft--check (buffer item text)
  ;; A minibuffer question can run timers, process filters and other commands.
  (unless (and item (buffer-live-p buffer)
               (eq item (buffer-local-value 'cloak-draft--item buffer))
               (eq buffer (cdr (assoc (cloak-draft-target item) cloak-draft--pending)))
               (equal text (cloak-draft-text item)))
    (user-error "Draft changed or closed; nothing sent"))
  (unless (and (< (float-time) (cloak-draft-expires item))
               (cloak-draft--valid-text-p text) (cloak-draft--joined-p item))
    (cloak-draft--discard buffer)
    (user-error "Expired or disconnected draft discarded; nothing sent")))

(defun cloak-draft--destination (item)
  (format "%s on %s to %s" (cloak-draft-nick item)
          (cloak-draft-network item) (cloak-draft-target item)))

(defun cloak-draft--render ()
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (propertize "UNSENT   " 'face 'warning)
            (propertize (cloak-draft--destination cloak-draft--item) 'face 'bold)
            "\n\n" (cloak-draft-text cloak-draft--item) "\n\n"
            (propertize "e  Edit     C-c C-c  Confirm send     q  Discard" 'face 'help-key-binding)
            "\nExpires at " (format-time-string "%T" (cloak-draft-expires cloak-draft--item)) "\n")
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun cloak-draft-edit ()
  "Edit this draft locally, without adding it to minibuffer history."
  (interactive)
  (let* ((buffer (current-buffer)) (item cloak-draft--item)
         (text (and item (cloak-draft-text item))))
    (cloak-draft--check buffer item text)
    (let ((new (substring-no-properties (read-from-minibuffer "Draft: " text nil nil t))))
      (cloak-draft--check buffer item text)
      (unless (cloak-draft--valid-text-p new)
        (user-error "Use one plain line, no commands, at most 300 UTF-8 bytes"))
      (setf (cloak-draft-text item) new)
      (with-current-buffer buffer (cloak-draft--render)))))

(defun cloak-draft-send ()
  "Confirm a specific draft and hand it to Clatter once, without retry."
  (interactive)
  (let* ((buffer (current-buffer)) (item cloak-draft--item)
         (text (and item (copy-sequence (cloak-draft-text item))))
         (message-log-max nil))
    (cloak-draft--check buffer item text)
    (when (yes-or-no-p (format "Send as %s?\n%s\n" (cloak-draft--destination item) text))
      (cloak-draft--check buffer item text)
      ;; Consume before invoking Clatter. A local echo or a write failure is
      ;; not a delivery receipt, and neither should allow a second attempt.
      (with-current-buffer buffer (cloak-draft--forget))
      (unwind-protect
          (with-current-buffer (cloak-draft-channel item)
            (clatter-ui--send-privmsg-1 (cloak-draft-connection item)
                                        (cloak-draft-target item) text 'privmsg (current-buffer))
            (message "Handed to Clatter; delivery not confirmed"))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(define-derived-mode cloak-draft-mode special-mode "IRC draft"
  "Review an unsent channel message."
  (buffer-disable-undo)
  (setq-local truncate-lines nil)
  (add-hook 'kill-buffer-hook #'cloak-draft--forget nil t))

(define-key cloak-draft-mode-map (kbd "e") #'cloak-draft-edit)
(define-key cloak-draft-mode-map (kbd "C-c C-c") #'cloak-draft-send)
(define-key cloak-draft-mode-map (kbd "q") #'cloak-draft-discard)
(define-key cloak-draft-mode-map (kbd "C-c C-k") #'cloak-draft-discard)

(declare-function evil-set-initial-state "evil-core" (mode state))
(with-eval-after-load 'evil
  (evil-set-initial-state 'cloak-draft-mode 'emacs))

(defun cloak-draft-review ()
  "Visit an unsent draft; receiving a proposal never steals keyboard focus."
  (interactive)
  (unless cloak-draft--pending (user-error "No pending IRC drafts"))
  (let ((entry (if (cdr cloak-draft--pending)
                   (assoc (completing-read "Channel: " cloak-draft--pending nil t)
                          cloak-draft--pending)
                 (car cloak-draft--pending))))
    (unless (buffer-live-p (cdr entry)) (user-error "Draft closed"))
    (pop-to-buffer (cdr entry))))

(defun cloak-draft--propose (network target text)
  (cond
   ((not (and (equal network cloak-draft--network) (member target cloak-draft--channels)
              (cloak-draft--valid-text-p text))) "invalid")
   ((assoc target cloak-draft--pending) "busy")
   (t
    (let* ((conn (clatter-get-connection network))
           (item (make-cloak-draft
                  :network network :target target :text text :connection conn
                  :nick (and conn (clatter-connection-nick conn))
                  :process (and conn (clatter-connection-process conn))
                  :channel (clatter-get-buffer network target) :expires (+ (float-time) 600))))
      (if (not (cloak-draft--joined-p item)) "offline"
        (let ((buffer (generate-new-buffer (format "*IRC draft: %s*" target))))
          (with-current-buffer buffer
            (cloak-draft-mode)
            (setf (cloak-draft-timer item) (run-at-time 600 nil #'cloak-draft--discard buffer))
            (setq cloak-draft--item item)
            (push (cons target buffer) cloak-draft--pending)
            (cloak-draft--render))
          (display-buffer buffer)
          (message "Unsent IRC draft for %s: M-x cloak-draft-review" target)
          "pending"))))))

(defun cloak-draft--filter (client chunk)
  ;; A connection accepts a single bounded JSON array, not a command name.
  (let* ((bytes (concat (process-get client 'bytes) chunk))
         (end (string-search "\n" bytes)))
    (if (and (not end) (< (length bytes) 4096))
        (process-put client 'bytes bytes)
      (set-process-filter client #'ignore)
      (unwind-protect
          (process-send-string
           client (concat
                   (condition-case nil
                       (if (and (eq cloak-draft--server (process-get client 'server))
                                end (= end (1- (length bytes))) (<= (length bytes) 4096))
                           (pcase (json-parse-string (decode-coding-string bytes 'utf-8-unix))
                             (`[,network ,target ,text] (cloak-draft--propose network target text))
                             (_ "invalid"))
                         "invalid")
                     (error "invalid")) "\n"))
        (delete-process client)))))

(defun cloak-draft--accept (server client _message)
  (process-put client 'server server)
  (set-process-filter client #'cloak-draft--filter)
  (run-at-time 4 nil (lambda () (when (process-live-p client) (delete-process client)))))

(defun cloak-draft--disconnect (network _reason)
  (when (equal network cloak-draft--network)
    (dolist (entry (copy-sequence cloak-draft--pending)) (cloak-draft--discard (cdr entry)))))

(defun cloak-draft--part (conn sender channel _message)
  (when (and (equal (clatter-connection-network-id conn) cloak-draft--network)
             (string-equal-ignore-case (clatter-prefix-nick sender) (clatter-connection-nick conn)))
    (cloak-draft--discard (cdr (assoc-string channel cloak-draft--pending t)))))

(defun cloak-draft--kick (conn channel _sender kicked reason)
  (cloak-draft--part conn (list kicked) channel reason))

(defun cloak-draft-stop ()
  "Revoke draft submissions and discard every pending proposal."
  (interactive)
  (remove-hook 'clatter-disconnect-hook #'cloak-draft--disconnect)
  (remove-hook 'clatter-part-hook #'cloak-draft--part)
  (remove-hook 'clatter-kick-hook #'cloak-draft--kick)
  (remove-hook 'kill-emacs-hook #'cloak-draft-stop)
  (when cloak-draft--server (delete-process cloak-draft--server))
  (setq cloak-draft--server nil)
  (cloak-draft--disconnect cloak-draft--network nil)
  (when-let* ((path (car cloak-draft--socket)) (attrs (file-attributes path))
              ((equal (cdr cloak-draft--socket) (file-attribute-file-identifier attrs))))
    (delete-file path))
  (setq cloak-draft--socket nil cloak-draft--network nil cloak-draft--channels nil)
  :stopped)

(defun cloak-draft-start (network channels directory)
  "Allow proposals for exact CHANNELS on NETWORK through private DIRECTORY."
  (when cloak-draft--server (user-error "Stop the existing draft bridge first"))
  (unless (and (string-match-p "\\`[a-zA-Z0-9_.-]\\{1,64\\}\\'" network)
               (<= 1 (length channels) 8)
               (cl-every (lambda (c) (string-match-p "\\`#[a-zA-Z0-9._-]\\{1,63\\}\\'" c))
                         channels)
               (file-name-absolute-p directory) (not (file-remote-p directory)))
    (user-error "Choose a network, 1 to 8 explicit #channels and a local absolute directory"))
  (let* ((dir (directory-file-name directory)) (path (expand-file-name "draft.sock" dir)))
    (unless (file-exists-p dir) (with-file-modes #o700 (make-directory dir)))
    (let ((attrs (file-attributes dir)))
      (unless (and (eq t (file-attribute-type attrs)) (= (file-attribute-user-id attrs) (user-uid))
                   (= (file-modes dir) #o700) (not (file-exists-p path)) (not (file-symlink-p path)))
        (user-error "Need an unused socket in an owner-only directory (0700)")))
    (setq cloak-draft--server
          (make-network-process :name "cloak-drafts" :family 'local :service path :server t
                                :coding 'binary :noquery t :buffer nil :log #'cloak-draft--accept
                                :filter #'ignore :sentinel #'ignore))
    (condition-case err
        (progn
          (setq cloak-draft--socket (cons path (file-attribute-file-identifier (file-attributes path))))
          (set-file-modes path #o600)
          (setq cloak-draft--network network cloak-draft--channels (copy-sequence channels))
          (add-hook 'clatter-disconnect-hook #'cloak-draft--disconnect)
          (add-hook 'clatter-part-hook #'cloak-draft--part)
          (add-hook 'clatter-kick-hook #'cloak-draft--kick)
          (add-hook 'kill-emacs-hook #'cloak-draft-stop)
          :ready)
      (error (cloak-draft-stop) (signal (car err) (cdr err))))))

(provide 'cloak-drafts)
;;; cloak-drafts.el ends here
