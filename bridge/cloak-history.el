;;; cloak-history.el --- Share selected Clatter channels locally -*- lexical-binding: t; -*-

;; Alternative to the bouncer-side history module. Never sends IRC commands.

(require 'clatter-handlers)
(require 'clatter-log)
(require 'json)
(require 'parse-time)
(require 'ring)

(defvar cloak-history--server nil)
(defvar cloak-history--socket nil)
(defvar cloak-history--network nil)
(defvar cloak-history--channels nil)
(defvar cloak-history--since nil)
(defvar cloak-history--historical nil)
(defvar cloak-history--automatic nil)

(defun cloak-history--message (nick text time source)
  ;; Plain logs lose the face Clatter uses for restricted STATUSMSG lines.
  (when (and (stringp nick) (<= 1 (length nick) 128)
             (not (string-match-p "[!@<>[:space:][:cntrl:]]" nick))
             (stringp text) (<= 1 (length text) 4096)
             (not (string-match-p "\001" text))
             (not (eq (get-text-property 0 'face text) 'clatter-notice))
             (not (string-match-p "\\`\\[\\(?:ops\\|voiced\\|.\\)\\] " text)))
    (list :time (floor (float-time time)) :sender (substring-no-properties nick)
          :text (replace-regexp-in-string "[[:cntrl:]]" "" (substring-no-properties text))
          :source source)))

(defun cloak-history--scrollback (network channel)
  ;; Use Clatter's original fields, never rendered lines, prompts or drafts.
  (when-let* ((buffer (clatter-get-buffer network channel))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when (and (eq clatter--buffer-type 'channel) (equal network clatter--network)
                 (string-equal-ignore-case channel clatter--target))
        (save-restriction
          (widen)
          (let ((p (point-min)) messages)
            (while (< p (point-max))
              (when-let* (((eq (get-text-property p 'clatter-msg-type) 'privmsg))
                          (time (get-text-property p 'clatter-server-time))
                          (msg (cloak-history--message (get-text-property p 'clatter-sender)
                                                       (get-text-property p 'clatter-text)
                                                       time "scrollback")))
                (push msg messages))
              (setq p (next-single-property-change p 'clatter-text nil (point-max))))
            (if (eq clatter-message-order 'newest-first) messages (nreverse messages))))))))

(defun cloak-history--log-lines (file start end)
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix)
          (format-alist nil)
          (after-insert-file-functions nil)
          messages)
      (insert-file-contents file nil start end)
      (when (> start 0) (forward-line 1))
      (while (re-search-forward
              (rx line-start "[" (group (= 4 digit) "-" (= 2 digit) "-" (= 2 digit)
                                         " " (= 2 digit) ":" (= 2 digit) ":" (= 2 digit))
                  "] <" (group (+ (not (any "<>\n ")))) "> " (group (+ nonl)) line-end)
              nil t)
        (let ((stamp (match-string 1)) (nick (match-string 2)) (text (match-string 3)))
          (when-let* ((time (ignore-errors (encode-time (parse-time-string stamp))))
                      ((equal stamp (format-time-string "%Y-%m-%d %H:%M:%S" time)))
                      (msg (cloak-history--message nick text time "log")))
            (push msg messages))))
      (nreverse messages))))

(defun cloak-history--logs (network channel)
  ;; Never accept a path from a tool. Only dated files for the exact channel
  ;; in a local, non-symlinked Clatter network directory are eligible.
  (when (and clatter-log-enable clatter-log-rotate-daily
             (equal clatter-log-timestamp-format "%Y-%m-%d %H:%M:%S")
             (not (member-ignore-case channel clatter-log-exclude-targets))
             (string-match-p "\\`[a-zA-Z0-9_-][a-zA-Z0-9_.-]*\\'" network)
             (file-name-absolute-p clatter-log-directory)
             (not (file-remote-p clatter-log-directory)))
    (let ((dir (expand-file-name network clatter-log-directory))
          (pattern (concat "\\`" (regexp-quote channel)
                           "-[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\.log\\'"))
          (case-fold-search nil) (remaining 1048576) messages)
      (when (and (file-directory-p dir) (equal dir (file-truename dir)))
        (cl-loop for file in (reverse (directory-files dir t pattern))
                 repeat 90 while (> remaining 0)
                 for attrs = (file-attributes file)
                 when (and attrs (null (file-attribute-type attrs))
                           (= (file-attribute-user-id attrs) (user-uid))
                           (file-regular-p file)
                           (string-match-p pattern (file-name-nondirectory file)))
                 do (let* ((size (file-attribute-size attrs))
                           (start (max 0 (- size remaining))))
                      (cl-decf remaining (- size start))
                      (setq messages (nconc (cloak-history--log-lines file start size) messages)))))
      messages)))

(defun cloak-history--merge (messages)
  ;; Prefer the first source for duplicate rows. Clatter's logs have second
  ;; precision and no message IDs, and filenames can lag behind timestamps.
  (let ((seen (make-hash-table :test 'equal)) unique)
    (dolist (msg messages)
      (let ((key (list (plist-get msg :time) (plist-get msg :sender) (plist-get msg :text))))
        (unless (gethash key seen)
          (puthash key t seen)
          (push msg unique))))
    (cl-stable-sort (nreverse unique) #'< :key (lambda (m) (plist-get m :time)))))

(defun cloak-history-refresh ()
  "Reload selected channel history without changing any Clatter buffer."
  (interactive)
  (unless cloak-history--historical (user-error "History is not enabled"))
  (save-match-data
    (dolist (pair cloak-history--channels)
      (let ((ring (cdr pair)) (channel (car pair)))
        (let ((merged (cloak-history--merge
                       (append (reverse (ring-elements ring))
                               (cloak-history--scrollback cloak-history--network channel)
                               (cloak-history--logs cloak-history--network channel)))))
          (setcdr pair (make-ring 2000))
          (dolist (msg merged) (ring-insert (cdr pair) msg))))))
  :refreshed)

(defun cloak-history--record (connection sender target text server-time)
  ;; Never let a malformed event interrupt Clatter's other handlers.
  (condition-case nil
      (when (and cloak-history--server
                 (eq connection (clatter-get-connection cloak-history--network))
                 (equal cloak-history--network (clatter-connection-network-id connection))
                 (eq :connected (clatter-connection-state connection))
                 (stringp target)
                 (or cloak-history--historical (not server-time)
                     (not (time-less-p server-time cloak-history--since))))
        (when-let* ((ring (cdr (assoc-string target cloak-history--channels t)))
                    (msg (cloak-history--message (clatter-prefix-nick sender) text server-time "live")))
          (ring-insert ring msg)))
    (error nil)))

(defun cloak-history--accept (server client _message)
  ;; This is a one-way socket. Discard any client input, including commands.
  (unwind-protect
      (when (eq server cloak-history--server)
        (let ((targets (make-hash-table :test 'equal)))
          (dolist (pair cloak-history--channels)
            (let ((rows (reverse (ring-elements (cdr pair)))))
              (puthash (car pair) (vconcat (if cloak-history--historical
                                              (cloak-history--merge rows) rows)) targets)))
          (with-timeout (1 nil)
            (ignore-errors
              (process-send-string
               client (concat (json-serialize (list :network cloak-history--network
                                                    :conversations targets)) "\n"))))))
    (delete-process client)))

(defun cloak-history--file-id (file)
  (when-let* ((attrs (file-attributes file)))
    (cons (file-attribute-device-number attrs) (file-attribute-inode-number attrs))))

(defun cloak-history--close ()
  (remove-hook 'clatter-privmsg-hook #'cloak-history--record)
  (remove-hook 'kill-emacs-hook #'cloak-history-stop)
  (setq cloak-history--channels nil cloak-history--network nil cloak-history--since nil
        cloak-history--historical nil)
  (when cloak-history--server
    (delete-process cloak-history--server)
    (setq cloak-history--server nil))
  ;; Emacs leaves the local socket behind. Only unlink our own endpoint.
  (when-let* ((socket cloak-history--socket))
    (setq cloak-history--socket nil)
    (when (and (cdr socket) (equal (cdr socket) (cloak-history--file-id (car socket))))
      (delete-file (car socket))))
  :stopped)

(defun cloak-history-stop ()
  "Revoke access, clear the bridge and disable auto-start for this Emacs session."
  (interactive)
  (remove-hook 'clatter-connect-hook #'cloak-history--connected)
  (remove-hook 'clatter-disconnect-hook #'cloak-history--disconnected)
  (setq cloak-history--automatic nil)
  (cloak-history--close))

(defun cloak-history-status ()
  "Report scope and connection state, never conversation content."
  (interactive)
  (let* ((conn (and cloak-history--server (clatter-get-connection cloak-history--network)))
         (status (if (and cloak-history--server (process-live-p cloak-history--server))
                     (list cloak-history--network (and conn (clatter-connection-state conn))
                           (mapcar #'car cloak-history--channels))
                   :stopped)))
    (when (called-interactively-p 'interactive) (message "%S" status))
    status))

(defun cloak-history-start (network channels directory &optional historical)
  "Share messages on NETWORK in CHANNELS via DIRECTORY/history.sock.
DIRECTORY must be private.  HISTORICAL opts into scrollback and daily logs."
  (when cloak-history--server (user-error "Stop the existing history bridge first"))
  (unless (and (file-name-absolute-p directory) (not (file-remote-p directory)))
    (user-error "Use a local absolute path"))
  (let* ((directory (directory-file-name directory))
         (attrs (file-attributes directory))
         (file (expand-file-name "history.sock" directory))
         (conn (clatter-get-connection network)))
    (unless (and conn (eq (clatter-connection-state conn) :connected))
      (user-error "Connect Clatter before starting the history bridge"))
    (unless (and (<= 1 (length channels) 8)
                 (cl-every (lambda (c) (and (stringp c)
                                            (string-match-p "\\`#[a-zA-Z0-9._-]\\{1,63\\}\\'" c)))
                           channels))
      (user-error "Choose 1 to 8 explicit #channels"))
    (unless (and (eq t (file-attribute-type attrs)) (= (file-attribute-user-id attrs) (user-uid))
                 (= (file-modes directory) #o700)
                 (not (file-exists-p file)) (not (file-symlink-p file)))
      (user-error "Need an unused socket in an owner-only directory (0700)"))
    (setq cloak-history--server
          (make-network-process :name "cloak-history" :family 'local :service file
                                :server t :coding 'binary :noquery t :buffer nil
                                :filter #'ignore :sentinel #'ignore :log #'cloak-history--accept))
    (condition-case err
        (progn
          (setq cloak-history--socket (cons file (cloak-history--file-id file)))
          (set-file-modes file #o600)
          (setq cloak-history--network network cloak-history--historical historical
                cloak-history--channels (mapcar (lambda (c) (cons c (make-ring 100))) channels)
                cloak-history--since (current-time))
          (when historical (cloak-history-refresh))
          (add-hook 'clatter-privmsg-hook #'cloak-history--record)
          (add-hook 'kill-emacs-hook #'cloak-history-stop)
          (cloak-history-status))
      (error (cloak-history--close) (signal (car err) (cdr err))))))

(defun cloak-history--connected (network)
  (when (and cloak-history--automatic (equal network (car cloak-history--automatic))
             (not cloak-history--server))
    (condition-case nil
        (let ((dir (nth 2 cloak-history--automatic)))
          (unless (file-exists-p dir)
            (with-file-modes #o700 (make-directory dir)))
          (apply #'cloak-history-start cloak-history--automatic))
      (error (message "CLoak history unavailable; check the private directory and socket")))))

(defun cloak-history--disconnected (network _reason)
  (when (equal network cloak-history--network) (cloak-history--close)))

(defun cloak-history-autostart (network channels directory &optional historical)
  "Start on Clatter connection, or immediately if NETWORK is already online."
  (unless (and (file-name-absolute-p directory) (not (file-remote-p directory)))
    (user-error "Use a local absolute path"))
  (let ((settings (list network channels directory historical)))
    (unless (equal settings cloak-history--automatic)
      (cloak-history-stop)
      (setq cloak-history--automatic settings)))
  (add-hook 'clatter-connect-hook #'cloak-history--connected)
  (add-hook 'clatter-disconnect-hook #'cloak-history--disconnected)
  (when-let* ((conn (clatter-get-connection network))
              ((eq :connected (clatter-connection-state conn))))
    (cloak-history--connected network))
  (cloak-history-status))

(provide 'cloak-history)
;;; cloak-history.el ends here
