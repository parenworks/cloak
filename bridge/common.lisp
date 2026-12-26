(defpackage #:cloak.bridge
  (:use #:cl)
  (:local-nicknames (#:json #:com.inuoe.jzon)
                    (#:sock #:sb-bsd-sockets))
  (:export #:serve))

(in-package #:cloak.bridge)

(defun object (&rest pairs)
  (let ((table (make-hash-table :test #'equal)))
    (loop for (key value) on pairs by #'cddr do (setf (gethash key table) value))
    table))

(defun private-socket-path (variable filename)
  ;; The owner creates a dedicated runtime directory, never a shared /tmp path.
  (let* ((dir (uiop:getenv variable))
         (path (and dir (string-right-trim "/" dir)))
         (stat (and path (uiop:string-prefix-p "/" path) (sb-posix:lstat path))))
    (unless (and stat (sb-posix:s-isdir (sb-posix:stat-mode stat))
                 (= (sb-posix:geteuid) (sb-posix:stat-uid stat))
                 (= #o700 (logand #o777 (sb-posix:stat-mode stat))))
      (error "~A must be an absolute, owner-only directory (0700)." variable))
    (concatenate 'string path "/" filename)))

(defun socket-path ()
  (private-socket-path "CLOAK_BRIDGE_DIR" "history.sock"))
