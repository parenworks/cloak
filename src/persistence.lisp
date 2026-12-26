;;;; Optional Kairos worker. Only complete generations cross the pipe.
(in-package #:cloak.operations)

(defvar *worker* nil)
(defvar *stopping* nil)
(defvar *pending* nil)
(defvar *errors* nil)
(defvar *blocked* nil)
(defvar *writing* nil)
(defvar *last-event* 0)
(defvar *shutdown-budget* nil
  "Total seconds to drain snapshots when exiting, or NIL for an in-process stop.")

(defun enabled-p () (uiop:getenvp "CLOAK_KAIROS_WORKER"))

(defun storage-status ()
  (bt:with-lock-held (*lock*)
    (cond ((not (enabled-p)) "File snapshots")
          ((or *blocked* *errors* (not (and *worker* (bt:thread-alive-p *worker*))))
           "Kairos unavailable / file fallback")
          ((or *writing* *pending*) "Kairos syncing")
          (t "Kairos / verified snapshots"))))

(defun call-worker (op name &optional rows)
  ;; Use a one-way pipe, never command arguments or a plaintext temp file.
  (let* ((load-p (equal op "read"))
         (proc (sb-ext:run-program
                "/usr/bin/timeout" (list "-k" "1" (if load-p "30" "40") (enabled-p) op name)
                :wait nil :input (when (not load-p) :stream)
                :output (when load-p :stream) :error nil :external-format :utf-8))
         (result nil))
    (unwind-protect
         (progn
           (if load-p
               (let ((*read-eval* nil))
                 (setf result (read (sb-ext:process-output proc))))
               (let ((out (sb-ext:process-input proc)))
                 (write rows :stream out :readably t :pretty nil)
                 (close out)))
           (sb-ext:process-wait proc)
           (unless (eql 0 (sb-ext:process-exit-code proc)) (error "Worker failed"))
           result)
      (sb-ext:process-close proc))))

(defun queue-state (name rows)
  ;; Coalesce pending updates by domain, not by individual message.
  (when (enabled-p)
    (bt:with-lock-held (*lock*)
      (unless (member name *blocked* :test #'equal)
        (let ((old (assoc name *pending* :test #'equal)))
          (if old (setf (cdr old) rows) (push (cons name rows) *pending*)))))))

(defun restore-state (name fallback &optional available-p)
  (unless (enabled-p) (return-from restore-state fallback))
  (handler-case
      (let* ((dir (uiop:ensure-directory-pathname (uiop:getenv "CLOAK_KAIROS_DIR")))
             (file (merge-pathnames (concatenate 'string name ".kdb") dir))
             (exists (probe-file file))
             (rows (when exists (call-worker "read" name))))
        ;; A killed process may have flushed the recovery file but not Kairos.
        ;; Prefer it on divergence, including an explicitly cleared buffer.
        (cond ((and exists (or (not available-p) (equal rows fallback)))
               (cloak.protocol:cloak-log "[CLoak] Kairos restored ~a (~d items)~%" name (length rows))
               rows)
              (available-p
               (cloak.protocol:cloak-log "[CLoak] Kairos importing ~a from recovery file~%" name)
               (queue-state name fallback)
               fallback)))
    (error ()
      ;; Wrong credentials or unreadable generations must not be overwritten.
      (bt:with-lock-held (*lock*) (pushnew name *blocked* :test #'equal))
      (cloak.protocol:cloak-log "[CLoak] Kairos ~a unavailable; preserving snapshot~%" name)
      fallback)))

(defun save-domain (entry)
  (let ((name (car entry)))
    (handler-case
        (progn
          (call-worker "write" name (cdr entry))
          (bt:with-lock-held (*lock*) (setf *errors* (remove name *errors* :test #'equal)))
          (unless (equal name "events")
            (cloak.protocol:cloak-log "[CLoak] Kairos verified ~a (~d items)~%" name (length (cdr entry)))))
      (error ()
        (bt:with-lock-held (*lock*)
          (unless (member name *errors* :test #'equal)
            (cloak.protocol:cloak-log "[CLoak] Kairos ~a write failed; using file fallback~%" name))
          (pushnew name *errors* :test #'equal)
          (unless (assoc name *pending* :test #'equal) (push entry *pending*)))))))

(defun storage-loop ()
  (loop
    (let (batch stopping)
      (bt:with-lock-held (*lock*)
        (setf stopping *stopping* batch (shiftf *pending* nil))
        (when (and (/= *serial* *last-event*) (not (member "events" *blocked* :test #'equal)))
          (setf *last-event* *serial*
                batch (acons "events" (copy-list *events*) (remove "events" batch :key #'car :test #'equal))))
        (setf *writing* (not (null batch))))
      (mapc #'save-domain batch)
      (bt:with-lock-held (*lock*) (setf *writing* nil))
      (when stopping (return))
      (loop repeat (if *errors* 60 4) until *stopping* do (sleep .5)))))

(defun start-storage ()
  (when (enabled-p)
    (setf *stopping* nil *errors* nil *blocked* nil *pending* nil)
    (let ((events (restore-state "events" nil)))
      (setf *events* events *serial* (or (caar events) 0) *last-event* *serial*))
    (record-event :listener "Bouncer starting")
    (setf *worker* (bt:make-thread #'storage-loop :name "cloak-snapshot-writer"))))

(defun stop-storage ()
  (when *worker*
    (record-event :listener "Bouncer stopped")
    (bt:with-lock-held (*lock*) (setf *stopping* t))
    ;; One in-flight batch plus the final batch can outlast systemd even
    ;; though each worker subprocess has its own timeout.
    (if *shutdown-budget*
        (multiple-value-bind (result problem)
            (sb-thread:join-thread *worker* :timeout *shutdown-budget* :default nil)
          (declare (ignore result))
          (when problem
            (cloak.protocol:cloak-log
             "[CLoak] Kairos shutdown ~a; check recovery files on restart~%" problem)
            (return-from stop-storage problem)))
        (bt:join-thread *worker*))
    (setf *worker* nil)))
