(in-package #:cloak.operations)

;; Store bounded operational metadata, never raw IRC traffic or credentials.
(defvar *lock* (bt:make-lock "operational events"))
(defvar *serial* 0)
(defvar *events* nil)
(defvar *last-saved* nil)

(defun record-event (category description &optional detail)
  (bt:with-lock-held (*lock*)
    (let ((now (get-universal-time)))
      (when (eq category :saved) (setf *last-saved* now))
      (push (list (incf *serial*) now category description detail) *events*)
      (let ((end (nthcdr 99 *events*)))
        (when end (setf (cdr end) nil))))))

(defun recent-events ()
  (bt:with-lock-held (*lock*) (copy-list *events*)))

(defun last-saved ()
  (bt:with-lock-held (*lock*) *last-saved*))
