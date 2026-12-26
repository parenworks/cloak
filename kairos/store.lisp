;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; Private, one-shot Kairos snapshot worker. No IRC or web dependencies.
(require :asdf)
(push (truename (or (uiop:getenv "KAIROS_ROOT") "../../kairos/")) asdf:*central-registry*)
(if (find-package :quicklisp)
    (uiop:symbol-call :quicklisp :quickload :kairos :silent t)
    (asdf:load-system :kairos))

(defpackage #:cloak.store
  (:use #:cl)
  (:local-nicknames (#:tx #:kairos/transactor) (#:d #:kairos/datom)))
(in-package #:cloak.store)

(defparameter *schema*
  (kairos:defschema
    (:snapshot/domain :db.type/string :db.card/one)
    (:snapshot/count :db.type/integer :db.card/one)
    (:buffer/key :db.type/string :db.card/one)
    (:buffer/size :db.type/integer :db.card/one)
    (:message/buffer :db.type/ref :db.card/one)
    (:message/sequence :db.type/integer :db.card/one)
    (:message/raw :db.type/string :db.card/one)
    (:message/time :db.type/integer :db.card/one)
    (:message/id :db.type/string :db.card/one)
    (:cursor/key :db.type/string :db.card/one)
    (:cursor/time :db.type/integer :db.card/one)
    (:event/serial :db.type/integer :db.card/one)
    (:event/time :db.type/integer :db.card/one)
    (:event/category :db.type/string :db.card/one)
    (:event/description :db.type/string :db.card/one)
    (:event/detail :db.type/string :db.card/one)))

(defun encode-state (domain rows)
  ;; A new basis per generation bounds retention, including removed buffers.
  (let ((db (tx:make-transactor :schema *schema*)) (id 1) (batch nil) (size 0))
    (labels ((flush ()
               (when batch
                 (tx:transact db (nreverse batch))
                 (setf batch nil size 0)))
             (emit (e a v)
               (push (d:make-datom e a v) batch)
               (incf size)))
      (emit 1 :snapshot/domain domain)
      (emit 1 :snapshot/count (length rows))
      (cond
        ((equal domain "savebuff")
         (loop for (key . entries) in rows for buffer = (incf id) do
           (emit buffer :buffer/key key)
           (emit buffer :buffer/size (length entries))
           (loop for entry in entries for seq from 1 for msg = (incf id) do
             (emit msg :message/buffer buffer)
             (emit msg :message/sequence seq)
             (emit msg :message/time (getf entry :time))
             (emit msg :message/raw (getf entry :raw))
             (when (getf entry :msgid) (emit msg :message/id (getf entry :msgid)))
             (when (>= size 1000) (flush)))))
        ((equal domain "clientbuffer")
         (assert (evenp (length rows)))
         (loop for (key time) on rows by #'cddr do
           (emit (incf id) :cursor/key key)
           (emit id :cursor/time time)))
        ((equal domain "events")
         (loop for (serial time category description detail) in rows do
           (emit (incf id) :event/serial serial)
           (emit id :event/time time)
           (emit id :event/category (symbol-name category))
           (emit id :event/description description)
           (emit id :event/detail (write-to-string detail :readably t)))))
      (flush))
    db))

(defun field (row attribute &optional optional)
  (let ((fact (find attribute row :key #'d:datom-a)))
    (unless optional (assert fact))
    (when fact (d:datom-v fact))))

(defun decode-state (domain db)
  (let* ((view (tx:transactor-db db))
         (meta (tx:view-lookup-entity view 1))
         (count (field meta :snapshot/count))
         (id 1))
    (assert (equal domain (field meta :snapshot/domain)))
    (flet ((next-row () (tx:view-lookup-entity view (incf id))))
      (cond
        ((equal domain "savebuff")
         (loop repeat count for row = (next-row) for buffer = id collect
           (cons (field row :buffer/key)
                 (loop for seq from 1 to (field row :buffer/size)
                       for msg = (next-row) do
                         (assert (= (field msg :message/buffer) buffer))
                         (assert (= (field msg :message/sequence) seq))
                       collect (list :raw (field msg :message/raw)
                                     :time (field msg :message/time)
                                     :msgid (field msg :message/id t))))))
        ((equal domain "clientbuffer")
         (loop repeat (/ count 2) for row = (next-row)
               append (list (field row :cursor/key) (field row :cursor/time))))
        ((equal domain "events")
         (loop repeat count for row = (next-row)
               collect (list (field row :event/serial) (field row :event/time)
                             (intern (field row :event/category) :keyword)
                             (field row :event/description)
                             (read-from-string (field row :event/detail)))))))))

(defun snapshot (op domain)
  (assert (member domain '("savebuff" "clientbuffer" "events") :test #'equal))
  (let* ((*read-eval* nil)
         (root (uiop:ensure-directory-pathname (uiop:getenv "CLOAK_KAIROS_DIR")))
         (creds (uiop:ensure-directory-pathname (uiop:getenv "CREDENTIALS_DIRECTORY")))
         (key (kairos/crypto:make-encryption-key-from-file (merge-pathnames "kairos.key" creds)))
         (file (merge-pathnames (concatenate 'string domain ".kdb") root)))
    (flet ((load-db (path)
             (decode-state domain (kairos/backup:restore-from-file path :encryption-key key))))
      (cond
        ((equal op "read")
         (write (load-db file) :readably t :pretty nil))
        ((equal op "write")
         (let* ((rows (read))
                (db (encode-state domain rows))
                (pending (make-pathname :type "pending" :defaults file)))
           (assert (eq :end (read *standard-input* nil :end)))
           (kairos/backup:backup-to-file db pending :encryption-key key)
           (unless (equal rows (load-db pending)) (error "Snapshot parity failure"))
           (sb-posix:rename (namestring pending) (namestring file))
           (let ((fd (sb-posix:open (namestring root) sb-posix:o-rdonly 0)))
             (unwind-protect (sb-posix:fsync fd) (sb-posix:close fd)))))
        (t (error "Expected read or write"))))))

(defun main ()
  (handler-case
      (progn
        (apply #'snapshot (cdr sb-ext:*posix-argv*))
        (finish-output)
        (sb-ext:exit :code 0))
    (error (e)
      ;; A printed condition or backtrace could include message contents.
      (format *error-output* "Kairos worker failed (~a).~%" (type-of e))
      (sb-ext:exit :code 1))))

(sb-ext:save-lisp-and-die (uiop:getenv "STORE_BUILD") :executable t
                          :save-runtime-options t :toplevel #'main)
