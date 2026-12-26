;;;; build.lisp - Build CLoak as a standalone executable
;;;; Usage: sbcl --load build.lisp
;;;;
;;;; Produces: bin/cloak

(require :asdf)
(push #P"./" asdf:*central-registry*)

;; Load all dependencies
(let ((system (or (uiop:getenv "CLOAK_SYSTEM") "cloak/web")))
  (ql:quickload system :silent t)
  (when (equal (uiop:getenv "BRIDGE") "1")
    (ql:quickload "cloak/bridge" :silent t))
  ;; Ensure Clack handler is fully loaded (Clack lazy-loads handlers
  ;; at runtime via ASDF/Quicklisp which fails in standalone images)
  (when (string= system "cloak/web")
    (ql:quickload "clack-handler-hunchentoot" :silent t)
    ;; Clack probes the slash name before the legacy dotted name. Without
    ;; this alias the first probe tries to reload FASLs from the build host.
    (unless (find-package "CLACK/HANDLER/HUNCHENTOOT")
      (let ((handler (find-package "CLACK.HANDLER.HUNCHENTOOT")))
        (rename-package handler (package-name handler)
                        (cons "CLACK/HANDLER/HUNCHENTOOT"
                              (package-nicknames handler)))))))

;; Ensure output directory exists
(ensure-directories-exist #P"bin/")

(format t "[CLoak] Building standalone executable...~%")

;; Clear ASDF source registry and deregister the "asdf" system itself
;; so the binary doesn't try to find build-machine paths or upgrade
;; ASDF at runtime on the deployment server.
(asdf:clear-source-registry)
(asdf:clear-system "asdf")
(setf asdf:*central-registry* nil)

(sb-ext:save-lisp-and-die
 #P"bin/cloak"
 :toplevel #'cloak:main
 :executable t
 :purify t
 #+sb-core-compression :compression
 #+sb-core-compression 9)
