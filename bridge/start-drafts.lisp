(require :asdf)
(let ((*standard-output* *error-output*))
  (push (uiop:pathname-parent-directory-pathname
         (uiop:pathname-directory-pathname *load-truename*))
        asdf:*central-registry*)
  (ql:quickload "cloak/drafts" :silent t))
(cloak.bridge:serve-drafts)
