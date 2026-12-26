;;;; Run with SBCL and Quicklisp. Keep compiler and loader output off MCP stdout.
(require :asdf)
(let ((*standard-output* *error-output*))
  (push (uiop:pathname-parent-directory-pathname
         (uiop:pathname-directory-pathname *load-truename*))
        asdf:*central-registry*)
  (ql:quickload "cloak/mcp" :silent t))
(cloak.bridge:serve)
