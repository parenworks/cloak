;;;; cloak.asd - ASDF system definition for CLoak IRC bouncer

(defsystem "cloak"
  :name "cloak"
  :version "0.7.0"
  :author "Glenn Thompson"
  :license "MIT"
  :description "An IRC bouncer written in Common Lisp with a Fluxion web interface"
  :long-description "CLoak is a ZNC-comparable IRC bouncer that maintains persistent
connections to IRC networks and relays traffic to/from multiple clients.
Features include IRCv3 support, SASL authentication, message buffering
with per-client playback, TLS on both sides, and a live web admin panel
built with Fluxion."
  :depends-on ("iolib"
               "sb-posix"
               "bordeaux-threads"
               "cl+ssl"
               "flexi-streams"
               "cl-base64"
               "split-sequence"
               "cl-ppcre"
               "alexandria"
               "ironclad"
               "local-time"
               "cl-json"
               "spinneret")
  :serial t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "package")
     (:file "config")
     (:file "protocol")
     (:file "operations")
     (:file "persistence")
     (:file "buffer")
     (:file "upstream")
     (:file "downstream")
     (:file "bouncer")
     (:file "modules")
     (:file "modules-builtin")
     (:file "main"))))
  :in-order-to ((test-op (test-op "cloak/test"))))

(defsystem "cloak/web"
  :depends-on ("cloak"
               "spinneret"
               "fluxion"
               "fluxion/client"
               "fluxion/hunchentoot")
  :serial t
  :components
  ((:module "web"
    :serial t
    :components
    ((:file "package")
     (:file "console")
     (:file "components")
     (:file "monitor")
     (:file "app")))))

(defsystem "cloak/bridge-common"
  :depends-on ("com.inuoe.jzon" "sb-bsd-sockets" "sb-posix")
  :components ((:file "bridge/common")))

(defsystem "cloak/bridge"
  :description "Optional read-only export of named conversations over a private local socket"
  :depends-on ("cloak" "cloak/bridge-common")
  :components ((:file "bridge/export")))

(defsystem "cloak/mcp"
  :description "Stdio MCP reader, independent of the IRC client and bouncer configuration"
  :depends-on ("cloak/bridge-common")
  :components ((:file "bridge/mcp")))

(defsystem "cloak/drafts"
  :description "Propose plain text for local human review in Clatter, never send IRC"
  :depends-on ("cloak/mcp")
  :components ((:file "bridge/drafts")))

(defsystem "cloak/test"
  :depends-on ("cloak" "fiveam")
  :components ((:module "test"
                :serial t
                :components ((:file "package")
                             (:file "test-protocol")
                             (:file "test-protocol-extended")
                             (:file "test-buffer")
                             (:file "test-buffer-extended")
                             (:file "test-config-extended")
                             (:file "test-downstream")
                             (:file "test-upstream-state")
                             (:file "test-bouncer")
                             (:file "test-bouncer-relay")
                             (:file "test-modules")
                             (:file "test-nick-tracking"))))
  :perform (test-op (o s)
             (uiop:symbol-call :fiveam :run! :cloak-tests)))
