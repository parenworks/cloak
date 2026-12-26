;;;; web/components.lisp - Fluxion components for CLoak web admin

(in-package #:cloak.web)

;;; -------------------------------------------------------
;;; Helpers
;;; -------------------------------------------------------

(defun bouncer-instance ()
  "Return the active bouncer instance."
  bouncer:*bouncer*)

(comp:defcomponent heartbeat
  :id "heartbeat"
  :render
  (spinneret:with-html-string
    (:span :hidden t :id (comp:component-id self) (princ-to-string (get-internal-real-time)))))

(defun format-uptime (start-time)
  "Format uptime from START-TIME (universal time) to human string."
  (let* ((elapsed (- (get-universal-time) start-time))
         (days (floor elapsed 86400))
         (hours (floor (mod elapsed 86400) 3600))
         (mins (floor (mod elapsed 3600) 60))
         (secs (mod elapsed 60)))
    (format nil "~dd ~dh ~dm ~ds" days hours mins secs)))

(defun network-status (upstream)
  "Return status keyword for an upstream connection."
  (if upstream
      (let ((state (upstream:upstream-state upstream)))
        (cond
          ((eq state :connected) :connected)
          ((eq state :registering) :connecting)
          (t :disconnected)))
      :disconnected))

(defun status-class (status)
  "Return CSS class for a status keyword."
  (ecase status
    (:connected "connected")
    (:disconnected "disconnected")
    (:connecting "connecting")))

(defun status-label (status)
  "Return display label for a status keyword."
  (ecase status
    (:connected "Connected")
    (:disconnected "Disconnected")
    (:connecting "Connecting")))

(defun badge-class (status)
  "Return badge CSS class for a status keyword."
  (ecase status
    (:connected "badge badge-green")
    (:disconnected "badge badge-red")
    (:connecting "badge badge-amber")))

;;; -------------------------------------------------------
;;; Login Component
;;; -------------------------------------------------------

(comp:defcomponent login-form
  :id "login-form"
  :slots ((error-message :initform nil :accessor login-error-message))
  :render
  (spinneret:with-html-string
    (:div :id (comp:component-id self) :class "login-page"
      (:raw (login-intro))
      (:div :class "login-box"
        (:div :class "kicker" "IRC operations")
        (:h2 "Sign in")
        (:p :class "tagline" "Use your CLoak administrator account.")
        (when (login-error-message self)
          (:div :role "alert" :class "login-error" (login-error-message self)))
        (:form :method "post" :data-form-only "true" :data-on-submit "/action/login-form/login"
          (:div :class "form-group"
            (:label :class "form-label" :for "username" "Username")
            (:input :class "form-input" :type "text" :name "username"
                    :id "username" :placeholder "admin" :autofocus t
                    :autocomplete "username"))
          (:div :class "form-group"
            (:label :class "form-label" :for "password" "Password")
            (:input :class "form-input" :type "password" :name "password"
                    :id "password" :placeholder "password"
                    :autocomplete "current-password"))
          (:button :type "submit" :class "login-btn"
                   :data-disable-during-request t
                   "Sign In"))))))

;;; -------------------------------------------------------
;;; --- Networks ---

(comp:defcomponent networks-page
  :id "networks-page"
  :render
  (let* ((b (bouncer-instance))
         (cfg (when b (bouncer:bouncer-config b))))
    (spinneret:with-html-string
      (:div :id (comp:component-id self)
        (:div :class "page-header"
          (:h2 "Networks")
          (:p :class "subtitle" "Manage IRC network connections"))
        (when cfg
          (dolist (user (config:config-users cfg))
            (:div :class "card mb-2"
              (:div :class "card-header"
                (:span :class "card-title"
                  (format nil "~a's networks" (config:user-name user))))
              (:div :class "network-list"
                (if (config:user-networks user)
                    (dolist (net (config:user-networks user))
                      (let* ((key (format nil "~a/~a"
                                          (config:user-name user)
                                          (config:network-name net)))
                             (upstream (when b
                                         (gethash key (bouncer:bouncer-upstreams b))))
                             (status (network-status upstream)))
                        (:div :class "network-row"
                          (:div :class "network-info"
                            (:span :class (format nil "status-dot ~a" (status-class status)))
                            (:div
                              (:div :class "network-name" (config:network-name net))
                              (:div :class "network-server"
                                (format nil "~a:~d~a"
                                        (config:network-server net)
                                        (config:network-port net)
                                        (if (config:network-tls net) " (TLS)" "")))))
                          (:div :class "network-actions"
                            (:span :class (badge-class status) (status-label status))
                            (ecase status
                              (:connected
                               (:button :class "btn btn-sm btn-danger"
                                        :data-confirm "Disconnect this IRC network?" :data-on-click "/action/networks-page/disconnect"
                                        :data-param-key key
                                        :data-disable-during-request t
                                        "Disconnect"))
                              (:connecting
                               (:button :class "btn btn-sm" :disabled "disabled"
                                        "Connecting..."))
                              (:disconnected
                               (:button :class "btn btn-sm btn-primary"
                                        :data-on-click "/action/networks-page/connect"
                                        :data-param-key key
                                        :data-disable-during-request t
                                        "Connect"))))
                          (:raw (network-details upstream net key)))))
                    (:p :style "color: var(--text-muted);"
                      "No networks configured."))))))))))

;;; -------------------------------------------------------
;;; Users Component
;;; -------------------------------------------------------

(comp:defcomponent users-page
  :id "users-page"
  :slots ((message :initform nil :accessor users-message))
  :render
  (let* ((b (bouncer-instance))
         (cfg (when b (bouncer:bouncer-config b))))
    (spinneret:with-html-string
      (:div :id (comp:component-id self)
        (:div :class "page-header"
          (:h2 "Accounts")
          (:p :class "subtitle" "Manage bouncer users"))
        (when (users-message self)
          (:div :role "status" :class "alert" (users-message self)))
        ;; User list
        (:div :class "card"
          (:table :class "data-table"
            (:thead
              (:tr
                (:th "Username")
                (:th "Admin")
                (:th "Networks")
                (:th "Actions")))
            (:tbody
              (when cfg
                (dolist (user (config:config-users cfg))
                  (:tr
                    (:td (:a :class "mono link" :href (account-url (config:user-name user))
                           (config:user-name user)))
                    (:td (if (config:user-admin-p user)
                             (:span :class "badge badge-amber" "Admin")
                             (:span :class "badge badge-green" "User")))
                    (:td (format nil "~d" (length (config:user-networks user))))
                    (:td :class "flex gap-1"
                      (:a :class "btn btn-sm" :href (account-url (config:user-name user))
                               "Edit")
                      (:button :class "btn btn-sm btn-danger"
                               :disabled (when (string-equal (config:user-name user)
                                                            (server:session-user (comp:component-session self))) "disabled")
                               :data-confirm "Delete this account and its network configuration?" :data-on-click "/action/users-page/delete-user"
                               :data-param-username (config:user-name user)
                               :data-disable-during-request t
                               "Delete"))))))))
        ;; Add user form
        (:div :class "card mt-2"
          (:div :class "card-header"
            (:span :class "card-title" "Add User"))
          (:form :class "form-inline" :method "post" :data-form-only "true" :data-on-submit "/action/users-page/add-user"
            (:div :class "form-row"
              (:div :class "form-group"
                (:label :class "form-label" :for "field-username" "Username")
                (:input :class "form-input" :type "text" :id "field-username" :name "username"
                        :placeholder "newuser" :required t))
              (:div :class "form-group"
                (:label :class "form-label" :for "field-password" "Password")
                (:input :class "form-input" :type "password" :id "field-password" :name "password"
                        :placeholder "password" :required t :minlength "6"))
              (:div :class "form-group"
                (:label :class "form-label" :for "field-admin" "Admin?")
                (:select :class "form-input" :id "field-admin" :name "admin"
                  (:option :value "no" "No")
                  (:option :value "yes" "Yes")))
              (:div :class "form-group" :style "align-self: flex-end;"
                (:button :type "submit" :class "btn btn-primary" "Add User")))))))))

;;; -------------------------------------------------------
;;; User Detail Component
;;; -------------------------------------------------------

(comp:defcomponent user-detail
  :id "user-detail"
  :slots ((target-user :initarg :target-user :initform nil :accessor detail-target-user)
          (message :initform nil :accessor detail-message))
  :render
  (let* ((username (detail-target-user self))
         (b (bouncer-instance))
         (cfg (when b (bouncer:bouncer-config b)))
         (user-cfg (when (and cfg username)
                     (config:find-user username cfg))))
    (spinneret:with-html-string
      (:div :id (comp:component-id self)
        (:div :class "page-header"
          (:div :class "flex" :style "align-items: center; gap: 1rem;"
            (:a :class "btn btn-sm" :href "/users"
                     "Back")
            (:div
              (:h2 (or username "User"))
              (:p :class "subtitle" "User settings and networks"))))
        (when (detail-message self)
          (:div :role "status" :class "alert" (detail-message self)))
        (if (null user-cfg)
            (:div :class "card"
              (:p :style "padding: 2rem; text-align: center; color: var(--surface2);"
                "User not found."))
            (progn
              ;; User settings card
              (:div :class "card"
                (:div :class "card-header"
                  (:span :class "card-title" "User Settings"))
                (:form :class "form-inline" :method "post" :data-form-only "true" :data-on-submit "/action/user-detail/save-user"
                  (:input :type "hidden" :name "username" :value username)
                  (:div :class "form-row"
                    (:div :class "form-group"
                      (:label :class "form-label" :for "field-password" "New Password (leave blank to keep)")
                      (:input :class "form-input" :type "password" :id "field-password" :name "password"
                              :placeholder "unchanged"))
                    (:div :class "form-group"
                      (:label :class "form-label" :for "field-admin" "Admin?")
                      (:select :class "form-input" :id "field-admin" :name "admin"
                        :disabled (when (string-equal username (server:session-user (comp:component-session self))) "disabled")
                        (:option :value "no"
                          :selected (unless (config:user-admin-p user-cfg) "selected")
                          "No")
                        (:option :value "yes"
                          :selected (when (config:user-admin-p user-cfg) "selected")
                          "Yes")))
                    (:div :class "form-group" :style "align-self: flex-end;"
                      (:button :type "submit" :class "btn btn-primary" "Save")))))

              ;; Networks card
              (:div :class "card mt-2"
                (:div :class "card-header"
                  (:span :class "card-title" "Networks"))
                (if (config:user-networks user-cfg)
                    (:table :class "data-table"
                      (:thead
                        (:tr
                          (:th "Network")
                          (:th "Server")
                          (:th "Nick")
                          (:th "TLS")
                          (:th "Channels")
                          (:th "Actions")))
                      (:tbody
                        (dolist (net (config:user-networks user-cfg))
                          (:tr
                            (:td (:a :class "mono link" :href (account-url username (config:network-name net))
                                   (config:network-name net)))
                            (:td :class "mono"
                              (format nil "~a:~d" (config:network-server net)
                                      (config:network-port net)))
                            (:td :class "mono" (or (config:network-nick net) "-"))
                            (:td (if (config:network-tls net)
                                     (:span :class "badge badge-green" "Yes")
                                     (:span :class "badge badge-red" "No")))
                            (:td (format nil "~d" (length (config:network-autojoin net))))
                            (:td :class "flex gap-1"
                              (:a :class "btn btn-sm" :href (account-url username (config:network-name net))
                                       "Edit")
                              (:button :class "btn btn-sm btn-danger"
                                       :data-confirm "Delete this network configuration?" :data-on-click "/action/user-detail/delete-network"
                                       :data-param-username username
                                       :data-param-network (config:network-name net)
                                       "Delete"))))))
                    (:p :style "padding: 1rem; color: var(--surface2);"
                      "No networks configured.")))

              ;; Add network form
              (:div :class "card mt-2"
                (:div :class "card-header"
                  (:span :class "card-title" "Add Network"))
                (:form :class "form-inline" :method "post" :data-form-only "true" :data-on-submit "/action/user-detail/add-network"
                  (:input :type "hidden" :name "username" :value username)
                  (:div :class "form-row"
                    (:div :class "form-group"
                      (:label :class "form-label" :for "field-name" "Name")
                      (:input :class "form-input" :type "text" :id "field-name" :name "name"
                              :placeholder "libera" :required t))
                    (:div :class "form-group"
                      (:label :class "form-label" :for "field-server" "Server")
                      (:input :class "form-input" :type "text" :id "field-server" :name "server"
                              :placeholder "irc.libera.chat" :required t))
                    (:div :class "form-group"
                      (:label :class "form-label" :for "field-port" "Port")
                      (:input :class "form-input" :type "number" :id "field-port" :name "port" :min 1 :max 65535 :required t
                              :value "6697"))
                    (:div :class "form-group"
                      (:label :class "form-label" :for "field-nick" "Nick")
                      (:input :class "form-input" :type "text" :id "field-nick" :name "nick"
                              :placeholder "mynick" :required t))
                    (:div :class "form-group" :style "align-self: flex-end;"
                      (:button :type "submit" :class "btn btn-primary" "Add Network")))))))))))

;;; -------------------------------------------------------
;;; Network Edit Component
;;; -------------------------------------------------------

(comp:defcomponent network-edit
  :id "network-edit"
  :slots ((target-user :initarg :target-user :initform nil :accessor netedit-target-user)
          (target-network :initarg :target-network :initform nil :accessor netedit-target-network)
          (message :initform nil :accessor netedit-message))
  :render
  (let* ((username (netedit-target-user self))
         (netname (netedit-target-network self))
         (b (bouncer-instance))
         (cfg (when b (bouncer:bouncer-config b)))
         (net-cfg (when (and cfg username netname)
                    (config:find-network username netname cfg))))
    (spinneret:with-html-string
      (:div :id (comp:component-id self)
        (:div :class "page-header"
          (:div :class "flex" :style "align-items: center; gap: 1rem;"
            (:a :class "btn btn-sm" :href (account-url username)
                     "Back")
            (:div
              (:h2 (format nil "~a / ~a" (or username "") (or netname "")))
              (:p :class "subtitle" "Network configuration"))))
        (when (netedit-message self)
          (:div :role "status" :class "alert" (netedit-message self)))
        (if (null net-cfg)
            (:div :class "card"
              (:p :style "padding: 2rem; text-align: center; color: var(--surface2);"
                "Network not found."))
            (:div :class "card"
              (:div :class "card-header"
                (:span :class "card-title" "Connection"))
              (:form :method "post" :data-form-only "true" :data-on-submit "/action/network-edit/save-network"
                (:input :type "hidden" :name "username" :value username)
                (:input :type "hidden" :name "orig-name" :value netname)
                (:div :class "form-grid"
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-name" "Network Name")
                    (:input :class "form-input" :type "text" :id "field-name" :name "name"
                            :value (config:network-name net-cfg) :required t))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-server" "Server")
                    (:input :class "form-input" :type "text" :id "field-server" :name "server"
                            :value (config:network-server net-cfg) :required t))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-port" "Port")
                    (:input :class "form-input" :type "number" :id "field-port" :name "port" :min 1 :max 65535 :required t
                            :value (format nil "~d" (config:network-port net-cfg))))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-tls" "TLS")
                    (:select :class "form-input" :id "field-tls" :name "tls"
                      (:option :value "yes"
                        :selected (when (config:network-tls net-cfg) "selected")
                        "Yes")
                      (:option :value "no"
                        :selected (unless (config:network-tls net-cfg) "selected")
                        "No")))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-nick" "Nick")
                    (:input :class "form-input" :type "text" :id "field-nick" :name "nick"
                            :value (or (config:network-nick net-cfg) "")))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-alt-nick" "Alt Nick")
                    (:input :class "form-input" :type "text" :id "field-alt-nick" :name "alt-nick"
                            :value (or (config:network-alt-nick net-cfg) "")
                            :placeholder "optional"))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-ident" "Username (ident)")
                    (:input :class "form-input" :type "text" :id "field-ident" :name "ident"
                            :value (or (config:network-username net-cfg) "")
                            :placeholder "optional"))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-realname" "Real Name")
                    (:input :class "form-input" :type "text" :id "field-realname" :name "realname"
                            :value (or (config:network-realname net-cfg) "CLoak User")))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-server-pass" "Server Password")
                    (:input :class "form-input" :type "password" :id "field-server-pass" :name "server-pass"
                            :placeholder "Leave blank to keep existing password"))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-sasl" "SASL")
                    (:select :class "form-input" :id "field-sasl" :name "sasl"
                      (:option :value "" :selected (unless (config:network-sasl net-cfg) "selected") "None")
                      (:option :value "plain" :selected (when (string-equal "plain" (config:network-sasl net-cfg)) "selected") "PLAIN")))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-sasl-account" "SASL Account")
                    (:input :class "form-input" :type "text" :id "field-sasl-account" :name "sasl-account"
                            :value (or (config:network-sasl-account net-cfg) "")
                            :placeholder "defaults to nick"))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-buffer-size" "Buffer Size")
                    (:input :class "form-input" :type "number" :id "field-buffer-size" :name "buffer-size" :min 1 :max 5000 :required t
                            :value (format nil "~d" (config:network-buffer-size net-cfg))))
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-block-motd" "Block MOTD")
                    (:select :class "form-input" :id "field-block-motd" :name "block-motd"
                      (:option :value "no"
                        :selected (unless (config:network-block-motd net-cfg) "selected")
                        "No")
                      (:option :value "yes"
                        :selected (when (config:network-block-motd net-cfg) "selected")
                        "Yes")))
                (:div :class "flex gap-1 mt-2"
                  (:button :type "submit" :class "btn btn-primary" "Save Network")
                  (:a :class "btn" :href (account-url username)
                           "Cancel"))))

            ;; Channels section (ZNC-style, separate from connection settings)
            (:div :class "card mt-2"
              (:div :class "card-header"
                (:span :class "card-title" "Channels"))
              (if (config:network-autojoin net-cfg)
                  (:table :class "data-table"
                    (:thead
                      (:tr
                        (:th "Channel")
                        (:th "Actions")))
                    (:tbody
                      (dolist (chan (config:network-autojoin net-cfg))
                        (:tr
                          (:td :class "mono" chan)
                          (:td
                            (:button :class "btn btn-sm btn-danger"
                                     :data-confirm "Remove this channel from autojoin?" :data-on-click "/action/network-edit/delete-channel"
                                     :data-param-username username
                                     :data-param-network netname
                                     :data-param-channel chan
                                     "Delete"))))))
                  (:p :style "padding: 1rem; color: var(--surface2);"
                    "No channels configured. Add channels below.")))

            ;; Add channel form
            (:div :class "card mt-2"
              (:div :class "card-header"
                (:span :class "card-title" "Add Channel"))
              (:form :class "form-inline" :method "post" :data-form-only "true" :data-on-submit "/action/network-edit/add-channel"
                (:input :type "hidden" :name "username" :value username)
                (:input :type "hidden" :name "network" :value netname)
                (:div :class "form-row"
                  (:div :class "form-group"
                    (:label :class "form-label" :for "field-channel" "Channel Name")
                    (:input :class "form-input" :type "text" :id "field-channel" :name "channel"
                            :placeholder "#channel" :required t))
                  (:div :class "form-group" :style "align-self: flex-end;"
                    (:button :type "submit" :class "btn btn-primary" "Add Channel")))))))))))

;;; -------------------------------------------------------
;;; Config Component
;;; -------------------------------------------------------

(comp:defcomponent config-page
  :id "config-page"
  :slots ((message :initform nil :accessor config-message))
  :render
  (let* ((b (bouncer-instance))
         (cfg (when b (bouncer:bouncer-config b))))
    (spinneret:with-html-string
      (:div :id (comp:component-id self)
        (:div :class "page-header"
          (:h2 "Settings")
          (:p :class "subtitle" "View and manage bouncer settings"))

        (when (config-message self)
          (:div :role "status" :class "alert" (config-message self)))

        ;; Listener Settings
        (:div :class "card"
          (:div :class "card-header"
            (:span :class "card-title" "IRC Listener"))
          (:form :method "post" :data-form-only "true" :data-on-submit "/action/config-page/save-listener"
            (:div :class "form-grid"
              (:div :class "form-group"
                (:label :class "form-label" :for "field-listen-host" "Listen Host")
                (:input :class "form-input" :type "text" :id "field-listen-host" :name "listen-host" :data-fluxion-draft "listener-host"
                        :value (if cfg (config:config-listen-host cfg) "0.0.0.0")))
              (:div :class "form-group"
                (:label :class "form-label" :for "field-listen-port" "Listen Port")
                (:input :class "form-input" :type "number" :id "field-listen-port" :name "listen-port" :min 1 :max 65535 :required t
                        :value (format nil "~d" (if cfg (config:config-listen-port cfg) 6697))))
              (:div :class "form-group"
                (:label :class "form-label" :for "field-listen-tls" "TLS")
                (:select :class "form-input" :id "field-listen-tls" :name "listen-tls"
                  (:option :value "yes"
                    :selected (when (and cfg (config:config-listen-tls cfg)) "selected")
                    "Enabled")
                  (:option :value "no"
                    :selected (when (or (null cfg) (not (config:config-listen-tls cfg))) "selected")
                    "Disabled")))
              (:div :class "form-group"
                (:label :class "form-label" :for "field-tls-cert" "TLS Certificate Path")
                (:input :class "form-input" :type "text" :id "field-tls-cert" :name "tls-cert"
                        :value (or (and cfg (config:config-tls-cert cfg)) "")
                        :placeholder "/etc/letsencrypt/live/example.com/fullchain.pem"))
              (:div :class "form-group"
                (:label :class "form-label" :for "field-tls-key" "TLS Key Path")
                (:input :class "form-input" :type "text" :id "field-tls-key" :name "tls-key"
                        :value (or (and cfg (config:config-tls-key cfg)) "")
                        :placeholder "/etc/letsencrypt/live/example.com/privkey.pem")))
            (:div :style "padding: 0 1rem 1rem;"
              (:div :class "flex gap-1"
                (:button :type "submit" :class "btn btn-primary"
                         :data-disable-during-request t
                         "Save Listener Settings")
                (:span :style "font-size: 0.75rem; color: var(--subtext0); align-self: center;"
                  "Requires restart to take effect")))))

        ;; Web Admin Settings
        (:div :class "card mt-2"
          (:div :class "card-header"
            (:span :class "card-title" "Web Admin"))
          (:form :method "post" :data-form-only "true" :data-on-submit "/action/config-page/save-web"
            (:div :class "form-grid"
              (:div :class "form-group"
                (:label :class "form-label" :for "field-web-host" "Web Host")
                (:input :class "form-input" :type "text" :id "field-web-host" :name "web-host" :data-fluxion-draft "admin-host"
                        :value (if cfg (config:config-web-host cfg) "127.0.0.1")))
              (:div :class "form-group"
                (:label :class "form-label" :for "field-web-port" "Web Port")
                (:input :class "form-input" :type "number" :id "field-web-port" :name "web-port" :min 1 :max 65535 :required t
                        :value (format nil "~d" (if cfg (config:config-web-port cfg) 8076))))
              (:div :class "form-group"
                (:label :class "form-label" :for "field-log-level" "Log Level")
                (:select :class "form-input" :id "field-log-level" :name "log-level"
                  (:option :value "debug"
                    :selected (when (and cfg (eq (config:config-log-level cfg) :debug)) "selected")
                    "Debug")
                  (:option :value "info"
                    :selected (when (or (null cfg) (eq (config:config-log-level cfg) :info)) "selected")
                    "Info")
                  (:option :value "warn"
                    :selected (when (and cfg (eq (config:config-log-level cfg) :warn)) "selected")
                    "Warn")
                  (:option :value "error"
                    :selected (when (and cfg (eq (config:config-log-level cfg) :error)) "selected")
                    "Error"))))
            (:div :style "padding: 0 1rem 1rem;"
              (:div :class "flex gap-1"
                (:button :type "submit" :class "btn btn-primary"
                         :data-disable-during-request t
                         "Save Web Settings")
                (:span :style "font-size: 0.75rem; color: var(--subtext0); align-self: center;"
                  "Requires restart to take effect")))))

        ;; Playback
        (:div :class "card mt-2"
          (:div :class "card-header"
            (:span :class "card-title" "Playback"))
          (:form :method "post" :data-form-only "true" :data-on-submit "/action/config-page/save-playback"
            (:div :class "form-grid"
              (:div :class "form-group"
                (:label :class "form-label" :for "field-playback-lines" "Backlog Lines (per channel)")
                (:input :class "form-input" :type "number" :id "field-playback-lines" :name "playback-lines"
                        :min "0" :max "5000"
                        :value (format nil "~d" (if cfg (config:config-playback-lines cfg) 100)))))
            (:div :style "padding: 0 1rem 1rem;"
              (:div :class "flex gap-1"
                (:button :type "submit" :class "btn btn-primary"
                         :data-disable-during-request t
                         "Save Playback Settings")
                (:span :style "font-size: 0.75rem; color: var(--subtext0); align-self: center;"
                  "Most recent N messages replayed on each client connect (applies immediately)")))))

        ;; Raw Config
        (:div :class "card mt-2"
          (:div :class "card-header"
            (:span :class "card-title" "Configuration preview (credentials omitted)")
            (:div :class "flex gap-1"
              (:button :class "btn btn-sm"
                       :data-confirm "Reload configuration and discard unsaved changes?" :data-on-click "/action/config-page/reload"
                       :data-disable-during-request t
                       "Reload from Disk")
              (:button :class "btn btn-sm btn-primary"
                       :data-on-click "/action/config-page/save"
                       :data-disable-during-request t
                       "Save to Disk")))
          (:pre :style "font-family: var(--mono); font-size: 0.8rem; color: var(--subtext1); padding: 1rem; background: var(--mantle); border-radius: var(--radius); overflow-x: auto; white-space: pre-wrap;"
            (if cfg
                (with-output-to-string (s)
                  (let ((*print-pretty* t)
                        (*print-case* :downcase))
                    (write (public-config cfg) :stream s)))
                "No configuration loaded."))))))
)

;;; -------------------------------------------------------
;;; Change Password Component
;;; -------------------------------------------------------

(comp:defcomponent change-password-form
  :id "change-password"
  :slots ((error-message :initform nil :accessor change-pw-error)
          (success-message :initform nil :accessor change-pw-success))
  :render
  (spinneret:with-html-string
    (:div :id (comp:component-id self) :class "login-page"
      (:raw (login-intro))
      (:div :class "login-box"
        (:h2 "Set a new password")
        (:div :class "tagline" "Choose a password to continue to the console.")
        (when (change-pw-error self)
          (:div :role "alert" :class "login-error" (change-pw-error self)))
        (when (change-pw-success self)
          (:div :class "badge badge-green" :style "display: block; text-align: center; margin-bottom: 1rem; padding: 0.5rem;"
            (change-pw-success self)))
        (:form :method "post" :data-form-only "true" :data-on-submit "/action/change-password/change"
          (:div :class "form-group"
            (:label :class "form-label" :for "field-new-password" "New Password")
            (:input :type "password" :id "field-new-password" :name "new-password"
                    :class "form-input"
                    :placeholder "Enter new password"
                    :required t
                    :minlength "6"))
          (:div :class "form-group"
            (:label :class "form-label" :for "field-confirm-password" "Confirm Password")
            (:input :type "password" :id "field-confirm-password" :name "confirm-password"
                    :class "form-input"
                    :placeholder "Confirm new password"
                    :required t))
          (:button :type "submit" :class "login-btn"
                   :data-disable-during-request t
                   "Set Password"))))))

;;; -------------------------------------------------------
;;; Buffers Component
;;; -------------------------------------------------------

(defun format-message-time (universal-time)
  "Format a universal time as HH:MM:SS for display."
  (multiple-value-bind (sec min hour)
      (decode-universal-time universal-time 0)
    (format nil "~2,'0d:~2,'0d:~2,'0d" hour min sec)))

(comp:defcomponent buffers-page
  :id "buffers-page"
  :slots ((expanded-buffer :initform nil :accessor buffers-expanded))
  :render
  (let* ((b (bouncer-instance))
         (buffers (when b (bouncer:bouncer-buffers b)))
         (buffer-keys nil)
         (expanded (buffers-expanded self)))
    ;; Collect buffer keys
    (when buffers
      (maphash (lambda (key val)
                 (declare (ignore val))
                 (push key buffer-keys))
               buffers)
      (setf buffer-keys (sort buffer-keys #'string<)))
    (spinneret:with-html-string
      (:div :id (comp:component-id self)
        (:div :class "page-header"
          (:h2 "Playback")
          (:p :class "subtitle"
            (format nil "~d active buffers" (length buffer-keys))))
        (:input :class "filter" :type "search" :placeholder "Filter buffers" :aria-label "Filter buffers" :data-filter ".data-table tbody tr")
        (:div :class "card"
          (:table :class "data-table"
            (:thead
              (:tr
                (:th "Buffer")
                (:th "Messages")
                (:th "Oldest (UTC)")
                (:th "Latest (UTC)")
                (:th "")))
            (:tbody
              (if buffer-keys
                  (dolist (key buffer-keys)
                    (let* ((buf (gethash key buffers))
                           (count (cloak.buffer:buffer-count buf))
                           (msgs (when (> count 0)
                                   (cloak.buffer:buffer-messages-all buf)))
                           (latest (when msgs
                                     (cloak.buffer:stored-message-time
                                      (car (last msgs))))))
                      (:tr
                        (:td :class "mono" key)
                        (:td (format nil "~d" count))
                        (:td :class "mono" (if msgs (utc-date (cloak.buffer:stored-message-time (first msgs))) "-"))
                        (:td :class "mono"
                          (if latest
                              (utc-date latest)
                              "-"))
                        (:td
                          (if (string= key expanded)
                              (:button :class "btn btn-sm"
                                       :data-on-click "/action/buffers-page/collapse"
                                       "Hide")
                              (:button :class "btn btn-sm"
                                       :data-on-click "/action/buffers-page/expand"
                                       :data-param-key key
                                       "View"))))))
                  (:tr
                    (:td :colspan "5"
                         :style "text-align: center; color: var(--surface2); padding: 2rem;"
                      "No buffers yet. Connect to a network to start buffering."))))))

        ;; Expanded buffer messages
        (when (and expanded buffers)
          (let ((buf (gethash expanded buffers)))
            (when buf
              (:div :class "card mt-2"
                (:div :class "card-header"
                  (:span :class "card-title" (format nil "Messages: ~a" expanded))
                  (:button :class "btn btn-sm btn-danger"
                           :data-confirm "Permanently clear the messages in this buffer?" :data-on-click "/action/buffers-page/clear"
                           :data-param-key expanded
                           "Clear Buffer"))
                (:input :class "filter" :type "search" :placeholder "Search messages" :aria-label "Search messages" :data-filter ".message-row")
                (:div :style "max-height: 400px; overflow-y: auto; padding: 0.5rem 1rem; background: var(--mantle); border-radius: 0 0 var(--radius) var(--radius);"
                  (let ((msgs (cloak.buffer:buffer-messages-all buf)))
                    (if msgs
                        (dolist (msg msgs)
                          (:div :class "message-row" :style "overflow-wrap:anywhere; font-family: var(--mono); font-size: 0.9rem; padding: 0.2rem 0; border-bottom: 1px solid var(--surface0);"
                            (:span :style "color: var(--subtext0); margin-right: 0.5rem;"
                              (format-message-time (cloak.buffer:stored-message-time msg)))
                            (:span :style "color: var(--text);"
                              (cloak.buffer:stored-message-raw msg))))
                        (:p :style "color: var(--surface2); text-align: center; padding: 1rem;"
                          "Buffer is empty."))))))))))))

;;; -------------------------------------------------------
;;; Modules Component
;;; -------------------------------------------------------

(comp:defcomponent modules-page
  :id "modules-page"
  :slots ((message :initform nil :accessor modules-message)
          (detail-module :initform nil :accessor modules-detail))
  :render
  (let* ((registered (modules:list-registered-modules))
         (detail-name (modules-detail self))
         (detail-mod (when detail-name (modules:active-module detail-name)))
         (detail-reg (when detail-name (modules:find-module-registration detail-name))))
    (spinneret:with-html-string
      (:div :id (comp:component-id self)
        (:div :class "page-header"
          (:h2 "Modules")
          (:p :class "subtitle"
            (format nil "~d available, ~d loaded"
                    (length registered) (hash-table-count modules:*active-modules*))))
        (when (modules-message self)
          (:div :role "status" :class "alert" (modules-message self)))

        (:input :class "filter" :type "search" :placeholder "Find a module" :aria-label "Find a module" :data-filter ".module-card")
        ;; Module list as cards
        (:div :class "module-grid"
          (dolist (entry registered)
            (let* ((name (car entry))
                   (plist (cdr entry))
                   (desc (getf plist :description))
                   (scope (getf plist :scope))
                   (ver (getf plist :version))
                   (author (getf plist :author))
                   (source (getf plist :source))
                   (active (modules:module-active-p name)))
              (:div :class (if active "module-card module-active" "module-card")
                (:div :class "module-card-header"
                  (:div
                    (:div :class "module-name"
                      name
                      (when ver
                        (:span :style "font-size: 0.7rem; color: var(--subtext0); margin-left: 0.5rem;"
                          (format nil "v~a" ver))))
                    (:div :class "module-desc" (or desc ""))
                    (when author
                      (:div :style "font-size: 0.7rem; color: var(--subtext0); margin-top: 0.25rem;"
                        (format nil "by ~a" author))))
                  (:div :class "module-card-actions"
                    (when (eq source :plugin)
                      (:span :class "badge" :style "background: var(--mauve); color: var(--base);"
                        "plugin"))
                    (:span :class (if (eq scope :network)
                                      "badge badge-amber"
                                      "badge badge-green")
                      (if (eq scope :network) "network" "global"))
                    (if active
                        (:button :class "btn btn-sm btn-danger"
                                 :data-confirm "Disable this module?" :data-on-click "/action/modules-page/disable"
                                 :data-param-name name
                                 "Disable")
                        (:button :class "btn btn-sm btn-primary"
                                 :data-on-click "/action/modules-page/enable"
                                 :data-param-name name
                                 "Enable"))))
                ;; Settings link for active modules that have settings
                (when active
                  (let ((mod-instance (modules:active-module name)))
                    (when (and mod-instance (modules:module-settings-html mod-instance))
                      (if (string-equal detail-name name)
                          ;; Settings panel expanded inline
                          (:div :class "module-card-settings"
                            :style "border-top: 1px solid var(--surface1); padding: 0.75rem; background: var(--mantle);"
                            (:div :style "display: flex; justify-content: space-between; align-items: center; margin-bottom: 0.5rem;"
                              (:span :style "font-weight: 600; font-size: 0.85rem;"
                                (format nil "~a Settings" name))
                              (:button :class "btn btn-sm"
                                       :data-on-click "/action/modules-page/hide-settings"
                                       "Close"))
                            (:form :method "post" :data-form-only "true" :data-on-submit "/action/modules-page/save-settings"
                              (:input :type "hidden" :name "module-name" :value name)
                              (:raw (modules:module-settings-html mod-instance))
                              (:div :style "margin-top: 0.5rem;"
                                (:button :type "submit" :class "btn btn-sm btn-primary"
                                  "Save"))))
                          ;; Collapsed — show settings button
                          (:div :class "module-card-footer"
                            (:button :class "btn btn-sm"
                                     :data-on-click "/action/modules-page/show-settings"
                                     :data-param-name name
                                     "Settings"))))))))))))))
