;;;; Shared console chrome. All paths are local to the standalone image.
(in-package #:cloak.web)

(defvar *web-app* nil)

(defun account-url (name &optional network)
  (let ((base (format nil "/users/~a" (quri:url-encode name))))
    (if network (format nil "~a/networks/~a" base (quri:url-encode network)) base)))

(defun utc-date (time)
  (if (and time (plusp time))
      (multiple-value-bind (s m h day month year) (decode-universal-time time 0)
        (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d" year month day h m s))
      "Not yet"))

(defun details (&rest rows)
  (spinneret:with-html-string
    (:dl :class "details"
      (loop for (key value) on rows by #'cddr
            do (:div (:dt key) (:dd (princ-to-string (or value "None"))))))))

(defun joined-channels (upstream)
  (when (and upstream (upstream:upstream-connected-p upstream))
    (sort (alex:hash-table-keys (upstream:upstream-channels upstream)) #'string-lessp)))

(defun network-details (up net key)
  (spinneret:with-html-string
    (:details
      (:summary "Connection details")
      (:raw (details "Account / network" key "Requested nick" (config:network-nick net)
                     "Current nick" (and up (upstream:upstream-connected-p up) (upstream:upstream-nick up))
                     "Reconnect attempts" (when up (upstream:upstream-reconnect-attempts up))
                     "Capabilities" (when (and up (upstream:upstream-cap-enabled up))
                                      (format nil "~{~a~^, ~}" (upstream:upstream-cap-enabled up)))
                     "Joined channels" (let ((channels (joined-channels up)))
                                         (when channels (format nil "~{~a~^, ~}" channels))))))))
(defparameter *sections*
  '(("Monitor" ("dashboard" "Overview" "/") ("networks" "Networks" "/networks")
               ("clients" "Clients" "/clients") ("channels" "Channels" "/channels")
               ("buffers" "Playback" "/buffers"))
    ("Manage" ("modules" "Modules" "/modules") ("users" "Accounts" "/users")
              ("config" "Settings" "/config"))
    ("System" ("diagnostics" "Diagnostics" "/diagnostics") ("events" "Events" "/events"))))

(defun icon (name)
  (let ((path (cdr (assoc name
              '(("dashboard" . "M3 3h7v7H3zM14 3h7v7h-7zM3 14h7v7H3zM14 14h7v7h-7z")
                ("networks" . "M9 3h6v5H9zM3 16h6v5H3zM15 16h6v5h-6zM12 8v4m-6 4v-4h12v4")
                ("clients" . "M3 4h18v13H3zM8 21h8m-4 0v-4")
                ("channels" . "M10 3 6 21M18 3l-4 18M4 9h17M3 15h17")
                ("buffers" . "M3 5v5h5M3.5 10a9 9 0 1 1 2 8M12 7v5l4 2")
                ("modules" . "m12 2 9 5v10l-9 5-9-5V7zM3 7l9 5 9-5M12 12v10M8 4.4l9 5")
                ("users" . "M2 20v-1q0-5 6-5t6 5v1M8 4a4 4 0 1 0 .01 0M16 5q6 3 0 6M17 14q5 1 5 6")
                ("config" . "M3 7h4m5 0h9M3 17h9m5 0h4M7 5h5v4H7zM12 15h5v4h-5z")
                ("diagnostics" . "M2 12h5l3-9 4 18 3-9h5")
                ("events" . "M8 5h13M8 12h13M8 19h13M3 5h.5M3 12h.5M3 19h.5")
                ("theme" . "M12 7a5 5 0 1 0 .01 0M12 2v2m0 16v2M2 12h2m16 0h2M5 5l1 1m12 12 1 1M5 19l1-1M18 6l1-1")
                ("exit" . "M10 4H4v16h6m-1-8h12m-5-5 5 5-5 5")
                ("arrow" . "M4 12h16m-6-6 6 6-6 6")
                ("menu" . "M3 6h18M3 12h18M3 18h18")
                ("listener" . "M12 12h.01M8 8q-4 4 0 8m8-8q4 4 0 8M5 5q-7 7 0 14M19 5q7 7 0 14"))
              :test #'equal))))
    (format nil "<svg class=\"icon\" aria-hidden=\"true\" viewBox=\"0 0 24 24\"><path d=\"~a\"/></svg>" path)))

(defun brand ()
  (spinneret:with-html-string
    (:a :href "/" :class "brand"
      (:img :src "/static/mark.svg" :alt "" :width 40 :height 40) "CLoak")))

(defun theme-switch ()
  (spinneret:with-html-string
    (:button :class "theme" :type "button" :title "Switch colour theme"
             :aria-label "Switch colour theme" (:raw (icon "theme")))))

(defun waves (login-p)
  (with-output-to-string (s)
    (write-string "<svg class='waves' viewBox='0 0 1000 300' preserveAspectRatio='none' fill='none' aria-hidden='true'>" s)
    (dotimes (i 35)
      (format s "<path d='M-50 ~d C230 ~d 285 ~d 522 ~d S810 ~d 1050 ~d' stroke='~a' stroke-width='.8' opacity='~a'/>"
              (+ (if login-p 195 130) (* 5 i)) (+ (if login-p 110 -50) (* 10 i))
              (- (if login-p 332 385) (* i 4)) (+ (if login-p 231 190) (* i 3))
              (+ (if login-p 162 10) (* i 8)) (+ (if login-p 227 71) (* i 5))
              (if (< i 30) "#64cfed" "#edac85") (if login-p ".38" ".21")))
    (write-string "</svg>" s)))

(defparameter *wave-art* (waves nil))
(defparameter *login-art* (waves t))

(defun login-intro ()
  (spinneret:with-html-string
    (:div :class "intro ocean"
      (:raw *login-art*) (:raw (brand))
      (:h1 "Stay connected." (:span "Even when" (:br) "you're not."))
      (:small "Paren.Works / IRC infrastructure"))
    (:raw (theme-switch))))

(defun nav-item (entry current)
  (destructuring-bind (id label href) entry
    (spinneret:with-html-string
      (:a :href href :class "nav-item" :aria-current (when (equal id current) "page")
          (:raw (icon id)) label))))

(defun frame (page user content)
  (let* ((active (if (member page '("user-detail" "network-edit") :test #'equal) "users" page))
         (group (find-if (lambda (s) (assoc active (rest s) :test #'equal)) *sections*))
         (title (second (assoc active (rest group) :test #'equal))))
    (spinneret:with-html-string
      (:div :id "app-shell" :class "app-shell"
        (:a :href "#content" :class "skip" "Skip navigation")
        (:nav :id "sidebar" :class "sidebar" :aria-label "Console"
          (:raw (brand))
          (:div :class "sidebar-nav"
            (dolist (section *sections*)
              (:div :class "nav-section" (first section))
              (dolist (item (rest section)) (:raw (nav-item item active)))))
          (:div :class "sidebar-footer"
            (:div :class "avatar" (string-upcase (subseq user 0 (min 2 (length user)))))
            (:a :href "/change-password" :title "Change password" (:strong user) (:small "Administrator"))
            (:a :href "/logout" :title "Sign out" :aria-label "Sign out" (:raw (icon "exit")))))
        (:div :class "workspace"
          (:header :class "bar"
            (:button :type "button" :class "menu" :aria-label "Toggle navigation"
                     :aria-controls "sidebar" :aria-expanded "false" (:raw (icon "menu")))
            (:span :class "crumb" (first group)) (:span :class "slash" "/") (:strong title)
            (:div :class "tools"
              (:span :hidden t :id "heartbeat")
              (:span :class "stream" :id "stream" "Connecting")
              (:time :id "utc" :aria-label "UTC time")
              (:raw (theme-switch))))
          (:main :class "main-content" :id "content"
            (:div :id "form-notice" :role "alert") (:raw content))
          (:footer (:span (format nil "CLoak ~a" (cloak:version))) (:span "Paren.Works / Fluxion")))))))

(defun public-config (cfg)
  (let ((copy (config:config-to-plist cfg)))
    (dolist (user (getf copy :users))
      (remf user :password-hash)
      (dolist (network (getf user :networks))
        (remf network :password)))
    copy))
