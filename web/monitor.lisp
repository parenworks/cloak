;;;; Live, read-only views. No session or browser work runs on an IRC thread.
(in-package #:cloak.web)

(defun admin-session-p (session)
  (let* ((b (bouncer-instance))
         (account (and b session (server:authenticated-p session)
                       (config:find-user (server:session-user session) (bouncer:bouncer-config b)))))
    (and account (config:user-admin-p account))))

(defun recover-console-p (component session)
  (declare (ignore component))
  (and (admin-session-p session) (not (must-change-password-p session))))

(defun console-guard (session)
  (or (server:require-auth session)
      (unless (admin-session-p session)
        (list 403 '(:content-type "text/plain") '("Administrator access required.")))
      (when (must-change-password-p session)
        (list 303 '(:location "/change-password") '("Change password")))))

(defun check-settings (action params)
  "Validate before touching the active configuration, including numeric bounds."
  (flet ((port (key)
           (valid:action-field params key :type :integer :min 1 :max 65535))
         (present (key)
           (let ((s (valid:action-field params key)))
             (and s (plusp (length (string-trim '(#\Space #\Tab) s)))))))
    (case action
      (:save-listener
       (cond ((not (present :listen-host)) "Enter a listener host.")
             ((not (port :listen-port)) "Listener port must be between 1 and 65535.")
             ((and (equal "yes" (cdr (assoc :listen-tls params)))
                   (not (and (present :tls-cert) (present :tls-key))))
              "TLS requires both a certificate and key path.")))
      (:save-web
       (cond ((not (present :web-host)) "Enter a web host.")
             ((not (port :web-port)) "Web port must be between 1 and 65535.")))
      (:save-playback
       (unless (valid:action-field params :playback-lines :type :integer :max 5000)
         "Playback must be between 0 and 5000 lines."))
      ((:add-network :save-network)
       (cond ((not (and (present :name) (present :server))) "Enter a network name and server.")
             ((not (port :port)) "Network port must be between 1 and 65535.")
             ((and (eq action :save-network)
                   (not (valid:action-field params :buffer-size :type :integer :min 1 :max 5000)))
              "Buffer size must be between 1 and 5000 messages."))))))

;; Page guards do not run during Fluxion component dispatch.
(defmacro protect-actions (&rest classes)
  `(progn
     ,@(loop for class in classes collect
         `(defmethod comp:handle-action :around ((c ,class) action params)
            (if (recover-console-p c (comp:component-session c))
                (let ((problem (check-settings action params)))
                  (if problem
                      (list (events:make-patch-event "#form-notice"
                              (spinneret:with-html-string
                                (:div :class "alert field-error" problem))
                              :mode "inner"))
                      (cons (events:make-patch-event "#form-notice" "" :mode "inner")
                            (call-next-method))))
                (list (events:make-redirect-event "/")))))))

(protect-actions networks-page users-page user-detail network-edit
                 buffers-page modules-page config-page)

(defun connected-clients (b)
  (bt:with-lock-held ((bouncer:bouncer-lock b))
    (copy-list (bouncer:bouncer-clients b))))

(defun network-rows (b)
  (loop for user in (config:config-users (bouncer:bouncer-config b))
        append (loop for net in (config:user-networks user)
                     for key = (format nil "~a/~a" (config:user-name user) (config:network-name net))
                     for up = (gethash key (bouncer:bouncer-upstreams b))
                     collect (list key (config:network-name net) (config:network-server net)
                                   (network-status up) (length (joined-channels up))))))

(defun event-row (event)
  (destructuring-bind (id time kind description detail) event
    (declare (ignore id))
    (spinneret:with-html-string
      (:raw (icon (case kind (:client "clients") (:network "networks")
                        ((:playback :saved) "buffers") (t "listener"))))
      (:span description (when detail (:small (format nil " / ~a" detail))))
      (:time :title (utc-date time) (format-message-time time)))))

(defun network-row (row)
  (destructuring-bind (key name host state count) row
    (spinneret:with-html-string
      (:a :class "network-row" :href "/networks" :title key
        (:div :class "network-info"
          (:span :class (format nil "status-dot ~a" (status-class state)))
          (:div (:div :class "network-name" name) (:div :class "network-server" host)))
        (:span :class "mono" (format nil "~d ch" count))
        (:span :class (badge-class state) (status-label state))))))

(defun more (title href)
  (spinneret:with-html-string
    (:div :class "card-header" (:h3 title)
      (:a :class "more" :href href :aria-label (format nil "View all: ~a" title)
        "View all" (:raw (icon "arrow"))))))

(defun metric (name label href value)
  (spinneret:with-html-string
    (:a :class "metric" :href href
      (:small label) (:b (:raw (icon name)) (format nil "~:d" value)))))

(defun wire (online)
  (spinneret:with-html-string
    (:div :class (if online "wire" "wire idle") (when online (:i)))))

(defun listener-label (state)
  (ecase state (:polling "Accepting") (:stalled "Stalled") (:stopped "Stopped") (:full "At capacity")))

(comp:defcomponent path-panel
  :id "path-panel"
  :render
  (let* ((b (bouncer-instance))
         (info (downstream:listener-snapshot))
         (state (getf info :state))
         (ready (eq state :polling))
         (clients (length (connected-clients b)))
         (nets (network-rows b))
         (online (count :connected nets :key #'fourth))
         (channels (loop for row in nets sum (fifth row)))
         (messages (loop for buffer being the hash-values of (bouncer:bouncer-buffers b)
                         sum (cloak.buffer:buffer-count buffer))))
    (spinneret:with-html-string
      (:section :id (comp:component-id self) :class "scene"
        (:div :class "ocean"
          (:raw *wave-art*)
          (:div :class "ocean-head" (:span :class "kicker" "Connection path")
            (:a :href "/diagnostics"
                :class (cond ((not ready) "state bad")
                             ((or (null nets) (< online (length nets))) "state warning")
                             (t "state good"))
                (cond ((not ready) (listener-label state))
                      ((null nets) "No networks") ((< online (length nets)) "Degraded")
                      (t "Operational"))))
          (:div :class "flow"
            (:a :class "endpoint" :href "/clients"
              (:div :class "glyph" (:raw (icon "clients")))
              (:strong "Clients") (:small (format nil "~d attached" clients)))
            (:raw (wire (plusp clients)))
            (:a :class "endpoint core" :href "/diagnostics"
              (:div :class "emblem" (:img :src "/static/mark.svg" :alt "" :width 49 :height 49))
              (:strong "CLoak") (:small (listener-label state)))
            (:raw (wire (plusp online)))
            (:a :class "endpoint" :href "/networks"
              (:div :class "glyph" (:raw (icon "networks")))
              (:strong "Networks") (:small (format nil "~d/~d online" online (length nets))))))
        (:div :class "metrics"
          (:raw (metric "networks" "Networks" "/networks" (length nets)))
          (:raw (metric "clients" "Clients" "/clients" clients))
          (:raw (metric "channels" "Channels" "/channels" channels))
          (:raw (metric "buffers" "Messages" "/buffers" messages)))))))

(defun session-view (component name)
  (comp:render (server:session-component (comp:component-session component) name)))

(comp:defcomponent dashboard
  :id "dashboard"
  :render
  (spinneret:with-html-string
    (:div :id (comp:component-id self)
      (:div :class "summary-line" (:h1 "Overview")
        (:div :class "uptime" "Uptime "
          (let ((start (bouncer:bouncer-start-time (bouncer-instance))))
            (:span :data-uptime (- (get-universal-time) start) (format-uptime start)))))
      (:raw (session-view self "path-panel"))
      (:div :class "split"
        (:section :class "card" (:raw (more "Networks" "/networks"))
          (:raw (session-view self "network-summary")))
        (:section :class "card recent" (:raw (more "Recent activity" "/events"))
          (:raw (session-view self "activity")))))))

(comp:defcomponent events-page
  :id "events"
  :render
  (spinneret:with-html-string
    (:div :id (comp:component-id self)
      (:div :class "page-header" (:h1 "Events")
        (:p :class "subtitle" "Last 100 operational events. Times in UTC."))
      (:section :class "card" (:raw (session-view self "activity"))))))

(comp:defcomponent diagnostics
  :id "diagnostics"
  :render
  (let* ((info (downstream:listener-snapshot))
         (state (getf info :state)))
    (spinneret:with-html-string
      (:div :id (comp:component-id self)
        (:div :class "page-header" (:h1 "Diagnostics")
          (:p :class "subtitle" "Local listener progress and setup counters since startup. Times in UTC."))
        (:section :class "card"
          (:div :class "card-header" (:h3 "IRC listener")
            (:span :class (if (eq state :polling) "state good" "state bad") (listener-label state)))
          (:raw (details "Bound address" (getf info :address)
                         "Transport" (if (getf info :tls) "TLS" "Plain TCP")
                         "Last accept" (utc-date (getf info :last))
                         "Pending setups" (format nil "~d / ~d" (getf info :pending) (getf info :limit))
                         "TLS handshakes" (getf info :handshakes)
                         "Registering" (- (getf info :pending) (getf info :handshakes))
                         "TLS timeouts" (getf info :tls-timeouts)
                         "IRC timeouts" (getf info :irc-timeouts)
                         "Refused at capacity" (getf info :rejected))))
        (:section :class "card mt-2"
          (:div :class "card-header" (:h3 "Runtime"))
          (:raw (details "Bouncer" (cloak:version) "Web server" (server:app-server *web-app*)
                         "Storage" (cloak.operations:storage-status)
                         "Last playback save" (utc-date (cloak.operations:last-saved))))
          (:p "Accepting means the listener loop is advancing. Check TLS and IRC from outside the host with "
              (:code "test/check-listener.py") "."))))))

(defun inventory (id title columns rows empty)
  (spinneret:with-html-string
    (:div :id id
      (:div :class "page-header" (:h1 title)
        (:p :class "subtitle" (format nil "~d ~a" (length rows) (string-downcase title))))
      (:div :class "card"
        (if rows
            (:table :class "data-table"
              (:thead (:tr (dolist (col columns) (:th col))))
              (:tbody (dolist (row rows)
                        (:tr (dolist (value row) (:td :class "mono" (princ-to-string (or value "-"))))))))
            (:p :class "empty" empty))))))

(comp:defcomponent clients-page
  :id "clients"
  :render
  (inventory (comp:component-id self) "Clients"
             '("Nickname" "Ident" "Account" "Network" "Attached (UTC)" "Playback (UTC)")
             (loop for c in (connected-clients (bouncer-instance))
                   collect (list (downstream:client-nick c) (downstream:client-ident c)
                                 (downstream:client-user c) (downstream:client-network c)
                                 (utc-date (downstream:client-attached-at c))
                                 (utc-date (downstream:client-last-playback c))))
             "No IRC clients attached. Connected networks remain online."))

(comp:defcomponent channels-page
  :id "channels"
  :render
  (let ((b (bouncer-instance)))
    (inventory (comp:component-id self) "Channels" '("Channel" "Account / network" "Members" "Buffered")
               (loop for key in (sort (alex:hash-table-keys (bouncer:bouncer-upstreams b)) #'string<)
                     for up = (gethash key (bouncer:bouncer-upstreams b))
                     append (loop for name in (joined-channels up)
                                  for names = (gethash name (upstream:upstream-channel-nicks up))
                                  for buf = (gethash (format nil "~a/~a" key (string-downcase name))
                                                     (bouncer:bouncer-buffers b))
                                  collect (list name key (and names (hash-table-count names))
                                                (if buf (cloak.buffer:buffer-count buf) 0))))
               "No joined channels.")))

(defun register-monitor (app)
  (server:register-component-factory app "heartbeat" (lambda () (make-instance 'heartbeat))
    :recover #'recover-console-p)
  (dolist (entry '(("dashboard" dashboard) ("events" events-page)
                   ("clients" clients-page) ("channels" channels-page)
                   ("diagnostics" diagnostics) ("path-panel" path-panel)))
    (destructuring-bind (id class) entry
      (server:register-component-factory app id (lambda () (make-instance class))
        :recover (unless (member class '(dashboard events-page)) #'recover-console-p))))
  (flet ((collection (id renderer)
           (server:register-component-factory app id
             (lambda ()
               (comp:make-keyed-collection :id id :source (cells:make-cell nil)
                                          :key #'first :render renderer))
             :recover #'recover-console-p)))
    (collection "activity" #'event-row)
    (collection "network-summary" #'network-row)))

(defun sync-collections (session)
  (setf (cells:cell-value (comp:collection-source (server:session-component session "activity")))
        (cloak.operations:recent-events)
        (cells:cell-value (comp:collection-source (server:session-component session "network-summary")))
        (network-rows (bouncer-instance))))

(defvar *monitor* nil)
(defvar *monitor-running* nil)
(defvar *monitor-lock* (bt:make-lock "web monitor"))

(defun refresh-console ()
  ;; Session components are shared by tabs, so never rely on the last URL
  ;; visited for authorization or replace the shell of another view.
  (bt:with-lock-held (*monitor-lock*)
    (when *web-app*
      (dolist (session (bt:with-lock-held ((server:app-session-lock *web-app*))
                         (alex:hash-table-values (server:app-sessions *web-app*))))
        (when (and (plusp (server:session-stream-count session)) (recover-console-p nil session))
          (cells:with-graph ((server:session-graph session))
            (sync-collections session)
            (let ((updates (loop for id in '("path-panel" "networks-page" "diagnostics" "clients" "channels")
                                 append (comp:patch-component (server:session-component session id)))))
              (server:push-events session
                (cons (events:make-patch-event "#heartbeat"
                        (comp:render (server:session-component session "heartbeat")))
                      updates)))))))))

(defun start-monitor ()
  (let ((app *web-app*))
    (setf *monitor-running* t
          *monitor*
          (bt:make-thread
           (lambda ()
             (loop while *monitor-running*
                   do (handler-case (refresh-console)
                        (error (e) (cloak.protocol:cloak-log "[CLoak] Monitor: ~a~%" (type-of e))))
                      (sleep 2)))
           :name (format nil "cloak-monitor-~d" (server:app-port app))))))

(defun stop-monitor ()
  (setf *monitor-running* nil)
  (when *monitor* (bt:join-thread (shiftf *monitor* nil))))
