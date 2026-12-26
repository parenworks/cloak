(require :asdf)
(let ((root (truename (or (uiop:getenv "FLUXION_ROOT") "../../Fluxion/"))))
  (push root asdf:*central-registry*)
  (assert (equal root (truename (asdf:system-source-directory "fluxion")))))
(dolist (name '("fluxion/hunchentoot" "fluxion/client"))
  (if (find-package :quicklisp)
      (uiop:symbol-call :quicklisp :quickload name :silent t)
      (asdf:load-system name)))

(defpackage #:bouncer.site (:use #:cl #:fluxion))
(in-package #:bouncer.site)

;; A closed script, not an IRC client. Only this session's position changes.
(defparameter *lines*
  '(("mira" "Can you see the northern lights yet?")
    ("sol" "Just above the ridge. Give it a minute.")
    ("mira" "There! A thin green arc over the lake.")
    ("sol" "The whole sky is moving now.")
    ("mira" "I'm setting up the camera.")
    ("sol" "Try a two second exposure.")))

(defcomponent relay
  :id "relay"
  :slots ((step :cell t :initform 0 :accessor phase-index))
  :render
  (let* ((n (phase-index self))
         (away (plusp n))
         (queued (abs n)))
    (spinneret:with-html-string
      (:div :id "relay" :class (if away "away" "online")
        (:div :class "bar"
          (:strong "#aurora")
          (:span :class "indicator" "IRC connected"))
        (:div :class "window"
          (:div :class "log"
            (loop for (nick text) in *lines* for i from 0
                  while (< i (if away 2 (+ 2 queued))) do
                    (when (= i 2) (:div :class "marker" "Playback starts here"))
                    (:div :class "message"
                      (:time (format nil "23:~2,'0d" (+ 12 i)))
                      (:b nick) (:span text)))
            (when away
              (:div :class "marker" "Client offline. CLoak is still listening.")))
          (:div :class "controls"
            (:div :class "label" (if away "Client offline" "Client online"))
            (:output :aria-live "polite"
              (format nil "~d ~a" queued (if away "buffered" "replayed")))
            (:button :class "primary" :type "button" :data-disable-during-request t
              :data-on-click (cond (away "/action/relay/attach")
                                   ((zerop n) "/action/relay/detach")
                                   (t "/action/relay/reset"))
              (cond (away "Reconnect") ((zerop n) "Disconnect client") (t "Try again")))
            (when (and away (< n 4))
              (:button :class "more" :type "button" :data-disable-during-request t
                       :data-on-click "/action/relay/receive" "Queue another message"))))))))

(defaction relay :detach (self)
  (with-transaction (when (zerop (phase-index self)) (setf (phase-index self) 1))) nil)
(defaction relay :receive (self)
  (with-transaction (when (< 0 (phase-index self) 4) (incf (phase-index self)))) nil)
(defaction relay :attach (self)
  (with-transaction (when (plusp (phase-index self)) (setf (phase-index self) (- (phase-index self))))) nil)
(defaction relay :reset (self)
  (with-transaction (setf (phase-index self) 0)) nil)

(defparameter *template* (uiop:read-file-string "index.html"))
(defparameter *split* (or (search "<demo/>" *template*) (error "Missing demo")))
(defparameter *runtime* (fluxion.client:client-js-string))

(defun home (app session env)
  (declare (ignore app env))
  (list 200 '(:content-type "text/html; charset=utf-8" :cache-control "no-store")
        (list (render-page
               :title "CLoak | A persistent IRC bouncer in Common Lisp"
               :csrf-token (session-csrf-token session)
               :script-path "/fluxion.js"
               :head-html "<link rel='icon' href='/mark.svg'><link rel='stylesheet' href='/site.css'>
<meta name='description' content='Keep your IRC nick and channels online. Reconnect from any client and catch up with per-device playback.'>
<meta property='og:title' content='CLoak | Stay connected. Even when you&#39;re not.'>
<meta property='og:image' content='https://bouncer.paren.works/social.png'>"
               :body-html (concatenate 'string (subseq *template* 0 *split*)
                                       (render (session-component session "relay"))
                                       (subseq *template* (+ *split* 7)))))))

(defparameter *assets*
  '(("/site.css" "text/css" "site.css")
    ("/signal.svg" "image/svg+xml" "signal.svg")
    ("/mark.svg" "image/svg+xml" "../brand/mark.svg")
    ("/cloak.svg" "image/svg+xml" "../brand/cloak-dark.svg")
    ("/social.png" "image/png" "../brand/social.png")
    ("/dashboard.png" "image/png" "../images/dashboard.png")
    ("/manrope.woff2" "font/woff2" "../web/static/manrope-normal.woff2")
    ("/plex.woff2" "font/woff2" "../web/static/ibm-plex-mono.woff2")))

(defun routes (handler)
  (lambda (env)
    (let* ((path (getf env :path-info)) (method (getf env :request-method))
           (get-p (member method '(:get :head)))
           (asset (assoc path *assets* :test #'equal)))
      (cond
        ((and get-p asset)
         (list 200 (list :content-type (second asset)) (truename (third asset))))
        ((and get-p (equal path "/fluxion.js"))
         (list 200 '(:content-type "application/javascript") (list *runtime*)))
        ((and (eq method :head) (equal path "/"))
         '(200 (:content-type "text/html; charset=utf-8") nil))
        ((or (and (eq method :get) (member path '("/" "/sse") :test #'equal))
             (and (eq method :post)
                  (member path '("/action/relay/detach" "/action/relay/attach"
                                 "/action/relay/receive" "/action/relay/reset") :test #'equal)))
         (funcall handler env))
        (t '(404 (:content-type "text/plain") ("Not found")))))))

(defvar *stopping* nil)
(defun main ()
  (let* ((*default-pathname-defaults* (uiop:getcwd))
         (app (make-fluxion-app :server :hunchentoot
                                :port (parse-integer (or (uiop:getenv "PORT") "5313"))
                                :session-cookie-name "bouncer-site-sid" :session-ttl 1200
                                :parameter-keys :string :listen-backlog 128
                                :max-thread-count 128 :max-accept-count 160
                                :max-streams 64 :request-log nil :reactive-scope :session)))
    (add-middleware app #'routes)
    (register-component-factory app "relay" (lambda () (make-instance 'relay)) :recover t)
    (dolist (signal (list sb-unix:sigint sb-unix:sigterm))
      (sb-sys:enable-interrupt signal
        (lambda (&rest args) (declare (ignore args)) (setf *stopping* t))))
    (unwind-protect
         (progn (start app #'home :address "127.0.0.1" :debug nil)
                (loop until *stopping* do (sleep .2)))
      (stop app))))

(let ((output (uiop:getenv "BOUNCER_SITE_BUILD")))
  (if output
      (sb-ext:save-lisp-and-die output :executable t :save-runtime-options t
        :toplevel (lambda () (sb-ext:disable-debugger) (main) (sb-ext:exit)))
      (main)))
