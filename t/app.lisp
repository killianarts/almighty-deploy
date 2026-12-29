(defpackage #:almighty-deploy/t/app
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:core #:almighty-bolt/internals)
                    (#:bolt-app #:almighty-bolt/app)
                    (#:m #:almighty-bolt/machine)
                    (#:fake #:almighty-bolt/test-support/fake-context)
                    (#:scr #:almighty-bolt/test-support/screen)
                    (#:checks #:almighty-bolt/test-support/style-checks)
                    (#:s #:almighty-deploy/site)
                    (#:r #:almighty-deploy/runner)
                    (#:ui-state #:almighty-deploy/ui/state)
                    (#:ui #:almighty-deploy/ui/app)))

(in-package #:almighty-deploy/t/app)

(defun open-test-app (&key (initial-sites '()) initial-state theme)
  (let* ((kept (core:make-kept-state))
         (instance (core:with-kept-state (kept)
                     (bolt-app:make-app-instance
                      (lambda () (ui:make-app :initial-sites initial-sites
                                              :initial-state initial-state
                                              :theme theme)))))
         (screen (scr:%make-screen instance
                                   (fake:make-fake-context :width 1200f0 :height 900f0)
                                   (core:make-display-list :capacity 65536)
                                   kept)))
    (scr:draw screen)
    (values screen kept (scr:screen-session screen))))

(defun make-temp-dir (prefix)
  (let ((dir (merge-pathnames
              (format nil "~a-~d-~d/" prefix (get-universal-time) (random 1000000))
              (uiop:temporary-directory))))
    (ensure-directories-exist dir)
    dir))

(defun click-id (screen session id)
  (declare (ignore screen))
  (m:click session :id id))

(define-test add-site-preview-and-bootstrap ()
  (let ((cfg-dir (make-temp-dir "almighty-deploy-ui-cfg"))
        (proj-dir (make-temp-dir "almighty-deploy-ui-proj")))
    (unwind-protect
         (let ((s:*config-dir* cfg-dir))
           (multiple-value-bind (screen kept session) (open-test-app :initial-sites '())
             (declare (ignore kept))
             ;; Open New Site dialog from sidebar button
             (click-id screen session :new-site-btn)
             (assert-true (m:find-node session :id :new-site-dialog))
             ;; Fill required fields
             (m:set-value session "demo-site" :id :ns-id)
             (m:set-value session "Demo Site" :id :ns-name)
             (m:set-value session (namestring proj-dir) :id :ns-project-dir)
             (m:set-value session "https://github.com/example/demo.git" :id :ns-repo)
             (m:set-value session "203.0.113.55" :id :ns-host)
             (m:set-value session "demo.example.com" :id :ns-domain)
             (m:set-value session "5050" :id :ns-port)
             ;; Create (also bootstraps project files because checkbox defaults on)
             (click-id screen session :ns-create-btn)
             ;; Verify registry persistence
             (let ((sites (s:load-registry)))
               (assert-equal 1 (length sites))
               (assert-equal "demo-site" (s:site-id (first sites)))
               (assert-equal "demo.example.com" (s:site-domain (first sites)))
               (assert-equal 5050 (s:site-port (first sites))))
             ;; Verify bootstrapped project files
             (assert-true (probe-file (merge-pathnames "deploy.sexp" proj-dir)))
             (assert-true (probe-file (merge-pathnames "deploy/Caddyfile" proj-dir)))
             (assert-true (probe-file (merge-pathnames "deploy/demo-site.service" proj-dir)))
             (assert-true (probe-file (merge-pathnames "build.lisp" proj-dir)))
             ;; Generated Files tab shows rendered Caddyfile
             (let ((code-node (m:find-node session :id :files-code-view)))
               (assert-true code-node)
               (assert-true (search "demo.example.com, www.demo.example.com" (bolt:node-value code-node)))
               (assert-true (search "reverse_proxy localhost:5050" (bolt:node-value code-node))))))
      (uiop:delete-directory-tree cfg-dir :validate t :if-does-not-exist :ignore)
      (uiop:delete-directory-tree proj-dir :validate t :if-does-not-exist :ignore))))

(defun collect-paragraph-texts (scroll-node)
  (let ((texts '()))
    (bolt:walk-nodes
     (lambda (n)
       (when (and (not (eq n scroll-node))
                  (eq (bolt:node-role n) :paragraph))
         (push (or (bolt:node-name n) (bolt:node-value n) "") texts)))
     scroll-node)
    (nreverse texts)))

(defun join-texts (texts)
  (with-output-to-string (out)
    (loop :for part :in texts
          :for i :from 0
          :do (when (plusp i) (write-char #\Newline out))
              (write-string part out))))

(define-test live-streaming-logs-render-in-logs-tab ()
  (let ((cfg-dir (make-temp-dir "almighty-deploy-ui-logs")))
    (unwind-protect
         (let* ((s:*config-dir* cfg-dir)
                (site (s:make-site :id "log-demo"
                                   :name "Log Demo"
                                   :host "203.0.113.99"
                                   :domain "logs.example.com"
                                   :port 4000))
                (app-state (ui-state:make-app-state :sites (list site)))
                (job (r:run-streaming-command
                      "log-demo" :deploy "Demo stream"
                      (list "sh" "-c" "echo step-one; i=1; while [ $i -le 80 ]; do echo log-line-$i; i=$((i+1)); done; echo ERROR: sample-warning; echo done"))))
           (ui-state:select-site app-state "log-demo")
           (ui-state:add-job app-state job)
           (setf (ui-state:state-active-tab app-state) :logs)
           (multiple-value-bind (screen kept session)
               (open-test-app :initial-state app-state)
             (declare (ignore kept))
             (let ((deadline (+ (get-internal-real-time) (* 5 internal-time-units-per-second))))
               (loop :while (and (r:job-running-p job)
                                 (< (get-internal-real-time) deadline))
                     :do (scr:draw screen)
                         (sleep 0.02)))
             (when (and (r:job-thread job) (sb-thread:thread-alive-p (r:job-thread job)))
               (sb-thread:join-thread (r:job-thread job) :timeout 2))
             (scr:draw screen)
             (scr:draw screen)
             (let ((scroll-node (m:find-node session :id :log-tail-scroll)))
               (assert-true scroll-node)
               (let* ((offset (getf (bolt:node-state scroll-node) :offset))
                      (chunk-texts (collect-paragraph-texts scroll-node))
                      (text (join-texts chunk-texts)))
                 (assert-true (and (numberp offset) (plusp offset)))
                 (assert-true (search "step-one" text))
                 (assert-true (search "ERROR: sample-warning" text))
                 (assert-true (search "done" text))))))
      (uiop:delete-directory-tree cfg-dir :validate t :if-does-not-exist :ignore))))

(define-test large-log-renders-without-coordinate-overflow ()
  (let ((cfg-dir (make-temp-dir "almighty-deploy-ui-biglog")))
    (unwind-protect
         (let* ((s:*config-dir* cfg-dir)
                (site (s:make-site :id "big-log"
                                   :name "Big Log"
                                   :host "203.0.113.99"
                                   :domain "big.example.com"
                                   :port 4000))
                (logs-dir (s:site-logs-dir "big-log"))
                (log-file (merge-pathnames "20261225-000000-deploy.log" logs-dir))
                (app-state (ui-state:make-app-state :sites (list site))))
           (ensure-directories-exist logs-dir)
           (with-open-file (out log-file :direction :output :if-exists :supersede :external-format :utf-8)
             (loop :for i :from 1 :to 69999
                   :do (format out "compile line ~d: compiling /home/deploy/src/big-log/vendored/example.lisp~%" i))
             (format out "==> DEPLOY OK (biglog)~%"))
           (ui-state:select-site app-state "big-log")
           (setf (ui-state:state-saved-log-path app-state) (namestring (probe-file log-file))
                 (ui-state:state-active-tab app-state) :logs)
           (multiple-value-bind (screen kept session)
               (open-test-app :initial-state app-state)
             (declare (ignore kept))
             (scr:draw screen)
             (let ((scroll-node (m:find-node session :id :log-tail-scroll))
                   (trunc-node (m:find-node session :id :log-truncation-label)))
               (assert-true scroll-node)
               (assert-true trunc-node)
               (let* ((offset (getf (bolt:node-state scroll-node) :offset))
                      (trunc-text (or (bolt:node-name trunc-node) (bolt:node-value trunc-node) ""))
                      (chunk-texts (collect-paragraph-texts scroll-node))
                      (text (join-texts chunk-texts)))
                 (assert-true (and (numberp offset) (plusp offset)))
                 (assert-true (search "70000" trunc-text))
                 (assert-true (search "1000" trunc-text))
                 (assert-true (>= (length chunk-texts) 10))
                 (assert-true (every (lambda (chunk)
                                       (<= (length chunk) ui-state:+log-chunk-max-chars+))
                                     chunk-texts))
                 (assert-true (search "==> DEPLOY OK (biglog)" text))
                 (assert-false (search "compile line 1:" text))))))
      (uiop:delete-directory-tree cfg-dir :validate t :if-does-not-exist :ignore))))

;;; The themes the app promises to work in, as named in the theme dropdown.

(defparameter +themes+
  '((:almighty . "Almighty")
    (:almighty-dark . "Almighty Dark")
    (:almighty-lisp . "Almighty Lisp")))

(defun page-color (screen)
  "The color of the first thing SCREEN draws, which is the window's background."
  (seventh (first (scr:commands-of screen))))

(defun theme-background (name)
  (bolt:theme-color :background (bolt:find-theme name)))

(define-test almighty-themes-are-readable ()
  (loop :for (theme) :in +themes+
        :do (checks:check-theme theme :almighty)
            (bolt:with-theme (theme)
              (dolist (surface '(:panel :background))
                (let ((ground (bolt:theme-color surface)))
                  (dolist (words '(:text :dim-text))
                    (assert-true (>= (bolt:contrast-ratio (bolt:theme-color words) ground) 4.5d0)
                                 theme surface words))
                  (dolist (kind '(:ok :live :danger))
                    (let ((color (ui:status-color kind ground)))
                      (assert-true (>= (bolt:contrast-ratio color ground) 4.5d0)
                                   theme surface kind)
                      ;; A status keeps its own color rather than falling back to the text's.
                      (assert-false (eql color (bolt:theme-color :text))
                                    theme surface kind))))))))

(define-test job-row-dots-read-on-the-row-face ()
  (let ((cfg-dir (make-temp-dir "almighty-deploy-ui-dots")))
    (unwind-protect
         (let* ((s:*config-dir* cfg-dir)
                (site (s:make-site :id "dot-site" :name "Dot Site" :domain "dot.example.com"))
                (app-state (ui-state:make-app-state :sites (list site)))
                (job (r:run-streaming-command "dot-site" :deploy "Dot job"
                                              (list "sh" "-c" "exit 1"))))
           (ui-state:select-site app-state "dot-site")
           (ui-state:add-job app-state job)
           (sb-thread:join-thread (r:job-thread job) :timeout 5)
           (loop :for (theme) :in +themes+
                 :do (setf (ui-state:state-theme app-state) theme)
                     (multiple-value-bind (screen kept) (open-test-app :initial-state app-state)
                       (declare (ignore kept))
                       (let* ((dot (intern (format nil "JOB-~a-DOT" (r:job-id job)) :keyword))
                              ;; What is drawn in the dot's box, last on top: the dot itself.
                              (color (seventh (first (last (scr:commands-over screen dot)))))
                              ;; The first face drawn in the row is what the dot is seen against.
                              (row (intern (format nil "JOB-~a" (r:job-id job)) :keyword))
                              (faces (scr:of-kind core:+command-rounded-gradient+
                                                  (scr:commands-over screen row))))
                         (assert-true faces theme)
                         (loop :for face :in faces
                               :do (assert-true (>= (bolt:contrast-ratio color (seventh face)) 4.5d0)
                                                theme color (seventh face)))))))
      (uiop:delete-directory-tree cfg-dir :validate t :if-does-not-exist :ignore))))

(define-test almighty-lisp-is-the-default-and-themes-switch ()
  (let ((cfg-dir (make-temp-dir "almighty-deploy-ui-theme")))
    (unwind-protect
         (let ((s:*config-dir* cfg-dir))
           (assert-eq :almighty-lisp (bolt:theme-name (bolt:window-theme :light)))
           (assert-eq :almighty-lisp (bolt:theme-name (bolt:window-theme :dark)))
           (multiple-value-bind (screen kept session) (open-test-app :initial-sites '())
             (declare (ignore kept))
             (assert-eql (theme-background :almighty-lisp) (page-color screen))
             (loop :for (theme . label) :in +themes+
                   :do (m:set-value session label :id :theme-dropdown)
                       (scr:draw screen)
                       (assert-eql (theme-background theme) (page-color screen) theme))))
      (uiop:delete-directory-tree cfg-dir :validate t :if-does-not-exist :ignore))))

(defun assert-square-and-unblurred (screen where)
  (loop :for (kind nil nil nil nil radius) :in (scr:commands-of screen)
        :do (assert-false (= kind core:+command-shadow+) where)
            (when (or (= kind core:+command-rounded-rect+)
                      (= kind core:+command-rounded-gradient+)
                      (> kind core:+command-rounded-stroke+))
              (assert-true (zerop radius) where kind radius))))

(define-test every-view-is-square-and-unblurred ()
  (let ((cfg-dir (make-temp-dir "almighty-deploy-ui-square")))
    (unwind-protect
         (let* ((s:*config-dir* cfg-dir)
                (site (s:make-site :id "square-site"
                                   :name "Square Site"
                                   :host "203.0.113.88"
                                   :domain "square.example.com"))
                (app-state (ui-state:make-app-state :sites (list site)))
                (job (r:run-streaming-command "square-site" :deploy "Square job"
                                              (list "sh" "-c" "echo done"))))
           (ui-state:select-site app-state "square-site")
           (ui-state:add-job app-state job)
           ;; A status and a job, so that the status dots are drawn.
           (ui-state:record-status app-state "square-site" (list :active-state "active"))
           (sb-thread:join-thread (r:job-thread job) :timeout 5)
           (dolist (theme (mapcar #'car +themes+))
             (setf (ui-state:state-theme app-state) theme)
             (dolist (tab '(:overview :logs :config :files))
               (setf (ui-state:state-active-tab app-state) tab)
               (multiple-value-bind (screen kept) (open-test-app :initial-state app-state)
                 (declare (ignore kept))
                 (scr:draw screen)
                 (assert-square-and-unblurred screen (list theme tab))))))
      (uiop:delete-directory-tree cfg-dir :validate t :if-does-not-exist :ignore))))

(defun invalid-p (session id)
  (let ((node (m:find-node session :id id)))
    (assert-true node id)
    (and node (getf (bolt:node-state node) :invalid))))

(define-test rejected-fields-are-marked-invalid ()
  (let ((cfg-dir (make-temp-dir "almighty-deploy-ui-invalid")))
    (unwind-protect
         (let ((s:*config-dir* cfg-dir))
           (multiple-value-bind (screen kept session) (open-test-app :initial-sites '())
             (declare (ignore kept))
             (click-id screen session :new-site-btn)
             ;; A blank form is not marked before it is submitted.
             (assert-false (invalid-p session :ns-id))
             (assert-false (invalid-p session :ns-domain))
             (m:set-value session "bad host" :id :ns-host)
             (click-id screen session :ns-create-btn)
             (assert-true (m:find-node session :id :ns-error-text))
             (assert-true (invalid-p session :ns-id))
             (assert-true (invalid-p session :ns-host))
             (assert-true (invalid-p session :ns-domain))
             (assert-false (invalid-p session :ns-branch))
             ;; A mark goes as soon as its field is right.
             (m:set-value session "good-site" :id :ns-id)
             (assert-false (invalid-p session :ns-id))
             (m:set-value session "203.0.113.9" :id :ns-host)
             (m:set-value session "good.example.com" :id :ns-domain)
             (click-id screen session :ns-create-btn)
             (assert-equal 1 (length (s:load-registry)))
             ;; An ID that is taken is marked too.
             (click-id screen session :new-site-btn)
             (m:set-value session "good-site" :id :ns-id)
             (m:set-value session "other.example.com" :id :ns-domain)
             (click-id screen session :ns-create-btn)
             (assert-true (invalid-p session :ns-id))
             (click-id screen session :ns-cancel-btn)
             ;; The configuration tab marks what saving rejected.
             (m:set-value session "Configuration" :id :detail-tabs)
             (m:set-value session "bad domain" :id :cfg-domain)
             (click-id screen session :config-save-btn)
             (assert-true (invalid-p session :cfg-domain))
             (assert-false (invalid-p session :cfg-host))))
      (uiop:delete-directory-tree cfg-dir :validate t :if-does-not-exist :ignore))))

(define-test config-validation-and-scrollbar-drag ()
  (let ((cfg-dir (make-temp-dir "almighty-deploy-ui-cfgdrag")))
    (unwind-protect
         (let* ((s:*config-dir* cfg-dir)
                (site (s:make-site :id "drag-site"
                                   :name "Drag Site"
                                   :repo "https://github.com/example/drag.git"
                                   :host "203.0.113.77"
                                   :domain "drag.example.com"
                                   :port 4000))
                (logs-dir (s:site-logs-dir "drag-site"))
                (log-file (merge-pathnames "20261228-000000-deploy.log" logs-dir))
                (app-state (ui-state:make-app-state :sites (list site))))
           (ensure-directories-exist logs-dir)
           (with-open-file (out log-file :direction :output :if-exists :supersede :external-format :utf-8)
             (loop :for i :from 1 :to 400
                   :do (format out "step ~d: building drag-site module~%" i))
             (format out "==> DEPLOY OK (drag-site)~%"))
           (ui-state:select-site app-state "drag-site")
           (setf (ui-state:state-active-tab app-state) :config)
           (multiple-value-bind (screen kept session)
               (open-test-app :initial-state app-state)
             (declare (ignore kept))
             ;; Invalid port marks field invalid and saving surfaces error
             (m:set-value session "99999" :id :cfg-port)
             (let ((port-node (m:find-node session :id :cfg-port)))
               (assert-true port-node)
               (assert-true (getf (bolt:node-state port-node) :invalid)))
             (click-id screen session :config-save-btn)
             (assert-true (m:find-node session :id :config-error-text))
             ;; Valid port clears invalid state and saves cleanly
             (m:set-value session "5055" :id :cfg-port)
             (let ((port-node (m:find-node session :id :cfg-port)))
               (assert-false (getf (bolt:node-state port-node) :invalid)))
             (click-id screen session :config-save-btn)
             (assert-false (scr:node-of screen :config-error-text))
             (assert-equal 5055 (s:site-port (first (s:load-registry))))
             ;; Switch to logs and drag the scrollbar thumb up from the bottom
             (setf (ui-state:state-saved-log-path app-state) (namestring (probe-file log-file))
                   (ui-state:state-active-tab app-state) :logs)
             (scr:draw screen)
             (scr:draw screen)
             (let ((initial-offset (scr:offset-of screen :log-tail-scroll)))
               (assert-true (and (numberp initial-offset) (plusp initial-offset)))
               (destructuring-bind (x y w h) (scr:box-of screen :log-tail-scroll)
                 (declare (ignore y))
                 (let ((end-y (scr:drag-in screen :log-tail-scroll (- (+ x w) 4) (- h 14) 14)))
                   (scr:pointer screen :up (- (+ x w) 4) end-y :button 0)))
               (let ((after-offset (scr:offset-of screen :log-tail-scroll)))
                 (assert-true (< after-offset (* 0.5d0 initial-offset)) initial-offset after-offset)))))
      (uiop:delete-directory-tree cfg-dir :validate t :if-does-not-exist :ignore))))
