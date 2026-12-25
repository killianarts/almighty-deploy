(defpackage #:almighty-deploy/t/app
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:core #:almighty-bolt/internals)
                    (#:bolt-app #:almighty-bolt/app)
                    (#:m #:almighty-bolt/machine)
                    (#:fake #:almighty-bolt/test-support/fake-context)
                    (#:s #:almighty-deploy/site)
                    (#:r #:almighty-deploy/runner)
                    (#:ui-state #:almighty-deploy/ui/state)
                    (#:ui #:almighty-deploy/ui/app)))

(in-package #:almighty-deploy/t/app)

(defstruct (screen (:constructor %make-screen (app context list)))
  app context list)

(defun draw (screen)
  (core:settle-frame (screen-app screen) (screen-context screen) (screen-list screen)))

(defun open-test-app (&key (initial-sites '()) initial-state)
  (let* ((kept (core:make-kept-state))
         (instance (core:with-kept-state (kept)
                     (bolt-app:make-app-instance
                      (lambda () (ui:make-app :initial-sites initial-sites
                                              :initial-state initial-state)))))
         (screen (%make-screen instance
                               (fake:make-fake-context :width 1200f0 :height 900f0)
                               (core:make-display-list :capacity 65536))))
    (draw screen)
    (values screen
            kept
            (m:make-session :app (lambda () (screen-app screen))
                            :deliver (lambda (event)
                                       (core:handle-event (screen-app screen) event)
                                       (draw screen))
                            :settle (lambda () (dotimes (i 4) (draw screen)))
                            :on-main #'funcall))))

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
                     :do (draw screen)
                         (sleep 0.02)))
             (when (and (r:job-thread job) (sb-thread:thread-alive-p (r:job-thread job)))
               (sb-thread:join-thread (r:job-thread job) :timeout 2))
             (draw screen)
             (draw screen)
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
             (draw screen)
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
