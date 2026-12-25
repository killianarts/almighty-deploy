(defpackage #:almighty-deploy/t/core
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:u #:almighty-deploy/util)
                    (#:s #:almighty-deploy/site)
                    (#:tpl #:almighty-deploy/templates)
                    (#:boot #:almighty-deploy/bootstrap)
                    (#:r #:almighty-deploy/runner)))

(in-package #:almighty-deploy/t/core)

(defun make-temp-dir (prefix)
  (let* ((base (merge-pathnames
                (format nil "~a-~d-~d/" prefix (get-universal-time) (random 1000000))
                (uiop:temporary-directory))))
    (ensure-directories-exist base)
    base))

(defun sample-site (&key (project-dir "") (tls-mode :letsencrypt) (build-system :sbcl))
  (s:make-site
   :id "my-app"
   :name "My App"
   :project-dir project-dir
   :repo "https://github.com/example/my-app.git"
   :branch "main"
   :host "203.0.113.10"
   :provision-user "root"
   :app-user "deploy"
   :ssh-port 22
   :domain "example.com"
   :port 5000
   :tls-mode tls-mode
   :origin-cert-path "/local/origin-cert.pem"
   :origin-key-path "/local/origin-key.pem"
   :build-system build-system
   :env-files (list (list :local "/local/app.env"
                          :remote "/etc/systemd/system/my-app.env"
                          :mode "600"
                          :optional nil))
   :post-deploy "/home/deploy/.local/bin/my-app purge-cache --everything"
   :timers (list (list :name "clearsessions"
                       :command "/home/deploy/.local/bin/my-app clearsessions"
                       :on-calendar "daily"))))

(defun wait-for-job (job &key (timeout-seconds 10))
  (let ((deadline (+ (get-internal-real-time)
                     (* timeout-seconds internal-time-units-per-second))))
    (loop :while (and (r:job-running-p job)
                      (< (get-internal-real-time) deadline))
          :do (sleep 0.02))
    (when (and (r:job-thread job) (sb-thread:thread-alive-p (r:job-thread job)))
      (sb-thread:join-thread (r:job-thread job) :timeout 2))
    (r:job-status job)))

(define-test shell-quote-and-validators ()
  (assert-equal "'hello'" (u:shell-quote "hello"))
  (assert-equal "'it'\\''s'" (u:shell-quote "it's"))
  (assert-true (u:validate-identifier "almightylisp"))
  (assert-true (u:validate-identifier "my-app-2"))
  (assert-false (u:validate-identifier ""))
  (assert-false (u:validate-identifier "MyApp"))
  (assert-false (u:validate-identifier "app;rm -rf /"))
  (assert-true (u:validate-unix-user "deploy"))
  (assert-true (u:validate-unix-user "app_user-1"))
  (assert-false (u:validate-unix-user "1bad"))
  (assert-false (u:validate-unix-user "bad user"))
  (assert-true (u:validate-domain "almightylisp.com"))
  (assert-true (u:validate-domain "203.0.113.10"))
  (assert-false (u:validate-domain "bad domain.com"))
  (assert-false (u:validate-domain "evil.com;id"))
  (assert-true (u:validate-port 80))
  (assert-true (u:validate-port 65535))
  (assert-false (u:validate-port 0))
  (assert-false (u:validate-port 70000)))

(define-test site-validation-rejects-unsafe-fields ()
  (let ((bad (s:make-site :id "bad id!" :app-user "root;id" :port 0 :domain "x y")))
    (multiple-value-bind (ok errors) (s:validate-site bad)
      (assert-false ok)
      (assert-true (>= (length errors) 4))))
  (let ((ok-site (sample-site)))
    (multiple-value-bind (ok errors) (s:validate-site ok-site)
      (assert-true ok)
      (assert-equal '() errors))))

(define-test registry-round-trip ()
  (let ((tmp (make-temp-dir "almighty-deploy-reg")))
    (unwind-protect
         (let ((s:*config-dir* tmp))
           (assert-equal '() (s:load-registry))
           (let ((site (sample-site :project-dir (namestring tmp))))
             (s:save-registry (list site))
             (let* ((loaded (s:load-registry))
                    (got (first loaded)))
               (assert-equal 1 (length loaded))
               (assert-equal "my-app" (s:site-id got))
               (assert-equal "example.com" (s:site-domain got))
               (assert-equal 5000 (s:site-port got))
               (assert-equal "clearsessions" (getf (first (s:site-timers got)) :name)))))
      (uiop:delete-directory-tree tmp :validate t :if-does-not-exist :ignore))))

(defun read-all-lisp-forms (source)
  "Read every form from SOURCE (skipping any leading #! shebang line).
Signals a reader error if SOURCE is malformed."
  (let* ((trimmed (if (uiop:string-prefix-p "#!" source)
                      (let ((nl (position #\Newline source)))
                        (if nl (subseq source (1+ nl)) ""))
                      source))
         (eof '#:eof))
    (with-input-from-string (in trimmed)
      (with-standard-io-syntax
        (let ((*read-eval* nil))
          (loop :for form = (read in nil eof)
                :until (eq form eof)
                :collect form))))))

(define-test templates-render-expected-content ()
  (let* ((le-site (sample-site :tls-mode :letsencrypt))
         (cf-site (sample-site :tls-mode :cloudflare-origin :build-system :roswell))
         (le-caddy (tpl:render-caddyfile le-site))
         (cf-caddy (tpl:render-caddyfile cf-site))
         (unit (tpl:render-service-unit le-site))
         (timers (tpl:render-timer-units le-site))
         (build (tpl:render-build-lisp le-site))
         (apply-helper (tpl:render-apply-helper le-site))
         (prov (tpl:render-provision-script cf-site))
         (clone (tpl:render-clone-script le-site))
         (deploy (tpl:render-deploy-script le-site))
         (rollback (tpl:render-rollback-script le-site))
         (status (tpl:render-status-script le-site))
         (writer (tpl:render-write-file-script "/tmp/x.env" "FOO=bar" "600")))
    ;; Caddyfile TLS mode differences
    (assert-true (search "example.com, www.example.com" le-caddy))
    (assert-false (search "*.example.com" le-caddy))
    (assert-true (search "reverse_proxy localhost:5000" le-caddy))
    (assert-false (search "origin-cert.pem" le-caddy))
    (assert-false (search "CF-Connecting-IP" le-caddy))
    (assert-true (search "example.com, *.example.com" cf-caddy))
    (assert-true (search "tls /etc/caddy/my-app/origin-cert.pem /etc/caddy/my-app/origin-key.pem" cf-caddy))
    (assert-true (search "CF-Connecting-IP" cf-caddy))
    ;; Units and build.lisp
    (assert-true (search "EnvironmentFile=/etc/systemd/system/my-app.env" unit))
    (assert-true (search "ExecStart=/home/deploy/.local/bin/my-app" unit))
    (assert-equal 2 (length timers))
    (assert-true (search "OnCalendar=daily" (cdr (second timers))))
    (assert-true (search "(asdf:make \"my-app\")" build))
    ;; Remote Lisp scripts are valid readable Common Lisp
    (assert-true (uiop:string-prefix-p "#!/usr/bin/sbcl --script" apply-helper))
    (assert-true (plusp (length (read-all-lisp-forms apply-helper))))
    (assert-true (plusp (length (read-all-lisp-forms prov))))
    (assert-true (plusp (length (read-all-lisp-forms clone))))
    (assert-true (plusp (length (read-all-lisp-forms deploy))))
    (assert-true (plusp (length (read-all-lisp-forms rollback))))
    (assert-true (plusp (length (read-all-lisp-forms status))))
    (assert-true (plusp (length (read-all-lisp-forms writer))))
    ;; Expected operations inside generated Lisp scripts
    (assert-true (search "Installing Roswell" prov))
    (assert-true (search "visudo" prov))
    (assert-true (search "StrictHostKeyChecking=accept-new" clone))
    (assert-true (search "clone" clone))
    (assert-true (search "with-deploy-lock" deploy))
    (assert-true (search "StrictHostKeyChecking=accept-new" deploy))
    (assert-true (search "copy-file-atomic" deploy))
    (assert-true (search "ROLLBACK: Restoring previous binary" deploy))
    (assert-true (search "purge-cache --everything" deploy))
    (assert-true (search "ROLLBACK OK" rollback))
    (assert-true (search "STATUS-SEXP:" status))))

(define-test remote-lisp-scripts-execute-on-sbcl ()
  (let ((tmp (make-temp-dir "almighty-deploy-sbcl-exec")))
    (unwind-protect
         (let* ((s:*config-dir* tmp)
                (site (sample-site :project-dir (namestring tmp)))
                (sbcl-argv (list "sbcl" "--noinform" "--non-interactive"
                                 "--no-sysinit" "--no-userinit"
                                 "--eval" "(load *standard-input*)")))
           ;; Live execution of status script on local SBCL
           (let ((job (r:run-streaming-command "my-app" :status "Status exec" sbcl-argv
                                               :input-string (tpl:render-status-script site))))
             (assert-equal :succeeded (wait-for-job job))
             (let ((parsed (r:parse-status-output (r:job-lines-snapshot job))))
               (assert-true (stringp (getf parsed :active-state)))
               (assert-true (stringp (getf parsed :health-code)))
               (assert-true (stringp (getf parsed :disk-free)))
               (assert-true (stringp (getf parsed :checked-at)))))
           ;; Live execution of write-file script on local SBCL (special chars, mode 600, no leak)
           (let* ((target (namestring (merge-pathnames "secret.env" tmp)))
                  (secret (format nil "TOKEN=super-secret-value~%QUOTED='single'~%DOUBLE=\"yes\"~%"))
                  (job (r:run-streaming-command
                        "my-app" :sync-env "Write secret exec" sbcl-argv
                        :input-string (tpl:render-write-file-script target secret "600"))))
             (assert-equal :succeeded (wait-for-job job))
             (assert-equal secret (u:read-text-file target))
             (assert-equal #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat target))))
             (let ((log-text (r:job-text-snapshot job)))
               (assert-true (search "Synced" log-text))
               (assert-false (search "super-secret-value" log-text))))
           ;; Extensionless target path (regression test: CL rename-file merges .tmp type!)
           (let* ((target (namestring (merge-pathnames "sudoers-no-ext" tmp)))
                  (tmp-file (concatenate 'string target ".tmp"))
                  (body (format nil "deploy ALL=(root) NOPASSWD: /usr/local/sbin/almighty-apply-my-app~%"))
                  (job (r:run-streaming-command
                        "my-app" :sync-env "Write extensionless exec" sbcl-argv
                        :input-string (tpl:render-write-file-script target body "440"))))
             (assert-equal :succeeded (wait-for-job job))
             (assert-true (probe-file target))
             (assert-false (probe-file tmp-file))
             (assert-equal body (u:read-text-file target))
             (assert-equal #o440 (logand #o777 (sb-posix:stat-mode (sb-posix:stat target))))))
      (uiop:delete-directory-tree tmp :validate t :if-does-not-exist :ignore))))

(define-test bootstrap-creates-and-skips-files ()
  (let ((tmp (make-temp-dir "almighty-deploy-boot")))
    (unwind-protect
         (let ((site (sample-site :project-dir (namestring tmp))))
           (multiple-value-bind (written skipped) (boot:bootstrap-project site :overwrite nil)
             (assert-equal '() skipped)
             (assert-true (>= (length written) 6))
             (assert-true (probe-file (merge-pathnames "deploy.sexp" tmp)))
             (assert-true (probe-file (merge-pathnames "deploy/Caddyfile" tmp)))
             (assert-true (probe-file (merge-pathnames "deploy/my-app.service" tmp)))
             (assert-true (probe-file (merge-pathnames "deploy/my-app-clearsessions.timer" tmp)))
             (assert-true (probe-file (merge-pathnames "build.lisp" tmp))))
           (multiple-value-bind (written skipped) (boot:bootstrap-project site :overwrite nil)
             (assert-equal '() written)
             (assert-true (>= (length skipped) 6)))
           (multiple-value-bind (written skipped) (boot:bootstrap-project site :overwrite t)
             (assert-equal '() skipped)
             (assert-true (>= (length written) 6))))
      (uiop:delete-directory-tree tmp :validate t :if-does-not-exist :ignore))))

(define-test streaming-command-success-stdin-failure-and-cancel ()
  (let ((tmp (make-temp-dir "almighty-deploy-run")))
    (unwind-protect
         (let ((s:*config-dir* tmp))
           ;; Success + multi-line streaming + log file persistence
           (let ((job (r:run-streaming-command
                       "test-site" :deploy "Multi-line test"
                       (list "sh" "-c" "echo line-1; echo line-2 >&2; echo line-3"))))
             (assert-equal :succeeded (wait-for-job job))
             (assert-equal 0 (r:job-exit-code job))
             (let ((lines (r:job-lines-snapshot job)))
               (assert-true (member "line-1" lines :test #'string=))
               (assert-true (member "line-2" lines :test #'string=))
               (assert-true (member "line-3" lines :test #'string=)))
             (assert-true (probe-file (r:job-log-path job))))
           ;; Stdin piping
           (let ((job (r:run-streaming-command
                       "test-site" :stdin "Stdin test"
                       (list "sh" "-c" "cat")
                       :input-string (format nil "hello-stdin~%second-line~%"))))
             (assert-equal :succeeded (wait-for-job job))
             (assert-equal '("hello-stdin" "second-line") (r:job-lines-snapshot job)))
           ;; Failure exit code
           (let ((job (r:run-streaming-command
                       "test-site" :fail "Fail test"
                       (list "sh" "-c" "echo boom; exit 7"))))
             (assert-equal :failed (wait-for-job job))
             (assert-equal 7 (r:job-exit-code job))
             (assert-equal '("boom") (r:job-lines-snapshot job)))
           ;; Cancel running command
           (let ((job (r:run-streaming-command
                       "test-site" :cancel "Cancel test"
                       (list "sh" "-c" "echo starting; sleep 30"))))
             (sleep 0.1)
             (r:cancel-job job)
             (assert-equal :cancelled (wait-for-job job :timeout-seconds 5))))
      (uiop:delete-directory-tree tmp :validate t :if-does-not-exist :ignore))))

(define-test origin-cert-remote-path-override-and-validation ()
  (let* ((site (sample-site :tls-mode :cloudflare-origin))
         (custom (s:copy-site site)))
    (setf (s:site-origin-cert-remote-path custom) "/etc/caddy/cloudflare/cloudflare-origin-cert.pem"
          (s:site-origin-key-remote-path custom) "/etc/caddy/cloudflare/cloudflare-origin-key.pem")
    ;; Valid round-trip
    (multiple-value-bind (ok errors) (s:validate-site custom)
      (assert-true ok)
      (assert-equal '() errors))
    (let ((restored (s:plist->site (s:site->plist custom))))
      (assert-equal "/etc/caddy/cloudflare/cloudflare-origin-cert.pem"
                    (s:effective-origin-cert-remote restored))
      (assert-equal "/etc/caddy/cloudflare/cloudflare-origin-key.pem"
                    (s:effective-origin-key-remote restored)))
    ;; Caddyfile and provision script honor the custom paths
    (assert-true (search "tls /etc/caddy/cloudflare/cloudflare-origin-cert.pem /etc/caddy/cloudflare/cloudflare-origin-key.pem"
                         (tpl:render-caddyfile custom)))
    (assert-true (search "\"/etc/caddy/cloudflare\""
                         (tpl:render-provision-script custom)))
    ;; Reject relative or traversal paths
    (let ((rel (s:copy-site site))
          (trav (s:copy-site site)))
      (setf (s:site-origin-cert-remote-path rel) "etc/caddy/cert.pem"
            (s:site-origin-key-remote-path trav) "/etc/caddy/../secret.pem")
      (assert-false (s:validate-site rel))
      (assert-false (s:validate-site trav)))))

(define-test build-ssh-argv-agent-forwarding ()
  (let* ((site (sample-site))
         (default-argv (r:build-ssh-argv site "echo ok"))
         (forwarded-argv (r:build-ssh-argv site "echo ok" :forward-agent t)))
    (assert-false (member "-A" default-argv :test #'string=))
    (assert-true (member "-A" forwarded-argv :test #'string=))))

(define-test parse-status-output-parses-sexp-and-kv-lines ()
  (let ((parsed-sexp (r:parse-status-output
                      '("STATUS-SEXP: (:active-state \"active\" :sub-state \"running\" :main-pid \"42\" :git-sha \"abc1234\" :git-subject \"Ship it\" :health-code \"200\" :disk-free \"12G\")"))))
    (assert-equal "active" (getf parsed-sexp :active-state))
    (assert-equal "running" (getf parsed-sexp :sub-state))
    (assert-equal "42" (getf parsed-sexp :main-pid))
    (assert-equal "abc1234" (getf parsed-sexp :git-sha))
    (assert-equal "Ship it" (getf parsed-sexp :git-subject))
    (assert-equal "200" (getf parsed-sexp :health-code))
    (assert-equal "12G" (getf parsed-sexp :disk-free)))
  (let ((parsed (r:parse-status-output
                 '("ACTIVE_STATE=active"
                   "SUB_STATE=running"
                   "MAIN_PID=1234"
                   "GIT_SHA=f0e5256"
                   "GIT_SUBJECT=Deploy tool"
                   "HEALTH_CODE=200"
                   "DISK_FREE=18G"))))
    (assert-equal "active" (getf parsed :active-state))
    (assert-equal "running" (getf parsed :sub-state))
    (assert-equal "1234" (getf parsed :main-pid))
    (assert-equal "f0e5256" (getf parsed :git-sha))
    (assert-equal "200" (getf parsed :health-code))
    (assert-equal "18G" (getf parsed :disk-free))))
