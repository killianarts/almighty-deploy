(defpackage #:almighty-deploy/runner
  (:use #:cl)
  (:local-nicknames (#:u #:almighty-deploy/util)
                    (#:s #:almighty-deploy/site)
                    (#:tpl #:almighty-deploy/templates))
  (:export #:job
           #:job-id
           #:job-site-id
           #:job-kind
           #:job-title
           #:job-started-at
           #:job-finished-at
           #:job-log-path
           #:job-thread
           #:job-status
           #:job-exit-code
           #:job-running-p
           #:job-lines-snapshot
           #:job-line-count
           #:job-lines-vector-snapshot
           #:job-tail-lines-snapshot
           #:job-text-snapshot
           #:saved-log
           #:saved-log-path
           #:saved-log-name
           #:load-saved-logs
           #:build-ssh-argv
           #:run-streaming-command
           #:cancel-job
           #:parse-status-output
           #:+remote-sbcl-command+
           #:+sbcl-bootstrap-command+
           #:start-provision
           #:start-deploy
           #:start-rollback
           #:start-sync-env
           #:start-status-check
           #:start-live-logs))

(in-package #:almighty-deploy/runner)

(defvar *next-job-number* 0)
(defvar *job-counter-lock* (sb-thread:make-mutex :name "almighty-deploy-job-counter"))

(defun next-job-id ()
  (sb-thread:with-mutex (*job-counter-lock*)
    (format nil "job-~d-~d" (get-universal-time) (incf *next-job-number*))))

(defstruct (job (:constructor %make-job))
  (id "" :type string)
  (site-id "" :type string)
  (kind :other :type keyword)
  (title "" :type string)
  (status-slot :running :type keyword)
  (started-at 0 :type integer)
  (finished-at nil)
  (exit-code-slot nil)
  (lines (make-array 0 :adjustable t :fill-pointer 0))
  (mutex (sb-thread:make-mutex :name "almighty-deploy-job"))
  (process nil)
  (thread nil)
  (cancelled-p nil)
  (log-path nil))

(defun job-status (job)
  (sb-thread:with-mutex ((job-mutex job))
    (job-status-slot job)))

(defun job-exit-code (job)
  (sb-thread:with-mutex ((job-mutex job))
    (job-exit-code-slot job)))

(defun job-running-p (job)
  (eq (job-status job) :running))

(defun job-lines-snapshot (job)
  "Return a fresh list copy of all output lines recorded so far."
  (sb-thread:with-mutex ((job-mutex job))
    (loop :for i :below (length (job-lines job))
          :collect (aref (job-lines job) i))))

(defun job-line-count (job)
  "Return the number of output lines recorded so far."
  (sb-thread:with-mutex ((job-mutex job))
    (length (job-lines job))))

(defun job-lines-vector-snapshot (job)
  "Return a fresh simple vector copy of all output lines recorded so far."
  (sb-thread:with-mutex ((job-mutex job))
    (subseq (job-lines job) 0)))

(defun job-tail-lines-snapshot (job max-lines)
  "Return (VALUES TAIL-VECTOR TOTAL-LINES) with at most the last MAX-LINES lines."
  (sb-thread:with-mutex ((job-mutex job))
    (let* ((lines (job-lines job))
           (total (length lines))
           (start (max 0 (- total (max 1 max-lines)))))
      (values (subseq lines start total) total))))

(defun job-text-snapshot (job)
  (u:join-lines (job-lines-snapshot job)))

(defun append-job-line (job line &optional log-stream)
  (sb-thread:with-mutex ((job-mutex job))
    (vector-push-extend line (job-lines job)))
  (when log-stream
    (ignore-errors
      (write-line line log-stream)
      (force-output log-stream))))

(defun finish-job (job status exit-code on-complete)
  (sb-thread:with-mutex ((job-mutex job))
    (setf (job-status-slot job) (if (job-cancelled-p job) :cancelled status)
          (job-exit-code-slot job) exit-code
          (job-finished-at job) (get-universal-time)
          (job-process job) nil))
  (when on-complete
    (ignore-errors (funcall on-complete job))))

(defstruct saved-log
  (name "" :type string)
  (path "" :type string))

(defun load-saved-logs (site-id)
  "List saved .log files for SITE-ID newest first."
  (let* ((dir (s:site-logs-dir site-id))
         (pattern (merge-pathnames "*.log" dir)))
    (if (probe-file dir)
        (let ((files (directory pattern)))
          (mapcar (lambda (path)
                    (make-saved-log :name (file-namestring path)
                                    :path (namestring path)))
                  (sort files #'string> :key #'file-namestring)))
        '())))

(defun make-log-path (site-id kind)
  (let* ((dir (s:site-logs-dir site-id))
         (stamp (u:format-file-timestamp))
         (name (format nil "~a-~a.log" stamp (string-downcase (symbol-name kind)))))
    (ensure-directories-exist dir)
    (merge-pathnames name dir)))

(defun build-ssh-argv (site remote-command &key user forward-agent)
  "Build an argv list invoking OpenSSH without a local shell."
  (let ((login-user (or user (s:site-app-user site)))
        (host (u:trim (s:site-host site)))
        (ssh-port (s:site-ssh-port site))
        (ssh-key (u:trim (s:site-ssh-key site))))
    (unless (u:non-empty-string-p host)
      (error "Site ~s has no host configured." (s:site-id site)))
    (append (list "ssh"
                  "-o" "BatchMode=yes"
                  "-o" "ConnectTimeout=15"
                  "-o" "ServerAliveInterval=15"
                  "-p" (princ-to-string ssh-port))
            (when forward-agent
              (list "-A"))
            (when (plusp (length ssh-key))
              (list "-i" ssh-key))
            (list (format nil "~a@~a" login-user host)
                  remote-command))))

(defun run-steps-in-job (job steps on-complete)
  "Execute STEPS sequentially in a background thread.
Each step is a plist (:argv LIST :input-string STR :directory PATH :label STR).
Stops at the first non-zero exit code or cancellation."
  (let ((log-path (job-log-path job)))
    (setf (job-thread job)
          (sb-thread:make-thread
           (lambda ()
             (let ((final-status :succeeded)
                   (final-code 0))
               (with-open-file (log-stream log-path
                                           :direction :output
                                           :if-exists :supersede
                                           :if-does-not-exist :create
                                           :external-format :utf-8)
                 (handler-case
                     (dolist (step steps)
                       (when (sb-thread:with-mutex ((job-mutex job))
                               (job-cancelled-p job))
                         (setf final-status :cancelled)
                         (return))
                       (let* ((argv (getf step :argv))
                              (input-string (getf step :input-string))
                              (dir (getf step :directory))
                              (label (getf step :label)))
                         (when (u:non-empty-string-p label)
                           (append-job-line job (format nil "==> ~a" label) log-stream))
                         (let* ((proc (uiop:launch-program
                                       argv
                                       :input (when input-string :stream)
                                       :output :stream
                                       :error-output :output
                                       :directory dir))
                                (in-stream (when input-string (uiop:process-info-input proc)))
                                (out-stream (uiop:process-info-output proc)))
                           (sb-thread:with-mutex ((job-mutex job))
                             (setf (job-process job) proc))
                           (unwind-protect
                                (progn
                                  (when in-stream
                                    (unwind-protect
                                         (progn
                                           (write-string input-string in-stream)
                                           (finish-output in-stream))
                                      (ignore-errors (close in-stream))))
                                  (loop :for line = (read-line out-stream nil nil)
                                        :while line
                                        :do (append-job-line job
                                                             (string-right-trim '(#\Return) line)
                                                             log-stream))
                                  (let ((code (uiop:wait-process proc)))
                                    (setf final-code code)
                                    (unless (zerop code)
                                      (setf final-status :failed)
                                      (return))))
                             (sb-thread:with-mutex ((job-mutex job))
                               (setf (job-process job) nil))
                             (when out-stream
                               (ignore-errors (close out-stream)))))))
                   (error (err)
                     (append-job-line job (format nil "ERROR: ~a" err) log-stream)
                     (setf final-status :failed
                           final-code (if (zerop final-code) 1 final-code)))))
               (finish-job job final-status final-code on-complete)))
           :name (format nil "almighty-deploy-~a" (job-id job))))))

(defun run-streaming-command (site-id kind title argv &key input-string directory on-complete)
  "Spawn ARGV asynchronously, streaming stdout/stderr into the returned JOB."
  (let* ((log-path (make-log-path site-id kind))
         (job (%make-job :id (next-job-id)
                         :site-id site-id
                         :kind kind
                         :title title
                         :started-at (get-universal-time)
                         :log-path (namestring log-path))))
    (run-steps-in-job job
                      (list (list :argv argv
                                  :input-string input-string
                                  :directory directory))
                      on-complete)
    job))

(defun cancel-job (job)
  "Mark JOB cancelled and terminate its active subprocess tree, if any."
  (let ((proc nil))
    (sb-thread:with-mutex ((job-mutex job))
      (setf (job-cancelled-p job) t
            proc (job-process job)))
    (when proc
      (let ((pid (ignore-errors (uiop:process-info-pid proc))))
        (when (integerp pid)
          (ignore-errors
            (uiop:run-program (list "pkill" "-TERM" "-P" (princ-to-string pid))
                              :ignore-error-status t)))
        (ignore-errors (uiop:terminate-process proc :urgent nil))
        (sleep 0.05)
        (when (integerp pid)
          (ignore-errors
            (uiop:run-program (list "pkill" "-KILL" "-P" (princ-to-string pid))
                              :ignore-error-status t)))
        (ignore-errors (uiop:terminate-process proc :urgent t)))))
  job)

(defparameter +remote-sbcl-command+
  "sbcl --noinform --non-interactive --no-sysinit --no-userinit --eval '(load *standard-input*)'"
  "Remote command executing a Common Lisp script piped over SSH stdin.")

(defparameter +sbcl-bootstrap-command+
  "command -v sbcl >/dev/null 2>&1 || (export DEBIAN_FRONTEND=noninteractive && apt-get update -y && apt-get install -y sbcl)"
  "Minimal one-line bootstrap ensuring SBCL exists on a fresh Ubuntu server.")

(defun parse-status-output (lines)
  "Parse STATUS-SEXP plist (or legacy KEY=VALUE lines) from render-status-script."
  (let ((result (list :checked-at (u:format-utc-timestamp)))
        (prefix "STATUS-SEXP:"))
    (dolist (line lines)
      (cond
        ((uiop:string-prefix-p prefix line)
         (let* ((payload (u:trim (subseq line (length prefix))))
                (plist (with-standard-io-syntax
                         (let ((*read-eval* nil)
                               (*package* (find-package :keyword)))
                           (ignore-errors (read-from-string payload))))))
           (when (listp plist)
             (loop :for (k v) :on plist :by #'cddr
                   :do (setf (getf result k) v)))))
        (t
         (let ((eq-pos (position #\= line)))
           (when (and eq-pos (plusp eq-pos))
             (let ((key (subseq line 0 eq-pos))
                   (val (subseq line (1+ eq-pos))))
               (cond ((string= key "ACTIVE_STATE") (setf (getf result :active-state) val))
                     ((string= key "SUB_STATE") (setf (getf result :sub-state) val))
                     ((string= key "MAIN_PID") (setf (getf result :main-pid) val))
                     ((string= key "GIT_SHA") (setf (getf result :git-sha) val))
                     ((string= key "GIT_SUBJECT") (setf (getf result :git-subject) val))
                     ((string= key "HEALTH_CODE") (setf (getf result :health-code) val))
                     ((string= key "DISK_FREE") (setf (getf result :disk-free) val)))))))))
    result))

(defun start-provision (site &key on-complete)
  (tpl:ensure-valid-site site)
  (let* ((id (s:site-id site))
         (log-path (make-log-path id :provision))
         (job (%make-job :id (next-job-id)
                         :site-id id
                         :kind :provision
                         :title (format nil "Provision ~a" (s:site-host site))
                         :started-at (get-universal-time)
                         :log-path (namestring log-path)))
         (steps (append
                 (list (list :label "Ensuring SBCL is installed on server"
                             :argv (build-ssh-argv site +sbcl-bootstrap-command+
                                                   :user (s:site-provision-user site))
                             :input-string nil
                             :directory nil)
                       (list :label "Running Lisp provisioner"
                             :argv (build-ssh-argv site +remote-sbcl-command+
                                                   :user (s:site-provision-user site))
                             :input-string (tpl:render-provision-script site)
                             :directory nil))
                 (when (u:non-empty-string-p (s:site-repo site))
                   (list (list :label (format nil "Cloning repository as ~a" (s:site-app-user site))
                               :argv (build-ssh-argv site +remote-sbcl-command+
                                                     :user (s:site-app-user site)
                                                     :forward-agent t)
                               :input-string (tpl:render-clone-script site)
                               :directory nil))))))
    (run-steps-in-job job steps on-complete)
    job))

(defun start-deploy (site &key (git-push nil) on-complete)
  (tpl:ensure-valid-site site)
  (let* ((id (s:site-id site))
         (log-path (make-log-path id :deploy))
         (job (%make-job :id (next-job-id)
                         :site-id id
                         :kind :deploy
                         :title (format nil "Deploy ~a (~a)" id (s:site-branch site))
                         :started-at (get-universal-time)
                         :log-path (namestring log-path)))
         (steps '()))
    (when (and git-push (u:non-empty-string-p (s:site-project-dir site)))
      (push (list :label "Pushing local git branch"
                  :argv (list "git" "-C" (s:site-project-dir site) "push")
                  :input-string nil
                  :directory nil)
            steps))
    (push (list :label (format nil "Deploying on ~a@~a" (s:site-app-user site) (s:site-host site))
                :argv (build-ssh-argv site +remote-sbcl-command+
                                      :user (s:site-app-user site)
                                      :forward-agent t)
                :input-string (tpl:render-deploy-script site :include-staging t)
                :directory nil)
          steps)
    (run-steps-in-job job (nreverse steps) on-complete)
    job))

(defun start-rollback (site &key on-complete)
  (tpl:ensure-valid-site site)
  (run-streaming-command (s:site-id site)
                         :rollback
                         (format nil "Rollback ~a" (s:site-id site))
                         (build-ssh-argv site +remote-sbcl-command+ :user (s:site-app-user site))
                         :input-string (tpl:render-rollback-script site)
                         :on-complete on-complete))

(defun start-sync-env (site &key on-complete)
  "Stream local env files (and origin certs when :cloudflare-origin) over SSH stdin
using a Common Lisp writer script. Contents are never logged."
  (tpl:ensure-valid-site site)
  (let ((transfers '()))
    (dolist (spec (s:site-env-files site))
      (let ((local (getf spec :local))
            (remote (getf spec :remote))
            (mode (or (getf spec :mode) "600"))
            (optional (getf spec :optional)))
        (cond ((and (u:non-empty-string-p local) (probe-file local))
               (push (list :local local :remote remote :mode mode
                           :user (if (uiop:string-prefix-p "/etc/" remote)
                                     (s:site-provision-user site)
                                     (s:site-app-user site)))
                     transfers))
              ((not optional)
               (error "Missing local env file: ~a" local)))))
    (when (eq (s:site-tls-mode site) :cloudflare-origin)
      (let ((cert (u:trim (s:site-origin-cert-path site)))
            (key (u:trim (s:site-origin-key-path site))))
        (when (and (plusp (length cert)) (probe-file cert))
          (push (list :local cert :remote (s:effective-origin-cert-remote site)
                      :mode "644" :owner "caddy:caddy" :user (s:site-provision-user site))
                transfers))
        (when (and (plusp (length key)) (probe-file key))
          (push (list :local key :remote (s:effective-origin-key-remote site)
                      :mode "600" :owner "caddy:caddy" :user (s:site-provision-user site))
                transfers))))
    (when (null transfers)
      (error "No local env files or certificates found to sync."))
    (let* ((id (s:site-id site))
           (log-path (make-log-path id :sync-env))
           (job (%make-job :id (next-job-id)
                           :site-id id
                           :kind :sync-env
                           :title (format nil "Sync env (~d files)" (length transfers))
                           :started-at (get-universal-time)
                           :log-path (namestring log-path)))
           (steps (loop :for xfer :in (nreverse transfers)
                        :for local = (getf xfer :local)
                        :for remote = (getf xfer :remote)
                        :for mode = (getf xfer :mode)
                        :for owner = (getf xfer :owner)
                        :for user = (getf xfer :user)
                        :collect (list :label (format nil "Uploading ~a -> ~a" local remote)
                                       :argv (build-ssh-argv site +remote-sbcl-command+ :user user)
                                       :input-string (tpl:render-write-file-script
                                                      remote
                                                      (u:read-text-file local)
                                                      mode
                                                      :owner owner)
                                       :directory nil))))
      (run-steps-in-job job steps on-complete)
      job)))

(defun start-status-check (site &key on-status)
  (tpl:ensure-valid-site site)
  (run-streaming-command (s:site-id site)
                         :status
                         (format nil "Status ~a" (s:site-id site))
                         (build-ssh-argv site +remote-sbcl-command+ :user (s:site-app-user site))
                         :input-string (tpl:render-status-script site)
                         :on-complete (lambda (job)
                                        (when (and on-status (eq (job-status job) :succeeded))
                                          (funcall on-status
                                                   (parse-status-output (job-lines-snapshot job)))))))

(defun start-live-logs (site &key (lines 100) on-complete)
  (tpl:ensure-valid-site site)
  (let ((cmd (format nil "journalctl -u ~a -n ~d -f --no-pager"
                     (u:shell-quote (format nil "~a.service" (s:site-id site)))
                     lines)))
    (run-streaming-command (s:site-id site)
                           :live-logs
                           (format nil "Live logs ~a" (s:site-id site))
                           (build-ssh-argv site cmd :user (s:site-app-user site))
                           :on-complete on-complete)))
