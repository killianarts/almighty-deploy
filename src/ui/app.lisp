(defpackage #:almighty-deploy/ui/app
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:u #:almighty-deploy/util)
                    (#:s #:almighty-deploy/site)
                    (#:tpl #:almighty-deploy/templates)
                    (#:boot #:almighty-deploy/bootstrap)
                    (#:r #:almighty-deploy/runner)
                    (#:st #:almighty-deploy/ui/state))
  (:export #:make-app
           #:open-deploy-app
           #:run-deploy-app))

(in-package #:almighty-deploy/ui/app)

(defparameter +detail-tabs+
  '((:overview . "Overview")
    (:logs . "Logs")
    (:config . "Configuration")
    (:files . "Generated Files")))

(defparameter +tls-modes+
  '((:letsencrypt . "Let's Encrypt (auto)")
    (:cloudflare-origin . "Cloudflare Origin cert")))

(defparameter +build-systems+
  '((:sbcl . "SBCL (build.lisp)")
    (:roswell . "Roswell (ros build)")))

(defun status-badge-text (status)
  (case status
    (:running "RUNNING")
    (:succeeded "SUCCEEDED")
    (:failed "FAILED")
    (:cancelled "CANCELLED")
    (otherwise "UNKNOWN")))

(defun directory-from-selected-file (path)
  (when path
    (namestring (uiop:pathname-directory-pathname path))))

(defun report-action-error (err)
  (bolt:toast (format nil "Error: ~a" err) :seconds 5))

(defun trigger-job (state thunk &key (show-logs t))
  (handler-case
      (let ((job (funcall thunk)))
        (st:add-job state job)
        (when show-logs
          (setf (st:state-active-tab state) :logs))
        (bolt:toast (format nil "Started: ~a" (r:job-title job)) :seconds 2))
    (error (err)
      (report-action-error err))))

(defun run-bootstrap (state site &key overwrite)
  (handler-case
      (multiple-value-bind (written skipped)
          (boot:bootstrap-project site :overwrite overwrite)
        (bolt:toast (format nil "Bootstrapped ~d files (~d skipped)"
                            (length written) (length skipped))
                    :seconds 4)
        (when (and (st:selected-site state)
                   (string= (s:site-id (st:selected-site state)) (s:site-id site)))
          (setf (st:state-active-tab state) :files)))
    (error (err)
      (report-action-error err))))

(defun save-config-draft (state)
  (let* ((draft (st:state-config-draft state))
         (site (st:draft->site draft)))
    (multiple-value-bind (ok errors) (s:validate-site site)
      (if (not ok)
          (setf (st:state-config-error state) (u:join-lines errors))
          (progn
            (setf (st:state-sites state) (s:upsert-site (st:state-sites state) site)
                  (st:state-selected-id state) (s:site-id site)
                  (st:state-config-draft state) (st:site->draft site)
                  (st:state-config-dirty-p state) nil
                  (st:state-config-error state) nil)
            (s:save-registry (st:state-sites state))
            (bolt:toast (format nil "Saved ~a" (s:site-id site)) :seconds 2))))))

(defun create-site-from-dialog (state)
  (let* ((draft (st:state-new-site-draft state))
         (site (st:draft->site draft)))
    (multiple-value-bind (ok errors) (s:validate-site site)
      (cond
        ((not ok)
         (setf (st:state-new-site-error state) (u:join-lines errors)))
        ((s:find-site (st:state-sites state) (s:site-id site))
         (setf (st:state-new-site-error state)
               (format nil "A site with ID ~s already exists." (s:site-id site))))
        (t
         (setf (st:state-sites state) (s:upsert-site (st:state-sites state) site))
         (s:save-registry (st:state-sites state))
         (st:select-site state (s:site-id site))
         (setf (st:state-new-site-open-p state) nil
               (st:state-new-site-error state) nil
               (st:state-new-site-draft state) (st:empty-draft))
         (if (and (st:draft-bootstrap-now-p draft)
                  (u:non-empty-string-p (s:site-project-dir site)))
             (run-bootstrap state site :overwrite nil)
             (bolt:toast (format nil "Added ~a" (s:site-id site)) :seconds 3)))))))

(defun delete-selected-site (state)
  (let ((site (st:selected-site state)))
    (when site
      (let ((id (s:site-id site)))
        (setf (st:state-sites state) (s:remove-site (st:state-sites state) id))
        (s:save-registry (st:state-sites state))
        (let ((first-site (first (st:state-sites state))))
          (st:select-site state (when first-site (s:site-id first-site))))
        (bolt:toast (format nil "Removed ~a" id) :seconds 3)))))

(defun draw-labeled-field (id label-text value &key (width 320) placeholder on-change)
  (bolt:row (:gap 12 :cross-align :center)
    (bolt:sized (:width 150)
      (bolt:label label-text :id (intern (format nil "~a-LABEL" id) :keyword)))
    (multiple-value-bind (text changed)
        (bolt:text-field value :id id :width width :placeholder placeholder :flex 1)
      (when (and changed on-change)
        (funcall on-change text)))))

(defun draw-top-bar (state site)
  (let ((running (when site (st:running-job-for-site state (s:site-id site)))))
    (bolt:panel (:id :top-bar :all 12 :radius 0 :border-width 1)
      (bolt:row (:gap 12 :cross-align :center)
        (bolt:label "Almighty Deploy" :id :app-title :size 18)
        (when site
          (bolt:label (if (u:non-empty-string-p (s:site-domain site))
                          (format nil "— ~a" (s:site-domain site))
                          (format nil "— ~a" (s:site-id site)))
                      :id :top-site-label))
        (bolt:spacer :flex 1)
        (when running
          (bolt:row (:gap 8 :cross-align :center)
            (bolt:spinner :id :running-spinner :size 16)
            (bolt:label (r:job-title running) :id :running-label)
            (when (bolt:button "Stop" :id :stop-job-btn :style :secondary)
              (r:cancel-job running)
              (bolt:toast "Stopping active job..." :seconds 2))))
        (when (and site (not running))
          (bolt:row (:gap 8 :cross-align :center)
            (when (bolt:button "Deploy" :id :deploy-btn :style :primary
                               :enabled (u:non-empty-string-p (s:site-host site)))
              (trigger-job state
                           (lambda ()
                             (r:start-deploy site :git-push (st:state-git-push-before-deploy state)))))
            (when (bolt:button "Provision" :id :provision-btn :style :secondary
                               :enabled (u:non-empty-string-p (s:site-host site)))
              (setf (st:state-confirm-action state) :provision))
            (when (bolt:button "Rollback" :id :rollback-btn :style :secondary
                               :enabled (u:non-empty-string-p (s:site-host site)))
              (setf (st:state-confirm-action state) :rollback))
            (when (bolt:button "Sync Env" :id :sync-env-btn :style :secondary
                               :enabled (u:non-empty-string-p (s:site-host site)))
              (trigger-job state (lambda () (r:start-sync-env site))))
            (when (bolt:button "Status" :id :status-btn :style :secondary
                               :enabled (u:non-empty-string-p (s:site-host site)))
              (let ((site-id (s:site-id site)))
                (trigger-job state
                             (lambda ()
                               (r:start-status-check
                                site
                                :on-status (lambda (plist)
                                             (st:record-status state site-id plist))))
                             :show-logs nil)))
            (when (bolt:button "Live Logs" :id :live-logs-btn :style :secondary
                               :enabled (u:non-empty-string-p (s:site-host site)))
              (trigger-job state (lambda () (r:start-live-logs site))))))))))

(defun draw-sidebar (state)
  (let ((sites (st:state-sites state))
        (selected (st:selected-site state)))
    (bolt:padding (:all 12 :flex 1)
      (bolt:column (:gap 10 :cross-align :stretch :flex 1)
        (bolt:row (:gap 8 :cross-align :center)
          (bolt:label "Sites" :id :sites-heading :size 15)
          (bolt:spacer :flex 1)
          (when (bolt:button "+ New Site" :id :new-site-btn :style :primary)
            (setf (st:state-new-site-draft state) (st:empty-draft)
                  (st:state-new-site-error state) nil
                  (st:state-new-site-open-p state) t)))
        (if sites
            (multiple-value-bind (new-id changed)
                (bolt:list-box sites (st:state-selected-id state)
                               :id :sites-list
                               :rows 12
                               :flex 1
                               :key #'s:site-id
                               :label (lambda (site)
                                        (if (u:non-empty-string-p (s:site-name site))
                                            (s:site-name site)
                                            (s:site-id site)))
                               :test #'string=)
              (when (and changed new-id)
                (st:select-site state new-id)))
            (bolt:panel (:id :empty-sites-note :all 12 :flex 1)
              (bolt:paragraph "No sites configured yet." :id :empty-sites-text)))
        (when selected
          (bolt:column (:gap 6 :cross-align :stretch)
            (when (bolt:button "Bootstrap Project" :id :sidebar-bootstrap-btn :style :secondary
                               :enabled (u:non-empty-string-p (s:site-project-dir selected)))
              (run-bootstrap state selected :overwrite nil))
            (when (bolt:button "Delete Site" :id :sidebar-delete-btn :style :plain)
              (setf (st:state-confirm-action state) :delete))))))))

(defun draw-kv-row (id key-text value-text)
  (bolt:row (:gap 12 :cross-align :start)
    (bolt:sized (:width 150)
      (bolt:label key-text :id (intern (format nil "~a-KEY" id) :keyword)))
    (bolt:label (if (u:non-empty-string-p value-text) value-text "—")
                :id (intern (format nil "~a-VAL" id) :keyword)
                :selectable t :flex 1)))

(defun draw-overview-tab (state site)
  (let ((status (st:get-status state (s:site-id site)))
        (jobs (st:site-jobs state (s:site-id site))))
    (bolt:scroll (:id :overview-scroll :flex 1 :gap 12 :cross-align :stretch)
      (bolt:panel (:id :overview-summary :all 14)
        (bolt:column (:gap 6 :cross-align :stretch)
          (bolt:label "Site Summary" :id :summary-heading :size 15)
          (bolt:divider)
          (draw-kv-row :ov-id "App ID" (s:site-id site))
          (draw-kv-row :ov-domain "Domain" (s:site-domain site))
          (draw-kv-row :ov-host "VPS Host" (format nil "~a (SSH :~d)" (if (u:non-empty-string-p (s:site-host site)) (s:site-host site) "not set") (s:site-ssh-port site)))
          (draw-kv-row :ov-users "Users" (format nil "provision: ~a / app: ~a" (s:site-provision-user site) (s:site-app-user site)))
          (draw-kv-row :ov-repo "Git Repo" (format nil "~a (~a)" (if (u:non-empty-string-p (s:site-repo site)) (s:site-repo site) "not set") (s:site-branch site)))
          (draw-kv-row :ov-build "Build" (s:effective-build-command site))
          (draw-kv-row :ov-tls "TLS Mode" (symbol-name (s:site-tls-mode site)))
          (draw-kv-row :ov-health "Health URL" (s:effective-health-url site))
          (draw-kv-row :ov-dir "Project Dir" (s:site-project-dir site))))
      (bolt:panel (:id :overview-status :all 14)
        (bolt:column (:gap 6 :cross-align :stretch)
          (bolt:label "Server Status" :id :status-heading :size 15)
          (bolt:divider)
          (if status
              (bolt:column (:gap 6 :cross-align :stretch)
                (draw-kv-row :st-state "Service" (format nil "~a (~a), PID ~a"
                                                         (or (getf status :active-state) "?")
                                                         (or (getf status :sub-state) "?")
                                                         (or (getf status :main-pid) "0")))
                (draw-kv-row :st-git "Deployed Commit" (format nil "~a — ~a"
                                                               (or (getf status :git-sha) "?")
                                                               (or (getf status :git-subject) "")))
                (draw-kv-row :st-health "HTTP Health" (or (getf status :health-code) "?"))
                (draw-kv-row :st-disk "Disk Free" (or (getf status :disk-free) "?"))
                (draw-kv-row :st-checked "Checked At" (or (getf status :checked-at) "?")))
              (bolt:label "No status check run yet. Click Status to query the server." :id :status-empty))
          (bolt:divider)
          (multiple-value-bind (checked changed)
              (bolt:checkbox "Run git push before deploying"
                             (st:state-git-push-before-deploy state)
                             :id :git-push-toggle)
            (when changed
              (setf (st:state-git-push-before-deploy state) checked)))))
      (bolt:panel (:id :overview-jobs :all 14)
        (bolt:column (:gap 6 :cross-align :stretch)
          (bolt:label "Recent Activity" :id :jobs-heading :size 15)
          (bolt:divider)
          (if jobs
              (loop :for job :in (subseq jobs 0 (min (length jobs) 8))
                    :for jid = (r:job-id job)
                    :do (when (bolt:button (format nil "[~a] ~a"
                                                   (status-badge-text (r:job-status job))
                                                   (r:job-title job))
                                           :id (intern (format nil "JOB-~a" jid) :keyword)
                                           :style :plain)
                          (setf (st:state-selected-job-id state) jid
                                (st:state-saved-log-path state) nil
                                (st:state-active-tab state) :logs)))
              (bolt:label "No jobs run in this session yet." :id :jobs-empty)))))))

(defun draw-logs-tab (state site)
  (let* ((site-id (s:site-id site))
         (jobs (st:site-jobs state site-id))
         (saved (r:load-saved-logs site-id))
         (entries (append (loop :for job :in jobs
                                :collect (list :live (r:job-id job)
                                               (format nil "[~a] ~a"
                                                       (status-badge-text (r:job-status job))
                                                       (r:job-title job))
                                               job))
                          (loop :for slog :in saved
                                :collect (list :saved (r:saved-log-path slog)
                                               (format nil "[DISK] ~a" (r:saved-log-name slog))
                                               slog))))
         (current-key (or (when (st:state-saved-log-path state)
                            (st:state-saved-log-path state))
                          (st:state-selected-job-id state)
                          (when entries (second (first entries)))))
         (selected-entry (find current-key entries :key #'second :test #'equal))
         (log-disk-path (cond
                          ((null selected-entry) nil)
                          ((eq (first selected-entry) :live)
                           (let ((path (r:job-log-path (fourth selected-entry))))
                             (when path (namestring path))))
                          (t (second selected-entry))))
         (header-text (cond
                        ((null selected-entry) "No logs yet. Run Deploy, Provision, Status, or Live Logs.")
                        ((eq (first selected-entry) :live)
                         (let ((job (fourth selected-entry)))
                           (format nil "~a — ~a~@[ (exit ~d)~]"
                                   (r:job-title job)
                                   (status-badge-text (r:job-status job))
                                   (r:job-exit-code job))))
                        (t (format nil "Saved log: ~a" (third selected-entry))))))
    (multiple-value-bind (chunks total-lines shown-lines truncated-p)
        (cond
          ((null selected-entry) (values nil 0 0 nil))
          ((eq (first selected-entry) :live)
           (let ((job (fourth selected-entry)))
             (st:cached-log-tail-chunks state
                                        (list :live (r:job-id job) (r:job-line-count job))
                                        (lambda () (r:job-tail-lines-snapshot job st:+max-visible-log-lines+)))))
          (t
           (let ((path (second selected-entry)))
             (st:cached-log-tail-chunks state
                                        (list :saved path)
                                        (lambda ()
                                          (let ((vec (coerce (u:split-lines (or (u:read-text-file path) ""))
                                                             'vector)))
                                            (values vec (length vec))))))))
      (bolt:column (:gap 10 :cross-align :stretch :flex 1)
        (bolt:row (:gap 10 :cross-align :center)
          (if entries
              (multiple-value-bind (chosen changed)
                  (bolt:dropdown entries current-key
                                 :id :log-selector
                                 :width 360
                                 :style :field
                                 :key #'second
                                 :label #'third
                                 :test #'equal)
                (when (and changed chosen)
                  (let ((entry (find chosen entries :key #'second :test #'equal)))
                    (if (eq (first entry) :live)
                        (setf (st:state-selected-job-id state) (second entry)
                              (st:state-saved-log-path state) nil)
                        (setf (st:state-saved-log-path state) (second entry))))))
              (bolt:label "No log entries" :id :log-selector-empty))
          (bolt:label header-text :id :log-status-label :flex 1))
        (when truncated-p
          (bolt:label (format nil "Showing last ~d of ~d lines~@[ — full log saved at ~a~]"
                              shown-lines total-lines log-disk-path)
                      :id :log-truncation-label
                      :selectable t))
        (bolt:panel (:id :log-panel :all 10 :flex 1)
          (bolt:scroll (:id :log-tail-scroll :cross-align :stretch :follow t)
            (if chunks
                (loop :for (chunk-id . chunk-text) :in chunks
                      :do (bolt:paragraph chunk-text
                                          :id chunk-id
                                          :font :code
                                          :selectable t))
                (bolt:paragraph "Log output will stream here in real time..."
                                :id :log-empty-output
                                :font :code
                                :selectable t))))))))

(defun draw-config-tab (state site)
  (let ((draft (or (st:state-config-draft state)
                   (setf (st:state-config-draft state) (st:site->draft site)))))
    (flet ((dirty () (setf (st:state-config-dirty-p state) t
                           (st:state-config-error state) nil)))
      (when (bolt:shortcut #\s :shortcut)
        (save-config-draft state))
      (bolt:column (:gap 10 :cross-align :stretch :flex 1)
        (bolt:row (:gap 10 :cross-align :center)
          (bolt:label (if (st:state-config-dirty-p state)
                          "Configuration (unsaved changes)"
                          "Configuration")
                      :id :config-heading :size 15)
          (bolt:spacer :flex 1)
          (when (bolt:button "Bootstrap Files" :id :config-bootstrap-btn :style :secondary)
            (let ((candidate (st:draft->site draft)))
              (multiple-value-bind (ok errors) (s:validate-site candidate)
                (if ok
                    (run-bootstrap state candidate :overwrite t)
                    (setf (st:state-config-error state) (u:join-lines errors))))))
          (when (bolt:button "Save Config" :id :config-save-btn :style :primary)
            (save-config-draft state)))
        (when (st:state-config-error state)
          (bolt:panel (:id :config-error-panel :all 10 :border-color :field-invalid)
            (bolt:paragraph (st:state-config-error state) :id :config-error-text :color :field-invalid)))
        (bolt:scroll (:id :config-scroll :flex 1 :gap 8 :cross-align :stretch)
          (draw-labeled-field :cfg-name "Display Name" (st:draft-name draft)
                              :on-change (lambda (v) (setf (st:draft-name draft) v) (dirty)))
          (bolt:row (:gap 12 :cross-align :center)
            (bolt:sized (:width 150) (bolt:label "Project Dir" :id :cfg-project-dir-label))
            (multiple-value-bind (v changed)
                (bolt:text-field (st:draft-project-dir draft) :id :cfg-project-dir :width 280 :flex 1)
              (when changed (setf (st:draft-project-dir draft) v) (dirty)))
            (let ((picked (bolt:open-file-dialog :id :cfg-pick-asd :types '("asd")
                                                 :show (bolt:button "Pick .asd..." :id :cfg-pick-asd-btn :style :secondary))))
              (when picked
                (setf (st:draft-project-dir draft) (directory-from-selected-file picked))
                (dirty))))
          (draw-labeled-field :cfg-repo "Git Repo URL" (st:draft-repo draft)
                              :placeholder "git@github.com:user/repo.git"
                              :on-change (lambda (v) (setf (st:draft-repo draft) v) (dirty)))
          (draw-labeled-field :cfg-branch "Branch" (st:draft-branch draft)
                              :on-change (lambda (v) (setf (st:draft-branch draft) v) (dirty)))
          (draw-labeled-field :cfg-host "VPS Host / IP" (st:draft-host draft)
                              :placeholder "203.0.113.10 or server.example.com"
                              :on-change (lambda (v) (setf (st:draft-host draft) v) (dirty)))
          (draw-labeled-field :cfg-domain "Domain" (st:draft-domain draft)
                              :placeholder "example.com"
                              :on-change (lambda (v) (setf (st:draft-domain draft) v) (dirty)))
          (draw-labeled-field :cfg-port "App Port" (st:draft-port draft)
                              :on-change (lambda (v) (setf (st:draft-port draft) v) (dirty)))
          (draw-labeled-field :cfg-ssh-port "SSH Port" (st:draft-ssh-port draft)
                              :on-change (lambda (v) (setf (st:draft-ssh-port draft) v) (dirty)))
          (draw-labeled-field :cfg-prov-user "Provision User" (st:draft-provision-user draft)
                              :on-change (lambda (v) (setf (st:draft-provision-user draft) v) (dirty)))
          (draw-labeled-field :cfg-app-user "App User" (st:draft-app-user draft)
                              :on-change (lambda (v) (setf (st:draft-app-user draft) v) (dirty)))
          (draw-labeled-field :cfg-ssh-key "SSH Key (opt.)" (st:draft-ssh-key draft)
                              :placeholder "~/.ssh/id_ed25519"
                              :on-change (lambda (v) (setf (st:draft-ssh-key draft) v) (dirty)))
          (bolt:row (:gap 12 :cross-align :center)
            (bolt:sized (:width 150) (bolt:label "TLS Mode" :id :cfg-tls-label))
            (multiple-value-bind (val changed)
                (bolt:dropdown +tls-modes+ (st:draft-tls-mode draft)
                               :id :cfg-tls-dropdown :width 240 :style :field
                               :key #'car :label #'cdr)
              (when changed (setf (st:draft-tls-mode draft) val) (dirty))))
          (when (eq (st:draft-tls-mode draft) :cloudflare-origin)
            (let ((default-id (let ((trimmed (u:trim (st:draft-id draft))))
                                (if (plusp (length trimmed)) trimmed (s:site-id site)))))
              (bolt:column (:gap 8 :cross-align :stretch)
                (draw-labeled-field :cfg-origin-cert "Local Origin Cert" (st:draft-origin-cert-path draft)
                                    :placeholder "/local/path/origin-cert.pem (for Sync Env)"
                                    :on-change (lambda (v) (setf (st:draft-origin-cert-path draft) v) (dirty)))
                (draw-labeled-field :cfg-origin-key "Local Origin Key" (st:draft-origin-key-path draft)
                                    :placeholder "/local/path/origin-key.pem (for Sync Env)"
                                    :on-change (lambda (v) (setf (st:draft-origin-key-path draft) v) (dirty)))
                (draw-labeled-field :cfg-origin-cert-remote "Remote Origin Cert" (st:draft-origin-cert-remote-path draft)
                                    :placeholder (format nil "/etc/caddy/~a/origin-cert.pem" default-id)
                                    :on-change (lambda (v) (setf (st:draft-origin-cert-remote-path draft) v) (dirty)))
                (draw-labeled-field :cfg-origin-key-remote "Remote Origin Key" (st:draft-origin-key-remote-path draft)
                                    :placeholder (format nil "/etc/caddy/~a/origin-key.pem" default-id)
                                    :on-change (lambda (v) (setf (st:draft-origin-key-remote-path draft) v) (dirty))))))
          (bolt:row (:gap 12 :cross-align :center)
            (bolt:sized (:width 150) (bolt:label "Build System" :id :cfg-build-sys-label))
            (multiple-value-bind (val changed)
                (bolt:dropdown +build-systems+ (st:draft-build-system draft)
                               :id :cfg-build-sys-dropdown :width 240 :style :field
                               :key #'car :label #'cdr)
              (when changed (setf (st:draft-build-system draft) val) (dirty))))
          (draw-labeled-field :cfg-build-cmd "Build Cmd (opt.)" (st:draft-build-command draft)
                              :placeholder "Overrides default build command"
                              :on-change (lambda (v) (setf (st:draft-build-command draft) v) (dirty)))
          (draw-labeled-field :cfg-health-url "Health URL (opt.)" (st:draft-health-url draft)
                              :placeholder "http://localhost:5000/"
                              :on-change (lambda (v) (setf (st:draft-health-url draft) v) (dirty)))
          (draw-labeled-field :cfg-post-deploy "Post-Deploy Hook" (st:draft-post-deploy draft)
                              :placeholder "Optional command run after health check"
                              :on-change (lambda (v) (setf (st:draft-post-deploy draft) v) (dirty)))
          (bolt:column (:gap 4 :cross-align :stretch)
            (bolt:label "Apt Packages (one per line or space-separated)" :id :cfg-apt-label)
            (multiple-value-bind (v changed)
                (bolt:text-area (st:draft-apt-packages-text draft) :id :cfg-apt-area :rows 4 :width 520)
              (when changed (setf (st:draft-apt-packages-text draft) v) (dirty))))
          (bolt:column (:gap 4 :cross-align :stretch)
            (bolt:label "Env Files (local | remote | mode | optional)" :id :cfg-env-label)
            (multiple-value-bind (v changed)
                (bolt:text-area (st:draft-env-files-text draft) :id :cfg-env-area :rows 4 :width 520
                                :placeholder "/local/path/cdn.env | /home/deploy/.config/app/cdn.env | 600")
              (when changed (setf (st:draft-env-files-text draft) v) (dirty))))
          (bolt:column (:gap 4 :cross-align :stretch)
            (bolt:label "Systemd Timers (name | on-calendar | command)" :id :cfg-timers-label)
            (multiple-value-bind (v changed)
                (bolt:text-area (st:draft-timers-text draft) :id :cfg-timers-area :rows 3 :width 520
                                :placeholder "clearsessions | daily | /home/deploy/.local/bin/app clearsessions")
              (when changed (setf (st:draft-timers-text draft) v) (dirty)))))))))

(defun draw-files-tab (state site)
  (multiple-value-bind (files err)
      (handler-case (values (tpl:render-all-files site) nil)
        (error (e) (values nil (princ-to-string e))))
    (if err
        (bolt:panel (:id :files-error-panel :all 14 :border-color :field-invalid)
          (bolt:paragraph err :id :files-error-text :color :field-invalid))
        (let* ((idx (min (st:state-preview-file-index state) (max 0 (1- (length files)))))
               (entry (nth idx files)))
          (bolt:row (:gap 12 :cross-align :stretch :flex 1)
            (bolt:column (:gap 6 :cross-align :stretch :width 210)
              (bolt:label (format nil "Files (~d)" (length files)) :id :files-list-heading)
              (multiple-value-bind (new-idx changed)
                  (bolt:list-box files idx
                                 :id :files-list
                                 :width 210
                                 :rows 16
                                 :flex 1
                                 :label #'first)
                (when (and changed (integerp new-idx))
                  (setf (st:state-preview-file-index state) new-idx))))
            (bolt:column (:gap 8 :cross-align :stretch :flex 1)
              (bolt:row (:gap 10 :cross-align :center)
                (bolt:label (format nil "Target: ~a" (second entry)) :id :files-target-label :flex 1)
                (when (bolt:button "Write to Project" :id :files-bootstrap-btn :style :secondary
                                   :enabled (u:non-empty-string-p (s:site-project-dir site)))
                  (run-bootstrap state site :overwrite t)))
              (bolt:code-view (third entry)
                              :id :files-code-view
                              :read-only t
                              :flex 1
                              :rows 22
                              :width 480)))))))

(defun draw-dialogs (state)
  (let ((draft (st:state-new-site-draft state)))
    (when (bolt:dialog (:id :new-site-dialog
                        :open (st:state-new-site-open-p state)
                        :title "Add New Site"
                        :width 580)
            (bolt:column (:gap 8 :cross-align :stretch)
              (when (st:state-new-site-error state)
                (bolt:paragraph (st:state-new-site-error state)
                                :id :ns-error-text :color :field-invalid))
              (draw-labeled-field :ns-id "App ID" (st:draft-id draft)
                                  :placeholder "my-app"
                                  :on-change (lambda (v) (setf (st:draft-id draft) v)))
              (draw-labeled-field :ns-name "Display Name" (st:draft-name draft)
                                  :placeholder "My App"
                                  :on-change (lambda (v) (setf (st:draft-name draft) v)))
              (bolt:row (:gap 12 :cross-align :center)
                (bolt:sized (:width 150) (bolt:label "Project Dir" :id :ns-project-dir-label))
                (multiple-value-bind (v changed)
                    (bolt:text-field (st:draft-project-dir draft) :id :ns-project-dir :width 240 :flex 1)
                  (when changed (setf (st:draft-project-dir draft) v)))
                (let ((picked (bolt:open-file-dialog :id :ns-pick-asd :types '("asd")
                                                     :show (bolt:button "Pick .asd..." :id :ns-pick-asd-btn :style :secondary))))
                  (when picked
                    (setf (st:draft-project-dir draft) (directory-from-selected-file picked))
                    (when (zerop (length (u:trim (st:draft-id draft))))
                      (setf (st:draft-id draft) (pathname-name picked))))))
              (draw-labeled-field :ns-repo "Git Repo URL" (st:draft-repo draft)
                                  :placeholder "git@github.com:user/repo.git"
                                  :on-change (lambda (v) (setf (st:draft-repo draft) v)))
              (draw-labeled-field :ns-branch "Branch" (st:draft-branch draft)
                                  :on-change (lambda (v) (setf (st:draft-branch draft) v)))
              (draw-labeled-field :ns-host "VPS Host / IP" (st:draft-host draft)
                                  :placeholder "203.0.113.10"
                                  :on-change (lambda (v) (setf (st:draft-host draft) v)))
              (draw-labeled-field :ns-domain "Domain" (st:draft-domain draft)
                                  :placeholder "example.com"
                                  :on-change (lambda (v) (setf (st:draft-domain draft) v)))
              (draw-labeled-field :ns-port "App Port" (st:draft-port draft)
                                  :on-change (lambda (v) (setf (st:draft-port draft) v)))
              (bolt:row (:gap 12 :cross-align :center)
                (bolt:sized (:width 150) (bolt:label "Build System" :id :ns-build-label))
                (multiple-value-bind (val changed)
                    (bolt:dropdown +build-systems+ (st:draft-build-system draft)
                                   :id :ns-build-dropdown :width 240 :style :field
                                   :key #'car :label #'cdr)
                  (when changed (setf (st:draft-build-system draft) val))))
              (bolt:row (:gap 12 :cross-align :center)
                (bolt:sized (:width 150) (bolt:label "TLS Mode" :id :ns-tls-label))
                (multiple-value-bind (val changed)
                    (bolt:dropdown +tls-modes+ (st:draft-tls-mode draft)
                                   :id :ns-tls-dropdown :width 240 :style :field
                                   :key #'car :label #'cdr)
                  (when changed (setf (st:draft-tls-mode draft) val))))
              (multiple-value-bind (checked changed)
                  (bolt:checkbox "Bootstrap project files now"
                                 (st:draft-bootstrap-now-p draft)
                                 :id :ns-bootstrap-check)
                (when changed (setf (st:draft-bootstrap-now-p draft) checked)))
              (bolt:row (:gap 8 :main-align :end)
                (when (bolt:button "Cancel" :id :ns-cancel-btn :style :secondary)
                  (setf (st:state-new-site-open-p state) nil))
                (when (bolt:button "Create" :id :ns-create-btn :style :primary)
                  (create-site-from-dialog state)))))
      (setf (st:state-new-site-open-p state) nil)))
  (let ((action (st:state-confirm-action state))
        (site (st:selected-site state)))
    (when (and action site)
      (let* ((title (case action
                      (:provision (format nil "Provision ~a?" (s:site-host site)))
                      (:rollback (format nil "Rollback ~a?" (s:site-id site)))
                      (:delete (format nil "Delete ~a from registry?" (s:site-id site)))))
             (body (case action
                     (:provision "Installs Ubuntu packages, SBCL, Caddy, firewall rules, app user, narrow sudoers, clones repo, and stages configs over SSH.")
                     (:rollback "Restores the previous backup binary, restarts the systemd service, and runs the health check.")
                     (:delete "Removes this site from Almighty Deploy. Local project files and the remote server are not touched.")))
             (confirm-label (case action
                              (:provision "Run Provision")
                              (:rollback "Rollback Now")
                              (:delete "Delete"))))
        (when (bolt:dialog (:id :confirm-dialog :open t :title title :width 440)
                (bolt:column (:gap 12 :cross-align :stretch)
                  (bolt:paragraph body :id :confirm-body)
                  (bolt:row (:gap 8 :main-align :end)
                    (when (bolt:button "Cancel" :id :confirm-cancel-btn :style :secondary)
                      (setf (st:state-confirm-action state) nil))
                    (when (bolt:button confirm-label :id :confirm-ok-btn :style :primary)
                      (setf (st:state-confirm-action state) nil)
                      (case action
                        (:provision (trigger-job state (lambda () (r:start-provision site))))
                        (:rollback (trigger-job state (lambda () (r:start-rollback site))))
                        (:delete (delete-selected-site state)))))))
          (setf (st:state-confirm-action state) nil))))))

(defun make-app (&key (initial-sites nil supplied-p) initial-state)
  "Create the Almighty Deploy desktop application function."
  (bolt:session-let ((state (or initial-state
                                (let* ((sites (if supplied-p initial-sites (s:load-registry)))
                                       (first-site (first sites))
                                       (st (st:make-app-state :sites sites)))
                                  (when first-site
                                    (st:select-site st (s:site-id first-site)))
                                  st))))
    (lambda ()
      (when (st:any-job-running-p state)
        (bolt:ask-for-frame))
      (let ((site (st:selected-site state)))
        (bolt:column (:gap 0 :cross-align :stretch :flex 1)
          (draw-top-bar state site)
          (bolt:split (:id :main-split :size 250 :min 190 :flex 1)
            (draw-sidebar state)
            (bolt:padding (:all 16 :flex 1)
              (if site
                  (bolt:column (:gap 12 :cross-align :stretch :flex 1)
                    (multiple-value-bind (tab changed)
                        (bolt:tabs +detail-tabs+ (st:state-active-tab state)
                                   :id :detail-tabs
                                   :key #'car
                                   :label #'cdr)
                      (when changed
                        (setf (st:state-active-tab state) tab)))
                    (case (st:state-active-tab state)
                      (:overview (draw-overview-tab state site))
                      (:logs (draw-logs-tab state site))
                      (:config (draw-config-tab state site))
                      (:files (draw-files-tab state site))))
                  (bolt:center (:flex 1)
                    (bolt:panel (:id :empty-workspace :all 24 :width 420)
                      (bolt:column (:gap 12 :cross-align :center)
                        (bolt:label "Welcome to Almighty Deploy" :id :empty-title :size 18)
                        (bolt:paragraph "Add a site to bootstrap its deploy files, provision a fresh Ubuntu server, and stream live deploy logs over SSH."
                                        :id :empty-desc)
                        (when (bolt:button "+ Add Your First Site" :id :empty-add-btn :style :primary)
                          (setf (st:state-new-site-draft state) (st:empty-draft)
                                (st:state-new-site-error state) nil
                                (st:state-new-site-open-p state) t))))))))))
      (draw-dialogs state))))

(defun open-deploy-app ()
  "Open the Almighty Deploy window from SBCL or Sly."
  (bolt:open-app 'make-app :title "Almighty Deploy" :width 1120 :height 740))

(defun run-deploy-app ()
  "Run Almighty Deploy on the main thread (for terminal SBCL / standalone launch)."
  (bolt:run-app 'make-app :title "Almighty Deploy" :width 1120 :height 740))
