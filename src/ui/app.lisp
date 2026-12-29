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
           #:run-deploy-app
           #:status-color))

(in-package #:almighty-deploy/ui/app)

;;; Windows are blue whether the system is light or dark. The other themes stay
;;; a choice in the top bar and the View menu.
(bolt:set-window-themes :light :almighty-lisp :dark :almighty-lisp)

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

(defun theme-display-name (theme-name)
  "Format a theme's name, such as :ALMIGHTY-LISP, for menus and dropdowns."
  (format nil "~{~:(~a~)~^ ~}"
          (uiop:split-string (symbol-name theme-name) :separator "-")))

(defun active-theme-name (choice)
  "The name of the theme to draw in: CHOICE if it is a loaded theme, else the window default."
  (if (member choice (bolt:theme-names))
      choice
      (bolt:theme-name (bolt:window-theme (bolt:appearance)))))

(defun status-color (kind &optional (against (bolt:theme-color :panel)))
  "Return a packed color for status KIND (:ok, :live, :danger) with at least 4.5:1
contrast on the surface AGAINST, or the theme's :text if neither shade has it."
  (multiple-value-bind (on-light on-dark)
      (ecase kind
        (:ok (values (bolt:parse-color "#146635") (bolt:parse-color "#5ce08e")))
        (:live (values (bolt:parse-color "#00606e") (bolt:parse-color "#53eafd")))
        (:danger (values (bolt:parse-color "#a81f28") (bolt:parse-color "#ffb0b5"))))
    (let ((c-light (bolt:contrast-ratio on-light against))
          (c-dark (bolt:contrast-ratio on-dark against)))
      (cond
        ((and (>= c-light 4.5d0) (>= c-light c-dark)) on-light)
        ((>= c-dark 4.5d0) on-dark)
        (t (bolt:theme-color :text))))))

(defun face-color ()
  "The surface of a pressable row: the theme's face where it names one, else :panel."
  (if (getf (bolt:theme-extra (bolt:current-theme)) :face-light-foot)
      (bolt:theme-color :face-light-foot)
      (bolt:theme-color :panel)))

(defun job-status-color (status &optional (against (bolt:theme-color :panel)))
  (case status
    (:succeeded (status-color :ok against))
    (:running (status-color :live against))
    ((:failed :cancelled) (status-color :danger against))
    (otherwise (bolt:theme-color :dim-text))))

(defun service-status-color (active-state)
  (cond
    ((and (stringp active-state) (string-equal active-state "active"))
     (status-color :ok))
    ((and (stringp active-state)
          (or (string-equal active-state "activating")
              (string-equal active-state "reloading")))
     (status-color :live))
    (t (status-color :danger))))

(defun status-dot (id color)
  (bolt:panel (:id id :width 8 :height 8 :radius 0 :color color)))

(defun invalid-port-p (text)
  "Return true when non-empty TEXT is not a valid TCP port (1..65535)."
  (let ((trimmed (u:trim text)))
    (when (plusp (length trimmed))
      (let ((parsed (ignore-errors (parse-integer trimmed :junk-allowed nil))))
        (not (and (integerp parsed) (<= 1 parsed 65535)))))))

(defun draft-invalid-fields (draft)
  "Keywords naming the fields of DRAFT that fail validation."
  (nth-value 2 (s:validate-site (st:draft->site draft))))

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

(defun draw-app-menus (state site)
  (let* ((running (when site (st:running-job-for-site state (s:site-id site))))
         (can-act (and site (not running) (u:non-empty-string-p (s:site-host site))))
         (site-choice (bolt:app-menu "Site"
                                     '(("New Site..." :key #\n)
                                       :separator
                                       ("Save Configuration" :key #\s)
                                       ("Bootstrap Project Files" :key #\b)
                                       :separator
                                       "Delete Site..."))))
    (cond
      ((equal site-choice "New Site...")
       (setf (st:state-new-site-draft state) (st:empty-draft)
             (st:state-new-site-error state) nil
             (st:state-new-site-open-p state) t))
      ((equal site-choice "Save Configuration")
       (when (and site (eq (st:state-active-tab state) :config))
         (save-config-draft state)))
      ((equal site-choice "Bootstrap Project Files")
       (when (and site (u:non-empty-string-p (s:site-project-dir site)))
         (run-bootstrap state site :overwrite nil)))
      ((equal site-choice "Delete Site...")
       (when site
         (setf (st:state-confirm-action state) :delete))))
    (let ((action-choice (bolt:app-menu "Actions"
                                        '(("Deploy" :key #\d)
                                          ("Check Status" :key #\r)
                                          "Sync Env"
                                          "Live Logs"
                                          :separator
                                          "Provision..."
                                          "Rollback..."
                                          :separator
                                          "Stop Active Job"))))
      (cond
        ((equal action-choice "Deploy")
         (when can-act
           (trigger-job state
                        (lambda ()
                          (r:start-deploy site :git-push (st:state-git-push-before-deploy state))))))
        ((equal action-choice "Check Status")
         (when can-act
           (let ((site-id (s:site-id site)))
             (trigger-job state
                          (lambda ()
                            (r:start-status-check
                             site
                             :on-status (lambda (plist)
                                          (st:record-status state site-id plist))))
                          :show-logs nil))))
        ((equal action-choice "Sync Env")
         (when can-act
           (trigger-job state (lambda () (r:start-sync-env site)))))
        ((equal action-choice "Live Logs")
         (when can-act
           (trigger-job state (lambda () (r:start-live-logs site)))))
        ((equal action-choice "Provision...")
         (when can-act
           (setf (st:state-confirm-action state) :provision)))
        ((equal action-choice "Rollback...")
         (when can-act
           (setf (st:state-confirm-action state) :rollback)))
        ((equal action-choice "Stop Active Job")
         (when running
           (r:cancel-job running)
           (bolt:toast "Stopping active job..." :seconds 2)))))
    (let* ((themes (bolt:theme-names))
           (theme-items (loop :for theme-key :in themes
                              :collect (cons (format nil "Theme: ~a" (theme-display-name theme-key))
                                             theme-key)))
           (view-choice (bolt:app-menu "View"
                                       `(("Overview" :key #\1)
                                         ("Logs" :key #\2)
                                         ("Configuration" :key #\3)
                                         ("Generated Files" :key #\4)
                                         :separator
                                         ,@(mapcar #'car theme-items)))))
      (cond
        ((equal view-choice "Overview") (setf (st:state-active-tab state) :overview))
        ((equal view-choice "Logs") (setf (st:state-active-tab state) :logs))
        ((equal view-choice "Configuration") (setf (st:state-active-tab state) :config))
        ((equal view-choice "Generated Files") (setf (st:state-active-tab state) :files))
        (view-choice
         (let ((entry (assoc view-choice theme-items :test #'equal)))
           (when entry
             (setf (st:state-theme state) (cdr entry)))))))))

(defun draw-labeled-field (id label-text value &key (width 320) placeholder on-change invalid (align :left) (flex 1))
  (let ((label-id (intern (format nil "~a-LABEL" id) :keyword)))
    (bolt:row (:gap 12 :cross-align :center)
      (bolt:sized (:width 150)
        (bolt:label label-text :id label-id :color :dim-text))
      (bolt:on-change (value (bolt:text-field value
                                              :id id
                                              :labelled-by label-id
                                              :width width
                                              :placeholder placeholder
                                              :invalid invalid
                                              :align align
                                              :flex flex))
        (when on-change
          (funcall on-change value))))))

(defun draw-top-bar (state site)
  (let ((running (when site (st:running-job-for-site state (s:site-id site)))))
    (bolt:panel (:id :top-bar :color :panel :all 12 :radius 0)
      (bolt:row (:gap 12 :cross-align :center)
        (bolt:label "Almighty Deploy" :id :app-title :font :heading)
        (when site
          (bolt:sized (:max-width 260)
            (bolt:label (if (u:non-empty-string-p (s:site-domain site))
                            (format nil "— ~a" (s:site-domain site))
                            (format nil "— ~a" (s:site-id site)))
                        :id :top-site-label
                        :color :dim-text)))
        (bolt:spacer :flex 1)
        (let ((theme (active-theme-name (st:state-theme state))))
          (bolt:on-change (theme (bolt:dropdown (bolt:theme-names) theme
                                                :id :theme-dropdown
                                                :style :plain
                                                :label #'theme-display-name
                                                :key #'identity
                                                :test #'eq
                                                :tooltip "Switch design system / theme"))
            (setf (st:state-theme state) theme)))
        (when (or running site)
          (bolt:sized (:height 18)
            (bolt:divider :direction :vertical)))
        (when running
          (bolt:row (:gap 8 :cross-align :center)
            (bolt:spinner :id :running-spinner :size 16)
            (bolt:label (r:job-title running) :id :running-label)
            (when (bolt:button "Stop" :id :stop-job-btn :style :secondary
                               :tooltip "Cancel the active SSH job")
              (r:cancel-job running)
              (bolt:toast "Stopping active job..." :seconds 2))))
        (when (and site (not running))
          (bolt:row (:gap 8 :cross-align :center)
            (when (bolt:button "Deploy" :id :deploy-btn :style :primary
                               :tooltip "Build, swap binary, reload services, and check health"
                               :enabled (u:non-empty-string-p (s:site-host site)))
              (trigger-job state
                           (lambda ()
                             (r:start-deploy site :git-push (st:state-git-push-before-deploy state)))))
            (when (bolt:button "Provision" :id :provision-btn :style :secondary
                               :tooltip "Install packages, Caddy, firewall, app user, and clone repo"
                               :enabled (u:non-empty-string-p (s:site-host site)))
              (setf (st:state-confirm-action state) :provision))
            (when (bolt:button "Rollback" :id :rollback-btn :style :secondary
                               :tooltip "Restore the previous backup binary and restart"
                               :enabled (u:non-empty-string-p (s:site-host site)))
              (setf (st:state-confirm-action state) :rollback))
            (when (bolt:button "Sync Env" :id :sync-env-btn :style :secondary
                               :tooltip "Upload env files and origin certificates securely over SSH"
                               :enabled (u:non-empty-string-p (s:site-host site)))
              (trigger-job state (lambda () (r:start-sync-env site))))
            (when (bolt:button "Status" :id :status-btn :style :secondary
                               :tooltip "Query service status, deployed commit, health, and disk free"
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
                               :tooltip "Stream journalctl logs live over SSH"
                               :enabled (u:non-empty-string-p (s:site-host site)))
              (trigger-job state (lambda () (r:start-live-logs site))))))))
    (bolt:divider)))

(defun draw-sidebar (state)
  (let ((sites (st:state-sites state))
        (selected (st:selected-site state)))
    (bolt:padding (:all 12 :flex 1)
      (bolt:column (:gap 10 :cross-align :stretch :flex 1)
        (bolt:row (:gap 8 :cross-align :center)
          (bolt:label "Sites" :id :sites-heading :font '(:heading :size 15))
          (bolt:spacer :flex 1)
          (when (bolt:button "+ New Site" :id :new-site-btn :style :secondary
                             :tooltip "Add a new site configuration")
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
              (bolt:paragraph "No sites configured yet." :id :empty-sites-text :color :dim-text)))
        (when selected
          (bolt:column (:gap 6 :cross-align :stretch)
            (when (bolt:button "Bootstrap Project" :id :sidebar-bootstrap-btn :style :secondary
                               :tooltip "Write missing deploy files into the local project directory"
                               :enabled (u:non-empty-string-p (s:site-project-dir selected)))
              (run-bootstrap state selected :overwrite nil))
            (when (bolt:button "Delete Site" :id :sidebar-delete-btn :style :plain
                               :tooltip "Remove this site from the registry")
              (setf (st:state-confirm-action state) :delete))))))))

(defun draw-kv-row (id key-text value-text &key code)
  (bolt:row (:gap 12 :cross-align :start)
    (bolt:sized (:width 150)
      (bolt:label key-text :id (intern (format nil "~a-KEY" id) :keyword) :color :dim-text))
    (bolt:label (if (u:non-empty-string-p value-text) value-text "—")
                :id (intern (format nil "~a-VAL" id) :keyword)
                :font (when code :code)
                :selectable t :flex 1)))

(defun draw-overview-tab (state site)
  (let ((status (st:get-status state (s:site-id site)))
        (jobs (st:site-jobs state (s:site-id site))))
    (bolt:scroll (:id :overview-scroll :flex 1 :gap 12 :cross-align :stretch)
      (bolt:panel (:id :overview-summary :all 14)
        (bolt:column (:gap 6 :cross-align :stretch)
          (bolt:label "Site Summary" :id :summary-heading :font '(:heading :size 15))
          (bolt:divider)
          (draw-kv-row :ov-id "App ID" (s:site-id site) :code t)
          (draw-kv-row :ov-domain "Domain" (s:site-domain site))
          (draw-kv-row :ov-host "VPS Host"
                       (format nil "~a (SSH :~d)"
                               (if (u:non-empty-string-p (s:site-host site)) (s:site-host site) "not set")
                               (s:site-ssh-port site))
                       :code t)
          (draw-kv-row :ov-users "Users" (format nil "provision: ~a / app: ~a" (s:site-provision-user site) (s:site-app-user site)))
          (draw-kv-row :ov-repo "Git Repo"
                       (format nil "~a (~a)"
                               (if (u:non-empty-string-p (s:site-repo site)) (s:site-repo site) "not set")
                               (s:site-branch site))
                       :code t)
          (draw-kv-row :ov-build "Build" (s:effective-build-command site) :code t)
          (draw-kv-row :ov-tls "TLS Mode" (symbol-name (s:site-tls-mode site)))
          (draw-kv-row :ov-health "Health URL" (s:effective-health-url site) :code t)
          (draw-kv-row :ov-dir "Project Dir" (s:site-project-dir site) :code t)))
      (bolt:panel (:id :overview-status :all 14)
        (bolt:column (:gap 6 :cross-align :stretch)
          (bolt:label "Server Status" :id :status-heading :font '(:heading :size 15))
          (bolt:divider)
          (if status
              (let ((active-state (or (getf status :active-state) "?")))
                (bolt:column (:gap 6 :cross-align :stretch)
                  (bolt:row (:gap 12 :cross-align :center)
                    (bolt:sized (:width 150)
                      (bolt:label "Service" :id :st-state-key :color :dim-text))
                    (bolt:row (:gap 8 :cross-align :center :flex 1)
                      (status-dot :st-state-dot (service-status-color active-state))
                      (bolt:label (format nil "~a (~a), PID ~a"
                                          active-state
                                          (or (getf status :sub-state) "?")
                                          (or (getf status :main-pid) "0"))
                                  :id :st-state-val
                                  :selectable t :flex 1)))
                  (draw-kv-row :st-git "Deployed Commit"
                               (format nil "~a — ~a"
                                       (or (getf status :git-sha) "?")
                                       (or (getf status :git-subject) ""))
                               :code t)
                  (draw-kv-row :st-health "HTTP Health" (or (getf status :health-code) "?") :code t)
                  (draw-kv-row :st-disk "Disk Free" (or (getf status :disk-free) "?"))
                  (draw-kv-row :st-checked "Checked At" (or (getf status :checked-at) "?"))))
              (bolt:label "No status check run yet. Click Status to query the server."
                          :id :status-empty :color :dim-text))
          (bolt:divider :dash '(2 3))
          (bolt:sync (st:state-git-push-before-deploy state)
            (bolt:checkbox "Run git push before deploying"
                           (st:state-git-push-before-deploy state)
                           :id :git-push-toggle
                           :style :tick))))
      (bolt:panel (:id :overview-jobs :all 14)
        (bolt:column (:gap 6 :cross-align :stretch)
          (bolt:label "Recent Activity" :id :jobs-heading :font '(:heading :size 15))
          (bolt:divider)
          (if jobs
              (loop :for job :in (subseq jobs 0 (min (length jobs) 8))
                    :for jid = (r:job-id job)
                    :do (when (bolt:pressable (:id (intern (format nil "JOB-~a" jid) :keyword)
                                               :all 6
                                               :look :plain
                                               :tooltip "Open job logs")
                                (bolt:row (:gap 8 :cross-align :center)
                                  (status-dot (intern (format nil "JOB-~a-DOT" jid) :keyword)
                                              (job-status-color (r:job-status job) (face-color)))
                                  (bolt:label (format nil "[~a] ~a"
                                                      (status-badge-text (r:job-status job))
                                                      (r:job-title job))
                                              :id (intern (format nil "JOB-~a-LABEL" jid) :keyword)
                                              :flex 1)))
                          (setf (st:state-selected-job-id state) jid
                                (st:state-saved-log-path state) nil
                                (st:state-active-tab state) :logs)))
              (bolt:label "No jobs run in this session yet." :id :jobs-empty :color :dim-text)))))))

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
              (let ((chosen current-key))
                (bolt:on-change (chosen
                                 (bolt:dropdown entries current-key
                                                :id :log-selector
                                                :width 360
                                                :style :field
                                                :key #'second
                                                :label #'third
                                                :test #'equal))
                  (let ((entry (find chosen entries :key #'second :test #'equal)))
                    (if (eq (first entry) :live)
                        (setf (st:state-selected-job-id state) (second entry)
                              (st:state-saved-log-path state) nil)
                        (setf (st:state-saved-log-path state) (second entry))))))
              (bolt:label "No log entries" :id :log-selector-empty :color :dim-text))
          (bolt:row (:gap 8 :cross-align :center :flex 1)
            (when (and selected-entry (eq (first selected-entry) :live))
              (status-dot :log-status-dot
                          (job-status-color (r:job-status (fourth selected-entry))
                                            (bolt:theme-color :background))))
            (bolt:label header-text :id :log-status-label :flex 1)))
        (when truncated-p
          (bolt:label (format nil "Showing last ~d of ~d lines~@[ — full log saved at ~a~]"
                              shown-lines total-lines log-disk-path)
                      :id :log-truncation-label
                      :color :dim-text
                      :selectable t))
        (bolt:panel (:id :log-panel
                     :color :field-fill
                     :border-color :field-border
                     :border-width 1
                     :radius 0
                     :all 10
                     :flex 1)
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
                                :color :dim-text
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
                      :id :config-heading :font '(:heading :size 15))
          (bolt:spacer :flex 1)
          (when (bolt:button "Bootstrap Files" :id :config-bootstrap-btn :style :secondary
                             :tooltip "Write and overwrite generated deploy files in the project directory")
            (let ((candidate (st:draft->site draft)))
              (multiple-value-bind (ok errors) (s:validate-site candidate)
                (if ok
                    (run-bootstrap state candidate :overwrite t)
                    (setf (st:state-config-error state) (u:join-lines errors))))))
          (when (bolt:button "Save Config" :id :config-save-btn
                             :style (if (st:state-config-dirty-p state) :primary :secondary)
                             :tooltip "Validate and save this site configuration")
            (save-config-draft state)))
        (when (st:state-config-error state)
          (let ((danger (status-color :danger)))
            (bolt:panel (:id :config-error-panel :color :panel :all 10 :border-color :field-border :border-width 2)
              (bolt:paragraph (st:state-config-error state) :id :config-error-text :color danger))))
        (let ((invalid (when (st:state-config-error state) (draft-invalid-fields draft))))
          (flet ((bad (field) (and (member field invalid) t)))
            (bolt:scroll (:id :config-scroll :flex 1 :gap 8 :cross-align :stretch)
              (draw-labeled-field :cfg-name "Display Name" (st:draft-name draft)
                                  :on-change (lambda (v) (setf (st:draft-name draft) v) (dirty)))
              (bolt:row (:gap 12 :cross-align :center)
                (bolt:sized (:width 150) (bolt:label "Project Dir" :id :cfg-project-dir-label :color :dim-text))
                (bolt:on-change ((st:draft-project-dir draft)
                                 (bolt:text-field (st:draft-project-dir draft)
                                                  :id :cfg-project-dir
                                                  :labelled-by :cfg-project-dir-label
                                                  :width 280
                                                  :flex 1))
                  (dirty))
                (let ((picked (bolt:open-file-dialog :id :cfg-pick-asd :types '("asd")
                                                     :show (bolt:button "Pick .asd..." :id :cfg-pick-asd-btn :style :secondary))))
                  (when picked
                    (setf (st:draft-project-dir draft) (directory-from-selected-file picked))
                    (dirty))))
              (draw-labeled-field :cfg-repo "Git Repo URL" (st:draft-repo draft)
                                  :placeholder "git@github.com:user/repo.git"
                                  :on-change (lambda (v) (setf (st:draft-repo draft) v) (dirty)))
              (draw-labeled-field :cfg-branch "Branch" (st:draft-branch draft)
                                  :invalid (bad :branch)
                                  :on-change (lambda (v) (setf (st:draft-branch draft) v) (dirty)))
              (bolt:divider :dash '(2 3))
              (draw-labeled-field :cfg-host "VPS Host / IP" (st:draft-host draft)
                                  :invalid (bad :host)
                                  :placeholder "203.0.113.10 or server.example.com"
                                  :on-change (lambda (v) (setf (st:draft-host draft) v) (dirty)))
              (draw-labeled-field :cfg-domain "Domain" (st:draft-domain draft)
                                  :invalid (bad :domain)
                                  :placeholder "example.com"
                                  :on-change (lambda (v) (setf (st:draft-domain draft) v) (dirty)))
              (draw-labeled-field :cfg-port "App Port" (st:draft-port draft)
                                  :width 100 :align :center :flex 0
                                  :invalid (or (invalid-port-p (st:draft-port draft)) (bad :port))
                                  :on-change (lambda (v) (setf (st:draft-port draft) v) (dirty)))
              (draw-labeled-field :cfg-ssh-port "SSH Port" (st:draft-ssh-port draft)
                                  :width 100 :align :center :flex 0
                                  :invalid (or (invalid-port-p (st:draft-ssh-port draft)) (bad :ssh-port))
                                  :on-change (lambda (v) (setf (st:draft-ssh-port draft) v) (dirty)))
              (draw-labeled-field :cfg-prov-user "Provision User" (st:draft-provision-user draft)
                                  :invalid (bad :provision-user)
                                  :on-change (lambda (v) (setf (st:draft-provision-user draft) v) (dirty)))
              (draw-labeled-field :cfg-app-user "App User" (st:draft-app-user draft)
                                  :invalid (bad :app-user)
                                  :on-change (lambda (v) (setf (st:draft-app-user draft) v) (dirty)))
              (draw-labeled-field :cfg-ssh-key "SSH Key (opt.)" (st:draft-ssh-key draft)
                                  :invalid (bad :ssh-key)
                                  :placeholder "~/.ssh/id_ed25519"
                                  :on-change (lambda (v) (setf (st:draft-ssh-key draft) v) (dirty)))
              (bolt:divider :dash '(2 3))
              (bolt:row (:gap 12 :cross-align :center)
                (bolt:sized (:width 150) (bolt:label "TLS Mode" :id :cfg-tls-label :color :dim-text))
                (bolt:on-change ((st:draft-tls-mode draft)
                                 (bolt:dropdown +tls-modes+ (st:draft-tls-mode draft)
                                                :id :cfg-tls-dropdown
                                                :labelled-by :cfg-tls-label
                                                :width 240
                                                :style :field
                                                :key #'car
                                                :label #'cdr))
                  (dirty)))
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
                                        :invalid (bad :origin-cert-remote-path)
                                        :placeholder (format nil "/etc/caddy/~a/origin-cert.pem" default-id)
                                        :on-change (lambda (v) (setf (st:draft-origin-cert-remote-path draft) v) (dirty)))
                    (draw-labeled-field :cfg-origin-key-remote "Remote Origin Key" (st:draft-origin-key-remote-path draft)
                                        :invalid (bad :origin-key-remote-path)
                                        :placeholder (format nil "/etc/caddy/~a/origin-key.pem" default-id)
                                        :on-change (lambda (v) (setf (st:draft-origin-key-remote-path draft) v) (dirty))))))
              (bolt:row (:gap 12 :cross-align :center)
                (bolt:sized (:width 150) (bolt:label "Build System" :id :cfg-build-sys-label :color :dim-text))
                (bolt:on-change ((st:draft-build-system draft)
                                 (bolt:dropdown +build-systems+ (st:draft-build-system draft)
                                                :id :cfg-build-sys-dropdown
                                                :labelled-by :cfg-build-sys-label
                                                :width 240
                                                :style :field
                                                :key #'car
                                                :label #'cdr))
                  (dirty)))
              (draw-labeled-field :cfg-build-cmd "Build Cmd (opt.)" (st:draft-build-command draft)
                                  :placeholder "Overrides default build command"
                                  :on-change (lambda (v) (setf (st:draft-build-command draft) v) (dirty)))
              (draw-labeled-field :cfg-health-url "Health URL (opt.)" (st:draft-health-url draft)
                                  :placeholder "http://localhost:5000/"
                                  :on-change (lambda (v) (setf (st:draft-health-url draft) v) (dirty)))
              (draw-labeled-field :cfg-post-deploy "Post-Deploy Hook" (st:draft-post-deploy draft)
                                  :placeholder "Optional command run after health check"
                                  :on-change (lambda (v) (setf (st:draft-post-deploy draft) v) (dirty)))
              (bolt:divider :dash '(2 3))
              (bolt:column (:gap 4 :cross-align :stretch)
                (bolt:label "Apt Packages (one per line or space-separated)" :id :cfg-apt-label :color :dim-text)
                (bolt:on-change ((st:draft-apt-packages-text draft)
                                 (bolt:text-area (st:draft-apt-packages-text draft)
                                                 :id :cfg-apt-area
                                                 :labelled-by :cfg-apt-label
                                                 :rows 4
                                                 :width 520))
                  (dirty)))
              (bolt:column (:gap 4 :cross-align :stretch)
                (bolt:label "Env Files (local | remote | mode | optional)" :id :cfg-env-label :color :dim-text)
                (bolt:on-change ((st:draft-env-files-text draft)
                                 (bolt:text-area (st:draft-env-files-text draft)
                                                 :id :cfg-env-area
                                                 :labelled-by :cfg-env-label
                                                 :rows 4
                                                 :width 520
                                                 :placeholder "/local/path/cdn.env | /home/deploy/.config/app/cdn.env | 600"))
                  (dirty)))
              (bolt:column (:gap 4 :cross-align :stretch)
                (bolt:label "Systemd Timers (name | on-calendar | command)" :id :cfg-timers-label :color :dim-text)
                (bolt:on-change ((st:draft-timers-text draft)
                                 (bolt:text-area (st:draft-timers-text draft)
                                                 :id :cfg-timers-area
                                                 :labelled-by :cfg-timers-label
                                                 :rows 3
                                                 :width 520
                                                 :placeholder "clearsessions | daily | /home/deploy/.local/bin/app clearsessions"))
                  (dirty))))))))))

(defun draw-files-tab (state site)
  (multiple-value-bind (files err)
      (handler-case (values (tpl:render-all-files site) nil)
        (error (e) (values nil (princ-to-string e))))
    (if err
        (let ((danger (status-color :danger)))
          (bolt:panel (:id :files-error-panel :color :panel :all 14 :border-color :field-border :border-width 2)
            (bolt:paragraph err :id :files-error-text :color danger)))
        (let* ((idx (min (st:state-preview-file-index state) (max 0 (1- (length files)))))
               (entry (nth idx files)))
          (bolt:row (:gap 12 :cross-align :stretch :flex 1)
            (bolt:column (:gap 6 :cross-align :stretch :width 210)
              (bolt:label (format nil "Files (~d)" (length files)) :id :files-list-heading :color :dim-text)
              (multiple-value-bind (new-idx changed)
                  (bolt:list-box files idx
                                 :id :files-list
                                 :width 210
                                 :rows 16
                                 :flex 1
                                 :labelled-by :files-list-heading
                                 :label #'first)
                (when (and changed (integerp new-idx))
                  (setf (st:state-preview-file-index state) new-idx))))
            (bolt:column (:gap 8 :cross-align :stretch :flex 1)
              (bolt:row (:gap 10 :cross-align :center)
                (bolt:label (format nil "Target: ~a" (second entry))
                            :id :files-target-label
                            :font :code
                            :color :dim-text
                            :flex 1)
                (when (bolt:button "Write to Project" :id :files-bootstrap-btn :style :secondary
                                   :tooltip "Write generated deploy files into the local project directory"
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
    (let ((invalid (when (st:state-new-site-error state) (draft-invalid-fields draft))))
      (flet ((bad (field) (and (member field invalid) t)))
        (when (bolt:dialog (:id :new-site-dialog
                            :open (st:state-new-site-open-p state)
                            :title "Add New Site"
                            :width 580)
                (bolt:column (:gap 8 :cross-align :stretch)
                  (when (st:state-new-site-error state)
                    (bolt:paragraph (st:state-new-site-error state)
                                    :id :ns-error-text :color (status-color :danger)))
                  (draw-labeled-field :ns-id "App ID" (st:draft-id draft)
                                      :placeholder "my-app"
                                      :invalid (or (bad :id)
                                                   (and (st:state-new-site-error state)
                                                        (s:find-site (st:state-sites state)
                                                                     (u:trim (st:draft-id draft)))
                                                        t))
                                      :on-change (lambda (v) (setf (st:draft-id draft) v)))
                  (draw-labeled-field :ns-name "Display Name" (st:draft-name draft)
                                      :placeholder "My App"
                                      :on-change (lambda (v) (setf (st:draft-name draft) v)))
                  (bolt:row (:gap 12 :cross-align :center)
                    (bolt:sized (:width 150) (bolt:label "Project Dir" :id :ns-project-dir-label :color :dim-text))
                    (bolt:sync (st:draft-project-dir draft)
                      (bolt:text-field (st:draft-project-dir draft)
                                       :id :ns-project-dir
                                       :labelled-by :ns-project-dir-label
                                       :width 240
                                       :flex 1))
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
                                      :invalid (bad :branch)
                                      :on-change (lambda (v) (setf (st:draft-branch draft) v)))
                  (draw-labeled-field :ns-host "VPS Host / IP" (st:draft-host draft)
                                      :invalid (bad :host)
                                      :placeholder "203.0.113.10"
                                      :on-change (lambda (v) (setf (st:draft-host draft) v)))
                  (draw-labeled-field :ns-domain "Domain" (st:draft-domain draft)
                                      :invalid (bad :domain)
                                      :placeholder "example.com"
                                      :on-change (lambda (v) (setf (st:draft-domain draft) v)))
                  (draw-labeled-field :ns-port "App Port" (st:draft-port draft)
                                      :width 110 :align :center :flex 0
                                      :invalid (or (invalid-port-p (st:draft-port draft)) (bad :port))
                                      :on-change (lambda (v) (setf (st:draft-port draft) v)))
                  (bolt:row (:gap 12 :cross-align :center)
                    (bolt:sized (:width 150) (bolt:label "Build System" :id :ns-build-label :color :dim-text))
                    (bolt:sync (st:draft-build-system draft)
                      (bolt:dropdown +build-systems+ (st:draft-build-system draft)
                                     :id :ns-build-dropdown
                                     :labelled-by :ns-build-label
                                     :width 240
                                     :style :field
                                     :key #'car
                                     :label #'cdr)))
                  (bolt:row (:gap 12 :cross-align :center)
                    (bolt:sized (:width 150) (bolt:label "TLS Mode" :id :ns-tls-label :color :dim-text))
                    (bolt:sync (st:draft-tls-mode draft)
                      (bolt:dropdown +tls-modes+ (st:draft-tls-mode draft)
                                     :id :ns-tls-dropdown
                                     :labelled-by :ns-tls-label
                                     :width 240
                                     :style :field
                                     :key #'car
                                     :label #'cdr)))
                  (bolt:sync (st:draft-bootstrap-now-p draft)
                    (bolt:checkbox "Bootstrap project files now"
                                   (st:draft-bootstrap-now-p draft)
                                   :id :ns-bootstrap-check
                                   :style :tick))
                  (bolt:row (:gap 8 :main-align :end)
                    (when (bolt:button "Cancel" :id :ns-cancel-btn :style :secondary)
                      (setf (st:state-new-site-open-p state) nil))
                    (when (bolt:button "Create" :id :ns-create-btn :style :primary)
                      (create-site-from-dialog state)))))
          (setf (st:state-new-site-open-p state) nil)))))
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

(defun make-app (&key (initial-sites nil supplied-p) initial-state theme)
  "Create the Almighty Deploy desktop application function."
  (bolt:session-let ((state (or initial-state
                                (let* ((sites (if supplied-p initial-sites (s:load-registry)))
                                       (first-site (first sites))
                                       (st (st:make-app-state :sites sites :theme theme)))
                                  (when first-site
                                    (st:select-site st (s:site-id first-site)))
                                  st))))
    (lambda ()
      (when (st:any-job-running-p state)
        (bolt:ask-for-frame))
      (let ((site (st:selected-site state)))
        (bolt:with-theme ((active-theme-name (st:state-theme state)))
          (draw-app-menus state site)
          (bolt:column (:gap 0 :cross-align :stretch :flex 1)
            (draw-top-bar state site)
            (bolt:split (:id :main-split :size 250 :min 190 :flex 1)
              (draw-sidebar state)
              (bolt:padding (:all 16 :flex 1)
                (if site
                    (bolt:column (:gap 12 :cross-align :stretch :flex 1)
                      (bolt:sync (st:state-active-tab state)
                        (bolt:tabs +detail-tabs+ (st:state-active-tab state)
                                   :id :detail-tabs
                                   :key #'car
                                   :label #'cdr))
                      (case (st:state-active-tab state)
                        (:overview (draw-overview-tab state site))
                        (:logs (draw-logs-tab state site))
                        (:config (draw-config-tab state site))
                        (:files (draw-files-tab state site))))
                    (bolt:center (:flex 1)
                      (bolt:panel (:id :empty-workspace :all 24 :width 420)
                        (bolt:column (:gap 12 :cross-align :center)
                          (bolt:label "Welcome to Almighty Deploy" :id :empty-title :font :heading)
                          (bolt:paragraph "Add a site to bootstrap its deploy files, provision a fresh Ubuntu server, and stream live deploy logs over SSH."
                                          :id :empty-desc
                                          :color :dim-text)
                          (when (bolt:button "+ Add Your First Site" :id :empty-add-btn :style :primary)
                            (setf (st:state-new-site-draft state) (st:empty-draft)
                                  (st:state-new-site-error state) nil
                                  (st:state-new-site-open-p state) t)))))))))
          (draw-dialogs state))))))

(defun open-deploy-app (&key theme)
  "Open the Almighty Deploy window from SBCL or Sly."
  (bolt:open-app (if theme
                     (lambda () (make-app :theme theme))
                     'make-app)
                 :title "Almighty Deploy" :width 1120 :height 740))

(defun run-deploy-app (&key theme)
  "Run Almighty Deploy on the main thread (for terminal SBCL / standalone launch)."
  (bolt:run-app (if theme
                    (lambda () (make-app :theme theme))
                    'make-app)
                :title "Almighty Deploy" :width 1120 :height 740))
