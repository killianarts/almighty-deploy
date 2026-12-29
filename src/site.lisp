(defpackage #:almighty-deploy/site
  (:use #:cl)
  (:local-nicknames (#:u #:almighty-deploy/util))
  (:export #:*config-dir*
           #:*default-apt-packages*
           #:registry-path
           #:site-logs-dir
           #:site
           #:make-site
           #:copy-site
           #:site-id
           #:site-name
           #:site-project-dir
           #:site-repo
           #:site-branch
           #:site-host
           #:site-provision-user
           #:site-app-user
           #:site-ssh-port
           #:site-ssh-key
           #:site-domain
           #:site-port
           #:site-tls-mode
           #:site-origin-cert-path
           #:site-origin-key-path
           #:site-origin-cert-remote-path
           #:site-origin-key-remote-path
           #:site-build-system
           #:site-build-command
           #:site-apt-packages
           #:site-health-url
           #:site-env-files
           #:site-post-deploy
           #:site-timers
           #:effective-deploy-dir
           #:effective-bin-dir
           #:effective-staging-dir
           #:effective-build-command
           #:effective-health-url
           #:effective-origin-cert-remote
           #:effective-origin-key-remote
           #:validate-site
           #:site->plist
           #:plist->site
           #:load-registry
           #:save-registry
           #:upsert-site
           #:remove-site
           #:find-site
           #:project-config-path
           #:load-project-config
           #:save-project-config))

(in-package #:almighty-deploy/site)

(defparameter *config-dir*
  (merge-pathnames ".config/almighty-deploy/" (user-homedir-pathname))
  "Directory storing sites.sexp and saved deploy logs. Tests may rebind this.")

(defparameter *default-apt-packages*
  '("build-essential" "git" "curl" "libev-dev" "libsqlite3-dev" "libssl-dev" "zlib1g-dev")
  "Default Ubuntu packages installed during server provisioning.")

(defun registry-path ()
  (merge-pathnames "sites.sexp" (uiop:ensure-directory-pathname *config-dir*)))

(defun site-logs-dir (site-id)
  (merge-pathnames (format nil "logs/~a/" site-id)
                   (uiop:ensure-directory-pathname *config-dir*)))

(defstruct (site (:constructor make-site))
  (id "" :type string)
  (name "" :type string)
  (project-dir "" :type string)
  (repo "" :type string)
  (branch "master" :type string)
  (host "" :type string)
  (provision-user "root" :type string)
  (app-user "deploy" :type string)
  (ssh-port 22 :type integer)
  (ssh-key "" :type string)
  (domain "" :type string)
  (port 5000 :type integer)
  (tls-mode :letsencrypt :type keyword)
  (origin-cert-path "" :type string)
  (origin-key-path "" :type string)
  (origin-cert-remote-path "" :type string)
  (origin-key-remote-path "" :type string)
  (build-system :sbcl :type keyword)
  (build-command "" :type string)
  (apt-packages (copy-list *default-apt-packages*) :type list)
  (health-url "" :type string)
  (env-files '() :type list)
  (post-deploy "" :type string)
  (timers '() :type list))

(defun effective-deploy-dir (site)
  (format nil "/home/~a/src/~a" (site-app-user site) (site-id site)))

(defun effective-bin-dir (site)
  (format nil "/home/~a/.local/bin" (site-app-user site)))

(defun effective-staging-dir (site)
  (format nil "/home/~a/.cache/almighty-deploy/~a/staging"
          (site-app-user site) (site-id site)))

(defun effective-build-command (site)
  (if (u:non-empty-string-p (site-build-command site))
      (u:trim (site-build-command site))
      (case (site-build-system site)
        (:roswell (format nil "vend get && ros build ~a.ros" (site-id site)))
        (otherwise "sbcl --non-interactive --load build.lisp"))))

(defun effective-health-url (site)
  (if (u:non-empty-string-p (site-health-url site))
      (u:trim (site-health-url site))
      (format nil "http://localhost:~d/" (site-port site))))

(defun effective-origin-cert-remote (site)
  (if (u:non-empty-string-p (site-origin-cert-remote-path site))
      (u:trim (site-origin-cert-remote-path site))
      (format nil "/etc/caddy/~a/origin-cert.pem" (site-id site))))

(defun effective-origin-key-remote (site)
  (if (u:non-empty-string-p (site-origin-key-remote-path site))
      (u:trim (site-origin-key-remote-path site))
      (format nil "/etc/caddy/~a/origin-key.pem" (site-id site))))

(defun validate-site (site)
  "Validate SITE fields. Returns (values ok-p errors-list invalid-fields), where
INVALID-FIELDS holds a keyword naming each field that has an error."
  (let ((errors '())
        (fields '()))
    (flet ((err (field fmt &rest args)
             (pushnew field fields)
             (push (apply #'format nil fmt args) errors)))
      (unless (u:validate-identifier (site-id site))
        (err :id "App ID must match ^[a-z0-9][a-z0-9-]*$ (got ~s)." (site-id site)))
      (unless (u:validate-unix-user (site-app-user site))
        (err :app-user "App user must be a valid Linux username (got ~s)." (site-app-user site)))
      (unless (u:validate-unix-user (site-provision-user site))
        (err :provision-user "Provision user must be a valid Linux username (got ~s)." (site-provision-user site)))
      (unless (u:validate-port (site-ssh-port site))
        (err :ssh-port "SSH port must be between 1 and 65535 (got ~s)." (site-ssh-port site)))
      (unless (u:validate-port (site-port site))
        (err :port "App port must be between 1 and 65535 (got ~s)." (site-port site)))
      (unless (u:validate-domain (site-domain site))
        (err :domain "Domain must be a valid hostname (got ~s)." (site-domain site)))
      (when (and (u:non-empty-string-p (site-host site))
                 (not (u:validate-domain (site-host site))))
        (err :host "Host must be a valid hostname or IPv4 address (got ~s)." (site-host site)))
      (unless (u:non-empty-string-p (site-branch site))
        (err :branch "Branch cannot be empty."))
      (when (loop :for ch :across (site-branch site)
                  :thereis (member ch '(#\Space #\Tab #\Newline #\Return #\; #\& #\| #\` #\$)))
        (err :branch "Branch contains unsafe characters: ~s." (site-branch site)))
      (unless (member (site-tls-mode site) '(:letsencrypt :cloudflare-origin))
        (err :tls-mode "TLS mode must be :letsencrypt or :cloudflare-origin (got ~s)." (site-tls-mode site)))
      (unless (member (site-build-system site) '(:sbcl :roswell))
        (err :build-system "Build system must be :sbcl or :roswell (got ~s)." (site-build-system site)))
      (when (and (u:non-empty-string-p (site-ssh-key site))
                 (not (u:validate-safe-path (site-ssh-key site))))
        (err :ssh-key "SSH key path is invalid: ~s." (site-ssh-key site)))
      (loop :for (field label path)
              :in (list (list :origin-cert-remote-path "Remote origin cert path"
                              (site-origin-cert-remote-path site))
                        (list :origin-key-remote-path "Remote origin key path"
                              (site-origin-key-remote-path site)))
            :for remote = (u:trim path)
            :when (plusp (length remote))
              :do (unless (and (u:validate-safe-path remote)
                               (char= (char remote 0) #\/))
                    (err field "~a must be an absolute safe path (got ~s)." label remote)))
      (dolist (spec (site-env-files site))
        (let ((remote (getf spec :remote))
              (mode (or (getf spec :mode) "600")))
          (unless (and (u:validate-safe-path remote)
                       (plusp (length remote))
                       (char= (char remote 0) #\/))
            (err :env-files "Env remote path must be an absolute safe path (got ~s)." remote))
          (unless (and (stringp mode)
                       (<= 3 (length mode) 4)
                       (loop :for ch :across mode
                             :always (and (char>= ch #\0) (char<= ch #\7))))
            (err :env-files "Env file mode must be octal digits (got ~s)." mode))))
      (dolist (timer (site-timers site))
        (let ((tname (getf timer :name))
              (cmd (getf timer :command))
              (cal (getf timer :on-calendar)))
          (unless (u:validate-identifier tname)
            (err :timers "Timer name must match ^[a-z0-9][a-z0-9-]*$ (got ~s)." tname))
          (unless (u:non-empty-string-p cmd)
            (err :timers "Timer ~s command cannot be empty." tname))
          (unless (u:non-empty-string-p cal)
            (err :timers "Timer ~s OnCalendar cannot be empty." tname)))))
    (values (null errors) (nreverse errors) fields)))

(defun site->plist (site)
  (list :id (site-id site)
        :name (site-name site)
        :project-dir (site-project-dir site)
        :repo (site-repo site)
        :branch (site-branch site)
        :host (site-host site)
        :provision-user (site-provision-user site)
        :app-user (site-app-user site)
        :ssh-port (site-ssh-port site)
        :ssh-key (site-ssh-key site)
        :domain (site-domain site)
        :port (site-port site)
        :tls-mode (site-tls-mode site)
        :origin-cert-path (site-origin-cert-path site)
        :origin-key-path (site-origin-key-path site)
        :origin-cert-remote-path (site-origin-cert-remote-path site)
        :origin-key-remote-path (site-origin-key-remote-path site)
        :build-system (site-build-system site)
        :build-command (site-build-command site)
        :apt-packages (copy-list (site-apt-packages site))
        :health-url (site-health-url site)
        :env-files (mapcar #'copy-list (site-env-files site))
        :post-deploy (site-post-deploy site)
        :timers (mapcar #'copy-list (site-timers site))))

(defun plist->site (plist)
  (make-site
   :id (or (getf plist :id) "")
   :name (or (getf plist :name) "")
   :project-dir (or (getf plist :project-dir) "")
   :repo (or (getf plist :repo) "")
   :branch (or (getf plist :branch) "master")
   :host (or (getf plist :host) "")
   :provision-user (or (getf plist :provision-user) "root")
   :app-user (or (getf plist :app-user) "deploy")
   :ssh-port (or (getf plist :ssh-port) 22)
   :ssh-key (or (getf plist :ssh-key) "")
   :domain (or (getf plist :domain) "")
   :port (or (getf plist :port) 5000)
   :tls-mode (or (getf plist :tls-mode) :letsencrypt)
   :origin-cert-path (or (getf plist :origin-cert-path) "")
   :origin-key-path (or (getf plist :origin-key-path) "")
   :origin-cert-remote-path (or (getf plist :origin-cert-remote-path) "")
   :origin-key-remote-path (or (getf plist :origin-key-remote-path) "")
   :build-system (or (getf plist :build-system) :sbcl)
   :build-command (or (getf plist :build-command) "")
   :apt-packages (if (listp (getf plist :apt-packages))
                     (copy-list (getf plist :apt-packages))
                     (copy-list *default-apt-packages*))
   :health-url (or (getf plist :health-url) "")
   :env-files (mapcar #'copy-list (getf plist :env-files))
   :post-deploy (or (getf plist :post-deploy) "")
   :timers (mapcar #'copy-list (getf plist :timers))))

(defun load-registry ()
  "Load all sites from (registry-path), returning a list of SITE structs."
  (let ((data (u:read-sexp-file (registry-path))))
    (if (listp data)
        (mapcar #'plist->site data)
        '())))

(defun save-registry (sites)
  "Persist SITES to (registry-path)."
  (u:write-sexp-file (registry-path) (mapcar #'site->plist sites))
  sites)

(defun find-site (sites id)
  (find id sites :key #'site-id :test #'string=))

(defun upsert-site (sites site)
  "Replace the site with the same ID or append SITE to a fresh list."
  (let ((found nil))
    (let ((next (loop :for existing :in sites
                      :collect (if (string= (site-id existing) (site-id site))
                                   (progn (setf found t) site)
                                   existing))))
      (if found
          next
          (append next (list site))))))

(defun remove-site (sites id)
  (remove id sites :key #'site-id :test #'string=))

(defun project-config-path (project-dir)
  (merge-pathnames "deploy.sexp" (uiop:ensure-directory-pathname project-dir)))

(defun load-project-config (project-dir)
  "Load deploy.sexp from PROJECT-DIR as a SITE struct, or NIL if missing."
  (let ((data (u:read-sexp-file (project-config-path project-dir))))
    (when (listp data)
      (let ((site (plist->site data)))
        (unless (u:non-empty-string-p (site-project-dir site))
          (setf (site-project-dir site) (namestring (uiop:ensure-directory-pathname project-dir))))
        site))))

(defun save-project-config (site)
  "Write SITE to <project-dir>/deploy.sexp."
  (unless (u:non-empty-string-p (site-project-dir site))
    (error "Cannot save deploy.sexp: project-dir is empty."))
  (let ((path (project-config-path (site-project-dir site))))
    (u:write-sexp-file path (site->plist site))
    path))
