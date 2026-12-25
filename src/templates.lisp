(defpackage #:almighty-deploy/templates
  (:use #:cl)
  (:local-nicknames (#:u #:almighty-deploy/util)
                    (#:s #:almighty-deploy/site))
  (:export #:ensure-valid-site
           #:render-build-lisp
           #:render-caddyfile
           #:render-service-unit
           #:render-timer-units
           #:render-apply-helper
           #:render-staging-forms
           #:render-provision-script
           #:render-clone-script
           #:render-deploy-script
           #:render-rollback-script
           #:render-status-script
           #:render-write-file-script
           #:render-all-files))

(in-package #:almighty-deploy/templates)

(defun ensure-valid-site (site)
  (multiple-value-bind (ok errors) (s:validate-site site)
    (unless ok
      (error "Invalid site configuration:~%~{  - ~a~^~%~}" errors))
    site))

(defun lisp-literal (value)
  "Serialize VALUE as a readable Common Lisp literal string."
  (with-standard-io-syntax
    (let ((*print-pretty* nil)
          (*print-readably* nil)
          (*package* (find-package :keyword)))
      (prin1-to-string value))))

(defun parse-octal-mode (mode)
  "Convert an integer mode or octal string (e.g. \"600\") to a fixnum."
  (cond ((integerp mode) mode)
        ((stringp mode) (parse-integer mode :radix 8))
        (t #o600)))

(defun remote-lisp-prelude ()
  "Zero-dependency Common Lisp helper prelude emitted at the top of remote scripts.
Uses only built-in SBCL, UIOP/ASDF, and SB-POSIX."
  (concatenate
   'string
"(handler-bind ((warning #'muffle-warning))
  (handler-case (require :uiop)
    (error () (require :asdf)))
  (require :sb-posix))

(defpackage #:almighty-remote
  (:use #:cl)
  (:export #:say #:fail #:shq #:trim-str #:run #:capture #:run-shell-string
           #:command-exists-p #:executable-file-p #:write-file-atomic
           #:copy-file-atomic #:with-deploy-lock #:wait-for-health
           #:remove-matching-files #:copy-authorized-keys))

(in-package #:almighty-remote)

(defun say (fmt &rest args)
  (apply #'format t fmt args)
  (terpri)
  (force-output))

(defun fail (fmt &rest args)
  (apply #'format *error-output* (concatenate 'string \"ERROR: \" fmt \"~%\") args)
  (force-output *error-output*)
  (uiop:quit 1))

(defun shq (string)
  (with-output-to-string (out)
    (write-char #\\' out)
    (loop :for ch :across (princ-to-string string)
          :do (if (char= ch #\\')
                  (write-string \"'\\\\''\" out)
                  (write-char ch out)))
    (write-char #\\' out)))

(defun trim-str (string)
  (if (null string)
      \"\"
      (string-trim '(#\\Space #\\Tab #\\Newline #\\Return) (princ-to-string string))))

(defun run (argv &key directory ignore-error-status input)
  (multiple-value-bind (out err code)
      (handler-case
          (uiop:run-program argv
                            :directory directory
                            :input input
                            :output *standard-output*
                            :error-output *standard-output*
                            :ignore-error-status t)
        (error (e)
          (if ignore-error-status
              (values nil nil 127)
              (fail \"Command ~s failed to start: ~a\" argv e))))
    (declare (ignore out err))
    (force-output *standard-output*)
    (when (and (not ignore-error-status) (not (zerop code)))
      (fail \"Command ~{~a~^ ~} exited with status ~d\" argv code))
    code))

(defun capture (argv &key directory)
  (handler-case
      (multiple-value-bind (out err code)
          (uiop:run-program argv
                            :directory directory
                            :output '(:string :stripped t)
                            :error-output nil
                            :ignore-error-status t)
        (declare (ignore err))
        (values (trim-str out) code))
    (error ()
      (values \"\" 127))))

(defun run-shell-string (cmd &key directory)
  (run (list \"sh\" \"-c\" cmd) :directory directory))

(defun command-exists-p (name)
  (zerop (nth-value 1 (capture (list \"which\" name)))))

(defun executable-file-p (path)
  (let ((probed (probe-file path)))
    (and probed
         (not (uiop:directory-pathname-p probed))
         (ignore-errors
           (logtest #o111 (sb-posix:stat-mode (sb-posix:stat (namestring probed))))))))

(defun parent-dir-of (path-string)
  (let ((pos (position #\\/ path-string :from-end t)))
    (cond ((null pos) nil)
          ((zerop pos) \"/\")
          (t (subseq path-string 0 pos)))))

(defun ensure-parent (path-string)
  (let ((dir (parent-dir-of path-string)))
    (when dir
      (ensure-directories-exist (uiop:ensure-directory-pathname dir)))))

(defun write-file-atomic (path content &key mode owner)
  (let* ((target (namestring path))
         (tmp (concatenate 'string target \".tmp\")))
    (ensure-parent target)
    (with-open-file (out tmp :direction :output
                             :if-exists :supersede
                             :if-does-not-exist :create
                             :external-format :utf-8)
      (write-string content out))
    (when mode
      (sb-posix:chmod tmp mode))
    (when owner
      (run (list \"chown\" owner tmp)))
    (sb-posix:rename tmp target)
    target))

(defun copy-file-atomic (src dst &key mode)
  (let* ((src-path (namestring src))
         (dst-path (namestring dst))
         (tmp (concatenate 'string dst-path \".tmp\"))
         (buf (make-array 65536 :element-type '(unsigned-byte 8))))
    (ensure-parent dst-path)
    (with-open-file (in src-path :direction :input :element-type '(unsigned-byte 8))
      (with-open-file (out tmp :direction :output
                               :if-exists :supersede
                               :if-does-not-exist :create
                               :element-type '(unsigned-byte 8))
        (loop :for count = (read-sequence buf in)
              :while (plusp count)
              :do (write-sequence buf out :end count))))
    (when mode
      (sb-posix:chmod tmp mode))
    (sb-posix:rename tmp dst-path)
    dst-path))

(defmacro with-deploy-lock ((lock-path) &body body)
  (let ((fd (gensym \"FD\")))
    `(let ((,fd (sb-posix:open ,lock-path
                               (logior sb-posix:o-creat sb-posix:o-rdwr)
                               #o644)))
       (unwind-protect
            (progn
              (handler-case
                  (sb-posix:lockf ,fd sb-posix:f-tlock 0)
                (sb-posix:syscall-error ()
                  (fail \"Another deploy is already running (~a).\" ,lock-path)))
              ,@body)
         (ignore-errors (sb-posix:close ,fd))))))

(defun wait-for-health (url &key (retries 60))
  (loop :for i :from 1 :to retries
        :do (when (zerop (nth-value 1 (capture (list \"curl\" \"-fs\" \"-o\" \"/dev/null\" url))))
              (return t))
            (sleep 1)
        :finally (return nil)))

(defun remove-matching-files (dir predicate)
  (let ((dir-path (uiop:ensure-directory-pathname dir)))
    (when (probe-file dir-path)
      (dolist (path (directory (merge-pathnames \"*.*\" dir-path)))
        (let ((name (file-namestring path)))
          (when (and name (funcall predicate name))
            (ignore-errors (delete-file path)))))
      (dolist (path (directory (merge-pathnames \"*\" dir-path)))
        (when (not (uiop:directory-pathname-p path))
          (let ((name (file-namestring path)))
            (when (and name (funcall predicate name))
              (ignore-errors (delete-file path)))))))))

(defun copy-authorized-keys (src-path dst-path)
  (let* ((existing (if (probe-file dst-path)
                       (uiop:read-file-lines dst-path)
                       '()))
         (incoming (if (probe-file src-path)
                       (uiop:read-file-lines src-path)
                       '()))
         (merged (copy-list existing)))
    (dolist (line incoming)
      (let ((trimmed (trim-str line)))
        (when (and (plusp (length trimmed))
                   (not (member trimmed merged :test #'string=)))
          (push trimmed merged))))
    (ensure-parent dst-path)
    (write-file-atomic dst-path
                       (with-output-to-string (out)
                         (dolist (line (nreverse merged))
                           (write-line line out)))
                       :mode #o600)))
"))

(defun render-build-lisp (site)
  (ensure-valid-site site)
  (format nil
"(require :asdf)

;; Limit ASDF's search for systems to this project's root.
(asdf:initialize-source-registry
 `(:source-registry
   (:tree ,(uiop:getcwd))
   :ignore-inherited-configuration))

(asdf:load-system ~s)

(asdf:make ~s)
"
          (s:site-id site)
          (s:site-id site)))

(defun render-caddyfile (site)
  (ensure-valid-site site)
  (let ((id (s:site-id site))
        (domain (s:site-domain site))
        (port (s:site-port site))
        (cf-p (eq (s:site-tls-mode site) :cloudflare-origin)))
    (with-output-to-string (out)
      (if cf-p
          (format out "~a, *.~a {~%" domain domain)
          (format out "~a, www.~a {~%" domain domain))
      (when cf-p
        (format out "~%        tls ~a ~a~%"
                (s:effective-origin-cert-remote site)
                (s:effective-origin-key-remote site)))
      (format out "~%        @not-apex not host ~a~%" domain)
      (format out "        redir @not-apex https://~a{uri} permanent~%~%" domain)
      (format out "        reverse_proxy localhost:~d {~%" port)
      (when cf-p
        (format out "                header_up X-Real-IP {http.request.header.CF-Connecting-IP}~%")
        (format out "                header_up X-Forwarded-For {http.request.header.CF-Connecting-IP}~%")
        (format out "                header_up X-Forwarded-Proto {scheme}~%")
        (format out "                header_up CF-Connecting-IP {http.request.header.CF-Connecting-IP}~%"))
      (format out "        }~%~%")
      (format out "        log {~%")
      (format out "                output file /var/log/caddy/~a.log~%" id)
      (format out "        }~%~%")
      (format out "        header {~%")
      (format out "                Strict-Transport-Security \"max-age=31536000;\"~%")
      (format out "                X-Content-Type-Options nosniff~%")
      (format out "                X-Frame-Options DENY~%")
      (format out "                Referrer-Policy strict-origin-when-cross-origin~%")
      (format out "        }~%")
      (format out "}~%"))))

(defun render-service-unit (site)
  (ensure-valid-site site)
  (let* ((id (s:site-id site))
         (user (s:site-app-user site))
         (bin-dir (s:effective-bin-dir site))
         (bin-path (format nil "~a/~a" bin-dir id))
         (desc (if (u:non-empty-string-p (s:site-name site))
                   (s:site-name site)
                   id)))
    (with-output-to-string (out)
      (format out "[Unit]~%")
      (format out "Description=~a~%" desc)
      (format out "After=network.target~%~%")
      (format out "[Service]~%")
      (format out "Type=simple~%")
      (format out "User=~a~%" user)
      (format out "WorkingDirectory=~a/~%" bin-dir)
      (dolist (spec (s:site-env-files site))
        (let ((remote (getf spec :remote))
              (optional (getf spec :optional)))
          (when (u:non-empty-string-p remote)
            (format out "EnvironmentFile=~a~a~%" (if optional "-" "") remote))))
      (format out "ExecStart=~a~%~%" bin-path)
      (format out "TimeoutStartSec=120~%")
      (format out "TimeoutStopSec=10~%")
      (format out "KillMode=process~%")
      (format out "KillSignal=SIGTERM~%~%")
      (format out "Restart=on-failure~%")
      (format out "RestartSec=5~%~%")
      (format out "[Install]~%")
      (format out "WantedBy=multi-user.target~%"))))

(defun render-timer-units (site)
  "Return an alist of (FILENAME . CONTENT) for every configured timer."
  (ensure-valid-site site)
  (let* ((id (s:site-id site))
         (user (s:site-app-user site))
         (bin-dir (s:effective-bin-dir site))
         (result '()))
    (dolist (timer (s:site-timers site))
      (let* ((tname (getf timer :name))
             (cmd (getf timer :command))
             (cal (getf timer :on-calendar))
             (unit-base (format nil "~a-~a" id tname))
             (service-content
               (with-output-to-string (out)
                 (format out "[Unit]~%")
                 (format out "Description=~a (~a)~%~%" id tname)
                 (format out "[Service]~%")
                 (format out "Type=oneshot~%")
                 (format out "User=~a~%" user)
                 (format out "WorkingDirectory=~a/~%" bin-dir)
                 (dolist (spec (s:site-env-files site))
                   (let ((remote (getf spec :remote))
                         (optional (getf spec :optional)))
                     (when (u:non-empty-string-p remote)
                       (format out "EnvironmentFile=~a~a~%" (if optional "-" "") remote))))
                 (format out "ExecStart=~a~%" cmd)))
             (timer-content
               (with-output-to-string (out)
                 (format out "[Unit]~%")
                 (format out "Description=Schedule ~a (~a)~%~%" id tname)
                 (format out "[Timer]~%")
                 (format out "OnCalendar=~a~%" cal)
                 (format out "Persistent=true~%~%")
                 (format out "[Install]~%")
                 (format out "WantedBy=timers.target~%"))))
        (push (cons (format nil "~a.service" unit-base) service-content) result)
        (push (cons (format nil "~a.timer" unit-base) timer-content) result)))
    (nreverse result)))

(defun render-apply-helper (site)
  "Return the root-owned Lisp helper script installed at /usr/local/sbin/almighty-apply-<id>."
  (ensure-valid-site site)
  (let* ((id (s:site-id site))
         (staging (s:effective-staging-dir site))
         (caddy-dest (format nil "/etc/caddy/sites/~a.caddy" id)))
    (with-output-to-string (out)
      (format out "#!/usr/bin/sbcl --script~%")
      (write-string (remote-lisp-prelude) out)
      (format out "
(let* ((id ~a)
       (staging ~a)
       (caddy-dest ~a)
       (unit-dir \"/etc/systemd/system\")
       (no-restart (member \"--no-restart\" uiop:*command-line-arguments* :test #'string=))
       (prefix (concatenate 'string id \"-\"))
       (main-unit (concatenate 'string id \".service\"))
       (staged-caddy (concatenate 'string staging \"/Caddyfile\")))
  (labels ((allowed-unit-p (name)
             (or (string= name main-unit)
                 (and (uiop:string-prefix-p prefix name)
                      (or (uiop:string-suffix-p name \".service\")
                          (uiop:string-suffix-p name \".timer\")))))
           (backup-if-exists (path)
             (when (probe-file path)
               (let ((backup (concatenate 'string path \".backup\")))
                 (copy-file-atomic path backup :mode #o644)
                 backup))))
    (when (probe-file staged-caddy)
      (say \"==> Validating Caddyfile\")
      (ensure-directories-exist #P\"/etc/caddy/sites/\")
      (ensure-directories-exist #P\"/var/log/caddy/\")
      (run '(\"chown\" \"caddy:caddy\" \"/var/log/caddy\") :ignore-error-status t)
      (let ((backup (backup-if-exists caddy-dest)))
        (copy-file-atomic staged-caddy caddy-dest :mode #o644)
        (unless (zerop (nth-value 1 (capture '(\"caddy\" \"validate\" \"--config\" \"/etc/caddy/Caddyfile\"))))
          (if backup
              (copy-file-atomic backup caddy-dest :mode #o644)
              (ignore-errors (delete-file caddy-dest)))
          (run '(\"caddy\" \"validate\" \"--config\" \"/etc/caddy/Caddyfile\") :ignore-error-status t)
          (fail \"Caddyfile validation failed; restored previous config.\")))
      (if (zerop (nth-value 1 (capture '(\"systemctl\" \"is-active\" \"--quiet\" \"caddy\"))))
          (run '(\"systemctl\" \"reload\" \"caddy\"))
          (run '(\"systemctl\" \"enable\" \"--now\" \"caddy\"))))
    (let ((units-changed nil)
          (timers-to-enable '())
          (staging-dir (uiop:ensure-directory-pathname staging)))
      (when (probe-file staging-dir)
        (dolist (path (directory (merge-pathnames \"*.*\" staging-dir)))
          (let ((base (file-namestring path)))
            (when (and base (allowed-unit-p base))
              (let ((dest (concatenate 'string unit-dir \"/\" base)))
                (backup-if-exists dest)
                (copy-file-atomic (namestring path) dest :mode #o644)
                (setf units-changed t)
                (when (uiop:string-suffix-p base \".timer\")
                  (push base timers-to-enable)))))))
      (when units-changed
        (say \"==> Reloading systemd daemon\")
        (run '(\"systemctl\" \"daemon-reload\"))
        (run (list \"systemctl\" \"enable\" main-unit) :ignore-error-status t)
        (dolist (timer (nreverse timers-to-enable))
          (run (list \"systemctl\" \"enable\" \"--now\" timer) :ignore-error-status t))))
    (unless no-restart
      (say \"==> Restarting ~~a\" main-unit)
      (run (list \"systemctl\" \"restart\" main-unit)))))
"
              (lisp-literal id)
              (lisp-literal staging)
              (lisp-literal caddy-dest)))))

(defun render-staging-forms (site)
  "Return Common Lisp forms writing rendered Caddyfile and systemd units into SITE's staging dir."
  (ensure-valid-site site)
  (let* ((id (s:site-id site))
         (staging (s:effective-staging-dir site))
         (timers (render-timer-units site)))
    (with-output-to-string (out)
      (format out "(let ((staging ~a))~%" (lisp-literal staging))
      (format out "  (ensure-directories-exist (uiop:ensure-directory-pathname staging))~%")
      (format out "  (remove-matching-files staging (lambda (name) (or (string= name \"Caddyfile\") (uiop:string-suffix-p name \".service\") (uiop:string-suffix-p name \".timer\"))))~%")
      (format out "  (write-file-atomic (concatenate 'string staging \"/Caddyfile\") ~a :mode #o644)~%"
              (lisp-literal (render-caddyfile site)))
      (format out "  (write-file-atomic (concatenate 'string staging \"/\" ~a \".service\") ~a :mode #o644)~%"
              (lisp-literal id)
              (lisp-literal (render-service-unit site)))
      (dolist (pair timers)
        (format out "  (write-file-atomic (concatenate 'string staging \"/\" ~a) ~a :mode #o644)~%"
                (lisp-literal (car pair))
                (lisp-literal (cdr pair))))
      (format out ")~%"))))

(defun render-provision-script (site)
  "Return an idempotent Common Lisp Ubuntu 22.04/24.04 provisioning script for SITE.
Assumes SBCL is already installed by the one-line bootstrap command."
  (ensure-valid-site site)
  (let* ((id (s:site-id site))
         (user (s:site-app-user site))
         (bin-dir (s:effective-bin-dir site))
         (staging (s:effective-staging-dir site))
         (helper-path (format nil "/usr/local/sbin/almighty-apply-~a" id))
         (sudoers-path (format nil "/etc/sudoers.d/almighty-deploy-~a" id))
         (packages (remove-duplicates
                    (append '("sbcl" "ufw" "ca-certificates" "gnupg"
                              "debian-keyring" "debian-archive-keyring"
                              "apt-transport-https")
                            (s:site-apt-packages site))
                    :test #'string=))
         (roswell-p (eq (s:site-build-system site) :roswell))
         (total-steps (if roswell-p 7 6))
         (step 0))
    (flet ((emit-step (out label)
             (incf step)
             (format out "  (say ~a)~%"
                     (lisp-literal (format nil "==> [~d/~d] ~a" step total-steps label)))))
      (with-output-to-string (out)
        (write-string (remote-lisp-prelude) out)
        (format out "
(let ((id ~a)
      (app-user ~a)
      (bin-dir ~a)
      (staging ~a)
      (ssh-port ~d)
      (packages '~a)
      (helper-path ~a)
      (sudoers-path ~a)
      (helper-source ~a)
      (sudoers-source ~a)
      (cf-origin-p ~a))
"
                (lisp-literal id)
                (lisp-literal user)
                (lisp-literal bin-dir)
                (lisp-literal staging)
                (s:site-ssh-port site)
                (lisp-literal packages)
                (lisp-literal helper-path)
                (lisp-literal sudoers-path)
                (lisp-literal (render-apply-helper site))
                (lisp-literal (format nil "~a ALL=(root) NOPASSWD: ~a, /bin/systemctl restart ~a.service~%"
                                       user helper-path id))
                (if (eq (s:site-tls-mode site) :cloudflare-origin) "t" "nil"))

        (emit-step out "Installing base packages and SBCL")
        (format out "  (run '(\"env\" \"DEBIAN_FRONTEND=noninteractive\" \"apt-get\" \"update\" \"-y\"))~%")
        (format out "  (run (append '(\"env\" \"DEBIAN_FRONTEND=noninteractive\" \"apt-get\" \"install\" \"-y\") packages))~%")

        (emit-step out "Installing Caddy from official apt repository")
        (format out "  (unless (command-exists-p \"caddy\")~%")
        (format out "    (ensure-directories-exist #P\"/usr/share/keyrings/\")~%")
        (format out "    (run-shell-string \"curl -1sLf 'https://dl.cloudsmith.io/public/caddy/stable/gpg.key' | gpg --dearmor --yes -o /usr/share/keyrings/caddy-stable-archive-keyring.gpg\")~%")
        (format out "    (run-shell-string \"curl -1sLf 'https://dl.cloudsmith.io/public/caddy/stable/debian.deb.txt' > /etc/apt/sources.list.d/caddy-stable.list\")~%")
        (format out "    (run '(\"env\" \"DEBIAN_FRONTEND=noninteractive\" \"apt-get\" \"update\" \"-y\"))~%")
        (format out "    (run '(\"env\" \"DEBIAN_FRONTEND=noninteractive\" \"apt-get\" \"install\" \"-y\" \"caddy\")))~%")

        (when roswell-p
          (emit-step out "Installing Roswell")
          (format out "  (unless (command-exists-p \"ros\")~%")
          (format out "    (run '(\"env\" \"DEBIAN_FRONTEND=noninteractive\" \"apt-get\" \"install\" \"-y\" \"autoconf\" \"automake\" \"libcurl4-openssl-dev\"))~%")
          (format out "    (let ((tmp-ros (trim-str (capture '(\"mktemp\" \"-d\")))))~%")
          (format out "      (unwind-protect~%")
          (format out "           (progn~%")
          (format out "             (run (list \"git\" \"clone\" \"-b\" \"release\" \"https://github.com/roswell/roswell.git\" tmp-ros))~%")
          (format out "             (run-shell-string \"sh bootstrap && ./configure && make && make install\" :directory (uiop:ensure-directory-pathname tmp-ros)))~%")
          (format out "        (ignore-errors (uiop:delete-directory-tree (uiop:ensure-directory-pathname tmp-ros) :validate t)))))~%"))

        (emit-step out (format nil "Creating user ~a and directories" user))
        (format out "  (unless (zerop (nth-value 1 (capture (list \"id\" app-user))))~%")
        (format out "    (run (list \"useradd\" \"-m\" \"-s\" \"/bin/bash\" app-user)))~%")
        (format out "  (let* ((app-home (format nil \"/home/~~a\" app-user))~%")
        (format out "         (ssh-dir (concatenate 'string app-home \"/.ssh\"))~%")
        (format out "         (dst-keys (concatenate 'string ssh-dir \"/authorized_keys\"))~%")
        (format out "         (login-home (or (uiop:getenv \"HOME\") \"\"))~%")
        (format out "         (src-keys (concatenate 'string login-home \"/.ssh/authorized_keys\")))~%")
        (format out "    (ensure-directories-exist (uiop:ensure-directory-pathname ssh-dir))~%")
        (format out "    (if (and (plusp (length login-home)) (not (string= login-home app-home)) (probe-file src-keys))~%")
        (format out "        (copy-authorized-keys src-keys dst-keys)~%")
        (format out "        (unless (probe-file dst-keys) (write-file-atomic dst-keys \"\" :mode #o600)))~%")
        (format out "    (sb-posix:chmod ssh-dir #o700)~%")
        (format out "    (sb-posix:chmod dst-keys #o600)~%")
        (format out "    (ensure-directories-exist (uiop:ensure-directory-pathname bin-dir))~%")
        (format out "    (ensure-directories-exist (uiop:ensure-directory-pathname (concatenate 'string app-home \"/src\")))~%")
        (format out "    (ensure-directories-exist (uiop:ensure-directory-pathname (format nil \"~~a/.config/~~a\" app-home id)))~%")
        (format out "    (ensure-directories-exist (uiop:ensure-directory-pathname staging))~%")
        (format out "    (run (list \"chown\" \"-R\" (format nil \"~~a:~~a\" app-user app-user) app-home)))~%")
        (format out "  (when cf-origin-p~%")
        (let* ((cert-dirs (remove-duplicates
                           (loop :for remote :in (list (s:effective-origin-cert-remote site)
                                                       (s:effective-origin-key-remote site))
                                 :for pos = (position #\/ remote :from-end t)
                                 :when (and pos (plusp pos))
                                   :collect (subseq remote 0 pos))
                           :test #'string=)))
          (format out "    (dolist (cert-dir '~a)~%" (lisp-literal cert-dirs))
          (format out "      (ensure-directories-exist (uiop:ensure-directory-pathname cert-dir))~%")
          (format out "      (run (list \"chown\" \"caddy:caddy\" cert-dir))))~%"))

        (emit-step out "Configuring UFW firewall")
        (format out "  (run (list \"ufw\" \"allow\" (format nil \"~~d/tcp\" ssh-port)))~%")
        (format out "  (run '(\"ufw\" \"allow\" \"80/tcp\"))~%")
        (format out "  (run '(\"ufw\" \"allow\" \"443/tcp\"))~%")
        (format out "  (run '(\"ufw\" \"--force\" \"enable\"))~%")

        (emit-step out "Preparing Caddy sites directory and root apply helper")
        (format out "  (ensure-directories-exist #P\"/etc/caddy/sites/\")~%")
        (format out "  (ensure-directories-exist #P\"/var/log/caddy/\")~%")
        (format out "  (run '(\"chown\" \"caddy:caddy\" \"/var/log/caddy\") :ignore-error-status t)~%")
        (format out "  (let ((main-caddy \"/etc/caddy/Caddyfile\"))~%")
        (format out "    (when (or (not (probe-file main-caddy))~%")
        (format out "              (not (search \"/etc/caddy/sites/*.caddy\" (uiop:read-file-string main-caddy))))~%")
        (format out "      (write-file-atomic main-caddy (format nil \"import /etc/caddy/sites/*.caddy~~%\") :mode #o644)))~%")
        (format out "  (write-file-atomic helper-path helper-source :mode #o755 :owner \"root:root\")~%")
        (format out "  (write-file-atomic sudoers-path sudoers-source :mode #o440 :owner \"root:root\")~%")
        (format out "  (run (list \"visudo\" \"-cf\" sudoers-path))~%")

        (emit-step out "Staging Caddyfile and systemd units")
        (write-string (render-staging-forms site) out)
        (format out "  (run (list \"chown\" \"-R\" (format nil \"~~a:~~a\" app-user app-user) staging))~%")
        (format out "  (if (executable-file-p (format nil \"~~a/~~a\" bin-dir id))~%")
        (format out "      (run (list helper-path))~%")
        (format out "      (progn~%")
        (format out "        (run (list helper-path \"--no-restart\"))~%")
        (format out "        (say \"==> App binary not built yet. Sync env files (if any), then click Deploy.\")))~%")
        (format out "  (say \"==> PROVISION OK\"))~%")))))

(defun render-clone-script (site)
  "Return a Common Lisp script run as APP-USER (with SSH agent forwarding) to clone the repo."
  (ensure-valid-site site)
  (let ((repo (s:site-repo site))
        (branch (s:site-branch site))
        (deploy-dir (s:effective-deploy-dir site)))
    (with-output-to-string (out)
      (write-string (remote-lisp-prelude) out)
      (format out "
(let ((repo ~a)
      (branch ~a)
      (deploy-dir ~a))
  (cond ((zerop (length (trim-str repo)))
         (say \"==> No repo URL configured; skipping clone.\"))
        ((probe-file (concatenate 'string deploy-dir \"/.git\"))
         (say \"==> Repository already present at ~~a\" deploy-dir))
        (t
         (let ((parent (let ((pos (position #\\/ deploy-dir :from-end t)))
                         (when (and pos (plusp pos)) (subseq deploy-dir 0 pos)))))
           (when parent
             (ensure-directories-exist (uiop:ensure-directory-pathname parent))))
         (say \"==> Cloning ~~a (branch ~~a) into ~~a\" repo branch deploy-dir)
         (run (list \"env\" \"GIT_SSH_COMMAND=ssh -o StrictHostKeyChecking=accept-new\"
                    \"git\" \"clone\" \"--branch\" branch repo deploy-dir))
         (say \"==> CLONE OK\"))))
"
              (lisp-literal repo)
              (lisp-literal branch)
              (lisp-literal deploy-dir)))))

(defun render-deploy-script (site &key (include-staging t))
  "Return the remote Common Lisp deploy script run as APP-USER."
  (ensure-valid-site site)
  (let* ((id (s:site-id site))
         (deploy-dir (s:effective-deploy-dir site))
         (bin-dir (s:effective-bin-dir site))
         (helper-path (format nil "/usr/local/sbin/almighty-apply-~a" id))
         (branch (s:site-branch site))
         (default-sbcl-p (and (eq (s:site-build-system site) :sbcl)
                              (not (u:non-empty-string-p (s:site-build-command site)))))
         (build-cmd (s:effective-build-command site))
         (health-url (s:effective-health-url site))
         (post-deploy (u:trim (s:site-post-deploy site))))
    (with-output-to-string (out)
      (write-string (remote-lisp-prelude) out)
      (format out "
(let* ((id ~a)
       (deploy-dir ~a)
       (bin-dir ~a)
       (branch ~a)
       (health-url ~a)
       (helper ~a)
       (lock-path (format nil \"/tmp/almighty-deploy-~~a.lock\" id))
       (bin-path (format nil \"~~a/~~a\" bin-dir id))
       (backup-path (format nil \"~~a/~~a.backup\" bin-dir id))
       (built-path (format nil \"~~a/~~a\" deploy-dir id))
       (unit-name (format nil \"~~a.service\" id))
       (post-deploy ~a))
  (with-deploy-lock (lock-path)
"
              (lisp-literal id)
              (lisp-literal deploy-dir)
              (lisp-literal bin-dir)
              (lisp-literal branch)
              (lisp-literal health-url)
              (lisp-literal helper-path)
              (lisp-literal post-deploy))
      (when include-staging
        (format out "    (say \"==> Staging Caddyfile and systemd units\")~%")
        (write-string (render-staging-forms site) out))
      (format out "    (unless (probe-file (concatenate 'string deploy-dir \"/.git\"))~%")
      (format out "      (fail \"Repository not found at ~~a. Run Provision first.\" deploy-dir))~%")
      (format out "    (let* ((dir-path (uiop:ensure-directory-pathname deploy-dir))~%")
      (format out "           (old-sha (multiple-value-bind (sha code) (capture '(\"git\" \"rev-parse\" \"--short\" \"HEAD\") :directory dir-path)~%")
      (format out "                      (if (and (zerop code) (plusp (length sha))) sha \"none\"))))~%")
      (format out "      (say \"==> Fetching origin/~~a (current: ~~a)\" branch old-sha)~%")
      (format out "      (run '(\"env\" \"GIT_SSH_COMMAND=ssh -o StrictHostKeyChecking=accept-new\" \"git\" \"fetch\" \"origin\") :directory dir-path)~%")
      (format out "      (run (list \"git\" \"checkout\" branch) :directory dir-path)~%")
      (format out "      (run (list \"git\" \"reset\" \"--hard\" (concatenate 'string \"origin/\" branch)) :directory dir-path)~%")
      (format out "      (let ((new-sha (capture '(\"git\" \"rev-parse\" \"--short\" \"HEAD\") :directory dir-path)))~%")
      (format out "        (say \"==> Deploying commit ~~a\" new-sha)~%")
      (format out "        (when (and (not (string= old-sha \"none\")) (not (string= old-sha new-sha)))~%")
      (format out "          (run (list \"git\" \"log\" \"--oneline\" \"-n\" \"20\" (format nil \"~~a..~~a\" old-sha new-sha))~%")
      (format out "               :directory dir-path :ignore-error-status t))~%")
      (format out "        (say \"==> Building (~~a)\" id)~%")
      (if default-sbcl-p
          (format out "        (run '(\"sbcl\" \"--non-interactive\" \"--load\" \"build.lisp\") :directory dir-path)~%")
          (format out "        (run-shell-string ~a :directory dir-path)~%" (lisp-literal build-cmd)))
      (format out "        (unless (executable-file-p built-path)~%")
      (format out "          (fail \"Expected executable binary at ~~a after build.\" built-path))~%")
      (format out "        (ensure-directories-exist (uiop:ensure-directory-pathname bin-dir))~%")
      (format out "        (let ((had-backup nil))~%")
      (format out "          (when (probe-file bin-path)~%")
      (format out "            (say \"==> Backing up current binary to ~~a\" backup-path)~%")
      (format out "            (copy-file-atomic bin-path backup-path :mode #o755)~%")
      (format out "            (setf had-backup t))~%")
      (format out "          (say \"==> Swapping binary atomically\")~%")
      (format out "          (copy-file-atomic built-path bin-path :mode #o755)~%")
      (format out "          (say \"==> Applying config and restarting service\")~%")
      (format out "          (run (list \"sudo\" helper))~%")
      (format out "          (say \"==> Checking health: ~~a\" health-url)~%")
      (format out "          (unless (wait-for-health health-url :retries 60)~%")
      (format out "            (when (and had-backup (probe-file backup-path))~%")
      (format out "              (say \"==> ROLLBACK: Restoring previous binary\")~%")
      (format out "              (copy-file-atomic backup-path bin-path :mode #o755)~%")
      (format out "              (run (list \"sudo\" \"/bin/systemctl\" \"restart\" unit-name) :ignore-error-status t))~%")
      (format out "            (run (list \"journalctl\" \"-u\" unit-name \"-n\" \"40\" \"--no-pager\") :ignore-error-status t)~%")
      (format out "            (fail \"Health check failed at ~~a\" health-url))~%")
      (format out "          (when (plusp (length post-deploy))~%")
      (format out "            (say \"==> Running post-deploy hook\")~%")
      (format out "            (run-shell-string post-deploy :directory dir-path))~%")
      (format out "          (say \"==> DEPLOY OK (~~a)\" new-sha))))))~%"))))

(defun render-rollback-script (site)
  "Return the remote Common Lisp rollback script restoring <bin-dir>/<id>.backup."
  (ensure-valid-site site)
  (let* ((id (s:site-id site))
         (bin-dir (s:effective-bin-dir site))
         (health-url (s:effective-health-url site))
         (post-deploy (u:trim (s:site-post-deploy site))))
    (with-output-to-string (out)
      (write-string (remote-lisp-prelude) out)
      (format out "
(let* ((id ~a)
       (bin-dir ~a)
       (health-url ~a)
       (post-deploy ~a)
       (bin-path (format nil \"~~a/~~a\" bin-dir id))
       (backup-path (format nil \"~~a/~~a.backup\" bin-dir id))
       (unit-name (format nil \"~~a.service\" id)))
  (unless (probe-file backup-path)
    (fail \"No backup binary found at ~~a\" backup-path))
  (say \"==> ROLLBACK: Restoring ~~a\" backup-path)
  (copy-file-atomic backup-path bin-path :mode #o755)
  (say \"==> Restarting ~~a\" unit-name)
  (run (list \"sudo\" \"/bin/systemctl\" \"restart\" unit-name))
  (say \"==> Checking health: ~~a\" health-url)
  (unless (wait-for-health health-url :retries 60)
    (run (list \"journalctl\" \"-u\" unit-name \"-n\" \"40\" \"--no-pager\") :ignore-error-status t)
    (fail \"Rollback health check failed at ~~a\" health-url))
  (when (plusp (length post-deploy))
    (say \"==> Running post-deploy hook\")
    (run-shell-string post-deploy))
  (say \"==> ROLLBACK OK\"))
"
              (lisp-literal id)
              (lisp-literal bin-dir)
              (lisp-literal health-url)
              (lisp-literal post-deploy)))))

(defun render-status-script (site)
  "Return a fast read-only Common Lisp script emitting a STATUS-SEXP plist line."
  (ensure-valid-site site)
  (let ((id (s:site-id site))
        (deploy-dir (s:effective-deploy-dir site))
        (health-url (s:effective-health-url site)))
    (with-output-to-string (out)
      (write-string (remote-lisp-prelude) out)
      (format out "
(let* ((id ~a)
       (deploy-dir ~a)
       (health-url ~a)
       (unit-name (format nil \"~~a.service\" id))
       (active-state (let ((s (capture (list \"systemctl\" \"is-active\" unit-name))))
                       (if (plusp (length s)) s \"unknown\")))
       (sub-state (let ((s (capture (list \"systemctl\" \"show\" \"-p\" \"SubState\" \"--value\" unit-name))))
                    (if (plusp (length s)) s \"unknown\")))
       (main-pid (let ((s (capture (list \"systemctl\" \"show\" \"-p\" \"MainPID\" \"--value\" unit-name))))
                   (if (plusp (length s)) s \"0\")))
       (has-git (probe-file (concatenate 'string deploy-dir \"/.git\")))
       (git-sha (if has-git
                    (let ((s (capture (list \"git\" \"-C\" deploy-dir \"rev-parse\" \"--short\" \"HEAD\"))))
                      (if (plusp (length s)) s \"unknown\"))
                    \"none\"))
       (git-subject (if has-git
                        (let ((s (capture (list \"git\" \"-C\" deploy-dir \"log\" \"-1\" \"--format=%s\"))))
                          (if (plusp (length s)) s \"unknown\"))
                        \"not cloned\"))
       (health-code (let ((s (capture (list \"curl\" \"-s\" \"-o\" \"/dev/null\" \"-w\" \"%{http_code}\" \"--max-time\" \"5\" health-url))))
                      (if (plusp (length s)) s \"000\")))
       (disk-free (let* ((out (capture '(\"df\" \"-h\" \"/\")))
                         (lines (uiop:split-string out :separator '(#\\Newline)))
                         (row (second lines))
                         (cols (when row (remove \"\" (uiop:split-string row :separator '(#\\Space #\\Tab)) :test #'string=))))
                    (or (fourth cols) \"unknown\"))))
  (with-standard-io-syntax
    (let ((*print-pretty* nil)
          (*print-readably* nil)
          (*package* (find-package :keyword)))
      (format t \"STATUS-SEXP: ~~s~~%\"
              (list :active-state active-state
                    :sub-state sub-state
                    :main-pid main-pid
                    :git-sha git-sha
                    :git-subject git-subject
                    :health-code health-code
                    :disk-free disk-free))
      (force-output))))
"
              (lisp-literal id)
              (lisp-literal deploy-dir)
              (lisp-literal health-url)))))

(defun render-write-file-script (remote-path content mode &key owner)
  "Return a small Common Lisp script that atomically writes CONTENT to REMOTE-PATH.
Never logs CONTENT."
  (let ((mode-int (parse-octal-mode mode)))
    (with-output-to-string (out)
      (write-string (remote-lisp-prelude) out)
      (format out "
(progn
  (write-file-atomic ~a ~a :mode #o~o :owner ~a)
  (say \"Synced ~~a (mode ~o)\" ~a))
"
              (lisp-literal remote-path)
              (lisp-literal content)
              mode-int
              (lisp-literal owner)
              mode-int
              (lisp-literal remote-path)))))

(defun render-all-files (site)
  "Return a list of (LABEL FILENAME CONTENT) triples for preview and bootstrap."
  (ensure-valid-site site)
  (let* ((id (s:site-id site))
         (files (list (list "Caddyfile" "deploy/Caddyfile" (render-caddyfile site))
                      (list "systemd .service"
                            (format nil "deploy/~a.service" id)
                            (render-service-unit site))
                      (list "build.lisp" "build.lisp" (render-build-lisp site))
                      (list "provision.lisp" "deploy/provision.lisp" (render-provision-script site))
                      (list "deploy.lisp" "deploy/deploy.lisp" (render-deploy-script site))
                      (list "rollback.lisp" "deploy/rollback.lisp" (render-rollback-script site))
                      (list (format nil "apply-~a.lisp" id)
                            (format nil "/usr/local/sbin/almighty-apply-~a" id)
                            (render-apply-helper site)))))
    (append files
            (loop :for (filename . content) :in (render-timer-units site)
                  :collect (list filename (format nil "deploy/~a" filename) content)))))
