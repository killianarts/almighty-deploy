(defpackage #:almighty-deploy/bootstrap
  (:use #:cl)
  (:local-nicknames (#:u #:almighty-deploy/util)
                    (#:s #:almighty-deploy/site)
                    (#:tpl #:almighty-deploy/templates))
  (:export #:bootstrap-project))

(in-package #:almighty-deploy/bootstrap)

(defun bootstrap-project (site &key (overwrite nil))
  "Write deployment config and templates into SITE's local project directory.
Creates deploy.sexp, deploy/Caddyfile, deploy/<id>.service, timer units, and
build.lisp (unless it already exists and OVERWRITE is NIL).
Returns (values written-paths skipped-paths)."
  (tpl:ensure-valid-site site)
  (unless (u:non-empty-string-p (s:site-project-dir site))
    (error "Cannot bootstrap project: project-dir is empty."))
  (let* ((root (uiop:ensure-directory-pathname (s:site-project-dir site)))
         (id (s:site-id site))
         (written '())
         (skipped '()))
    (ensure-directories-exist (merge-pathnames "deploy/" root))
    (flet ((write-one (relative content &key (force overwrite))
             (let ((path (merge-pathnames relative root)))
               (if (and (not force) (probe-file path))
                   (push (namestring path) skipped)
                   (progn
                     (u:write-text-file path content)
                     (push (namestring path) written))))))
      ;; Always keep deploy.sexp up to date when bootstrapping unless skipped
      (let ((config-path (s:project-config-path root)))
        (if (and (not overwrite) (probe-file config-path))
            (push (namestring config-path) skipped)
            (progn
              (s:save-project-config site)
              (push (namestring config-path) written))))
      (write-one "deploy/Caddyfile" (tpl:render-caddyfile site))
      (write-one (format nil "deploy/~a.service" id) (tpl:render-service-unit site))
      (dolist (pair (tpl:render-timer-units site))
        (write-one (format nil "deploy/~a" (car pair)) (cdr pair)))
      (write-one "build.lisp" (tpl:render-build-lisp site)))
    (values (nreverse written) (nreverse skipped))))
