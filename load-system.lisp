(require :asdf)

;; Limit ASDF's search to this project's root, with optional untracked local
;; overrides in `dev-sources.lisp`.
(let* ((root (uiop:pathname-directory-pathname (or *load-truename* (uiop:getcwd))))
       (dev-sources (probe-file (merge-pathnames "dev-sources.lisp" root))))
  (asdf:initialize-source-registry
   `(:source-registry
     ,@(when dev-sources
         (uiop:read-file-forms dev-sources))
     (:tree ,root)
     :ignore-inherited-configuration)))

(asdf:load-system "almighty-deploy")
