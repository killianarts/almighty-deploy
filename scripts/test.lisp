(require :asdf)

(let* ((root (merge-pathnames "../" (uiop:pathname-directory-pathname *load-truename*)))
       (dev-sources (probe-file (merge-pathnames "dev-sources.lisp" root))))
  (asdf:initialize-source-registry
   `(:source-registry
     ,@(when dev-sources
         (uiop:read-file-forms dev-sources))
     (:tree ,root)
     :ignore-inherited-configuration)))

;; Loaded here rather than in almighty-deploy.asd's :depends-on because `vend`
;; only maps slash-named secondary systems via a hardcoded parent table.
(asdf:load-system "almighty-bolt/test-support")
(asdf:load-system "almighty-deploy/tests")
(asdf:test-system "almighty-deploy")
