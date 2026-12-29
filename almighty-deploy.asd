#-sbcl
(error "almighty-deploy runs on SBCL only, and this is ~a." (lisp-implementation-type))

(defsystem "almighty-deploy/core"
  :version "0.1.0"
  :description "Zero-dependency Common Lisp deployment and Ubuntu provisioning core using SSH streaming"
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :license "MIT"
  :pathname "src"
  :serial t
  :depends-on ()
  :components ((:file "util")
               (:file "site")
               (:file "templates")
               (:file "bootstrap")
               (:file "runner")))

(defsystem "almighty-deploy"
  :version "0.1.0"
  :description "Desktop deployment and provisioning tool built with almighty-bolt"
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :license "MIT"
  :pathname "src"
  :serial t
  :depends-on ("almighty-deploy/core" "almighty-bolt" "almighty-bolt-almighty")
  :components ((:module "ui"
                :serial t
                :components ((:file "state")
                             (:file "app")))
               (:file "almighty-deploy"))
  :in-order-to ((test-op (test-op "almighty-deploy/tests"))))

(defsystem "almighty-deploy/tests"
  :version "0.1.0"
  :description "Core and headless almighty-bolt integration tests for almighty-deploy"
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :license "MIT"
  :depends-on ("almighty-deploy" "lisp-unit2" "flexi-streams" "sb-posix")
  :pathname "t"
  :serial t
  :components ((:file "core")
               (:file "app"))
  :perform (test-op (o s)
                    (let* ((results
                             (loop :for package :in '(:almighty-deploy/t/core
                                                      :almighty-deploy/t/app)
                                   :collect (uiop:symbol-call :lisp-unit2 :run-tests
                                                              :package package)))
                           (bad (loop :for db :in results
                                      :sum (+ (length (uiop:symbol-call :lisp-unit2 :failed db))
                                              (length (uiop:symbol-call :lisp-unit2 :errors db))))))
                      (dolist (db results)
                        (uiop:symbol-call :lisp-unit2 :print-summary db))
                      (when (plusp bad)
                        (error "~d almighty-deploy tests failed." bad)))))
