(defpackage #:almighty-deploy/ui/state
  (:use #:cl)
  (:local-nicknames (#:u #:almighty-deploy/util)
                    (#:s #:almighty-deploy/site)
                    (#:r #:almighty-deploy/runner))
  (:export #:site-draft
           #:make-site-draft
           #:empty-draft
           #:site->draft
           #:draft->site
           #:draft-id
           #:draft-name
           #:draft-project-dir
           #:draft-repo
           #:draft-branch
           #:draft-host
           #:draft-provision-user
           #:draft-app-user
           #:draft-ssh-port
           #:draft-ssh-key
           #:draft-domain
           #:draft-port
           #:draft-tls-mode
           #:draft-origin-cert-path
           #:draft-origin-key-path
           #:draft-origin-cert-remote-path
           #:draft-origin-key-remote-path
           #:draft-build-system
           #:draft-build-command
           #:draft-apt-packages-text
           #:draft-health-url
           #:draft-env-files-text
           #:draft-post-deploy
           #:draft-timers-text
           #:draft-bootstrap-now-p
           #:app-state
           #:make-app-state
           #:state-sites
           #:state-selected-id
           #:state-active-tab
           #:state-theme
           #:state-preview-file-index
           #:state-jobs
           #:state-selected-job-id
           #:state-saved-log-path
           #:state-statuses
           #:state-config-draft
           #:state-config-dirty-p
           #:state-config-error
           #:state-new-site-open-p
           #:state-new-site-draft
           #:state-new-site-error
           #:state-confirm-action
           #:state-git-push-before-deploy
           #:state-status-lock
           #:selected-site
           #:site-jobs
           #:running-job-for-site
           #:any-job-running-p
           #:select-site
           #:add-job
           #:record-status
           #:get-status
           #:+max-visible-log-lines+
           #:+max-visible-log-chars+
           #:+log-chunk-lines+
           #:+log-chunk-max-chars+
           #:error-line-p
           #:cached-log-lines
           #:build-log-tail
           #:cached-log-tail
           #:build-log-tail-chunks
           #:cached-log-tail-chunks
           #:log-error-marks))

(in-package #:almighty-deploy/ui/state)

(defstruct (site-draft (:constructor make-site-draft)
                       (:conc-name draft-))
  (id "" :type string)
  (name "" :type string)
  (project-dir "" :type string)
  (repo "" :type string)
  (branch "master" :type string)
  (host "" :type string)
  (provision-user "root" :type string)
  (app-user "deploy" :type string)
  (ssh-port "22" :type string)
  (ssh-key "" :type string)
  (domain "" :type string)
  (port "5000" :type string)
  (tls-mode :letsencrypt :type keyword)
  (origin-cert-path "" :type string)
  (origin-key-path "" :type string)
  (origin-cert-remote-path "" :type string)
  (origin-key-remote-path "" :type string)
  (build-system :sbcl :type keyword)
  (build-command "" :type string)
  (apt-packages-text (u:join-lines s:*default-apt-packages*) :type string)
  (health-url "" :type string)
  (env-files-text "" :type string)
  (post-deploy "" :type string)
  (timers-text "" :type string)
  (bootstrap-now-p t))

(defun empty-draft ()
  (make-site-draft))

(defun format-env-files (specs)
  "Format env file plists as lines: local | remote | mode | optional"
  (u:join-lines
   (loop :for spec :in specs
         :collect (format nil "~a | ~a | ~a~:[~; | optional~]"
                          (or (getf spec :local) "")
                          (or (getf spec :remote) "")
                          (or (getf spec :mode) "600")
                          (getf spec :optional)))))

(defun parse-env-files (text)
  "Parse env file lines (local | remote [| mode [| optional]]) into plists."
  (loop :for raw :in (u:split-lines text)
        :for line = (u:trim raw)
        :when (and (plusp (length line)) (not (char= (char line 0) #\#)))
          :collect (let* ((parts (mapcar #'u:trim (uiop:split-string line :separator "|")))
                          (local (or (first parts) ""))
                          (remote (or (second parts) ""))
                          (mode (if (u:non-empty-string-p (third parts))
                                    (third parts)
                                    "600"))
                          (optional (and (fourth parts)
                                         (string-equal (fourth parts) "optional"))))
                     (list :local local :remote remote :mode mode :optional optional))))

(defun format-timers (timers)
  "Format timer plists as lines: name | on-calendar | command"
  (u:join-lines
   (loop :for timer :in timers
         :collect (format nil "~a | ~a | ~a"
                          (or (getf timer :name) "")
                          (or (getf timer :on-calendar) "daily")
                          (or (getf timer :command) "")))))

(defun parse-timers (text)
  "Parse timer lines (name | on-calendar | command) into plists."
  (loop :for raw :in (u:split-lines text)
        :for line = (u:trim raw)
        :when (and (plusp (length line)) (not (char= (char line 0) #\#)))
          :collect (let ((parts (mapcar #'u:trim (uiop:split-string line :separator "|"))))
                     (list :name (or (first parts) "")
                           :on-calendar (or (second parts) "daily")
                           :command (or (third parts) "")))))

(defun parse-apt-packages (text)
  (loop :for raw :in (u:split-lines text)
        :for line = (u:trim raw)
        :when (plusp (length line))
          :append (loop :for token :in (uiop:split-string line :separator " ")
                        :for trimmed = (u:trim token)
                        :when (plusp (length trimmed))
                          :collect trimmed)))

(defun parse-port-string (text fallback)
  (let ((trimmed (u:trim text)))
    (if (zerop (length trimmed))
        fallback
        (let ((parsed (ignore-errors (parse-integer trimmed :junk-allowed nil))))
          (if (integerp parsed) parsed -1)))))

(defun site->draft (site)
  (make-site-draft
   :id (s:site-id site)
   :name (s:site-name site)
   :project-dir (s:site-project-dir site)
   :repo (s:site-repo site)
   :branch (s:site-branch site)
   :host (s:site-host site)
   :provision-user (s:site-provision-user site)
   :app-user (s:site-app-user site)
   :ssh-port (princ-to-string (s:site-ssh-port site))
   :ssh-key (s:site-ssh-key site)
   :domain (s:site-domain site)
   :port (princ-to-string (s:site-port site))
   :tls-mode (s:site-tls-mode site)
   :origin-cert-path (s:site-origin-cert-path site)
   :origin-key-path (s:site-origin-key-path site)
   :origin-cert-remote-path (s:site-origin-cert-remote-path site)
   :origin-key-remote-path (s:site-origin-key-remote-path site)
   :build-system (s:site-build-system site)
   :build-command (s:site-build-command site)
   :apt-packages-text (u:join-lines (s:site-apt-packages site))
   :health-url (s:site-health-url site)
   :env-files-text (format-env-files (s:site-env-files site))
   :post-deploy (s:site-post-deploy site)
   :timers-text (format-timers (s:site-timers site))
   :bootstrap-now-p nil))

(defun draft->site (draft)
  (let* ((id (u:trim (draft-id draft)))
         (name (u:trim (draft-name draft))))
    (s:make-site
     :id id
     :name (if (plusp (length name)) name id)
     :project-dir (u:trim (draft-project-dir draft))
     :repo (u:trim (draft-repo draft))
     :branch (let ((b (u:trim (draft-branch draft))))
               (if (plusp (length b)) b "master"))
     :host (u:trim (draft-host draft))
     :provision-user (let ((pu (u:trim (draft-provision-user draft))))
                       (if (plusp (length pu)) pu "root"))
     :app-user (let ((au (u:trim (draft-app-user draft))))
                 (if (plusp (length au)) au "deploy"))
     :ssh-port (parse-port-string (draft-ssh-port draft) 22)
     :ssh-key (u:trim (draft-ssh-key draft))
     :domain (u:trim (draft-domain draft))
     :port (parse-port-string (draft-port draft) 5000)
     :tls-mode (draft-tls-mode draft)
     :origin-cert-path (u:trim (draft-origin-cert-path draft))
     :origin-key-path (u:trim (draft-origin-key-path draft))
     :origin-cert-remote-path (u:trim (draft-origin-cert-remote-path draft))
     :origin-key-remote-path (u:trim (draft-origin-key-remote-path draft))
     :build-system (draft-build-system draft)
     :build-command (u:trim (draft-build-command draft))
     :apt-packages (parse-apt-packages (draft-apt-packages-text draft))
     :health-url (u:trim (draft-health-url draft))
     :env-files (parse-env-files (draft-env-files-text draft))
     :post-deploy (u:trim (draft-post-deploy draft))
     :timers (parse-timers (draft-timers-text draft)))))

(defstruct (app-state (:constructor make-app-state)
                      (:conc-name state-))
  (sites '() :type list)
  (selected-id nil)
  (active-tab :overview :type keyword)
  (theme nil)
  (preview-file-index 0 :type integer)
  (jobs '() :type list)
  (selected-job-id nil)
  (saved-log-path nil)
  (statuses (make-hash-table :test 'equal))
  (status-lock (sb-thread:make-mutex :name "almighty-deploy-statuses"))
  (config-draft nil)
  (config-dirty-p nil)
  (config-error nil)
  (new-site-open-p nil)
  (new-site-draft (empty-draft))
  (new-site-error nil)
  (confirm-action nil)
  (git-push-before-deploy t))

(defun selected-site (st)
  (when (state-selected-id st)
    (s:find-site (state-sites st) (state-selected-id st))))

(defun site-jobs (st site-id)
  (remove-if-not (lambda (job) (string= (r:job-site-id job) site-id))
                 (state-jobs st)))

(defun running-job-for-site (st site-id)
  (find-if #'r:job-running-p (site-jobs st site-id)))

(defun any-job-running-p (st)
  (some #'r:job-running-p (state-jobs st)))

(defun select-site (st site-id)
  (setf (state-selected-id st) site-id
        (state-saved-log-path st) nil
        (state-config-error st) nil
        (state-config-dirty-p st) nil)
  (let ((site (selected-site st)))
    (setf (state-config-draft st) (when site (site->draft site)))
    (let ((jobs (when site-id (site-jobs st site-id))))
      (setf (state-selected-job-id st) (when jobs (r:job-id (first jobs)))))))

(defun add-job (st job)
  (push job (state-jobs st))
  (setf (state-selected-job-id st) (r:job-id job)
        (state-saved-log-path st) nil))

(defun record-status (st site-id status-plist)
  (sb-thread:with-mutex ((state-status-lock st))
    (setf (gethash site-id (state-statuses st)) status-plist)))

(defun get-status (st site-id)
  (sb-thread:with-mutex ((state-status-lock st))
    (gethash site-id (state-statuses st))))

(defparameter +max-visible-log-lines+ 1000)
(defparameter +max-visible-log-chars+ 120000)
(defparameter +log-chunk-lines+ 20)
(defparameter +log-chunk-max-chars+ 2500)

(defparameter +log-chunk-id-pool+
  (coerce (loop :for i :below 128
                :collect (intern (format nil "LOG-CHUNK-~d" i) :keyword))
          'vector))

(defvar *log-cache*
  (make-hash-table :test 'eq :weakness :key)
  "Weak cache mapping each app-state instance to (KEY . VALUE).")

(defvar *log-cache-lock*
  (sb-thread:make-mutex :name "almighty-deploy-log-cache"))

(defun error-line-p (line)
  "Return true when LINE represents an error, failure, or rollback."
  (or (search "ERROR:" line)
      (search "FATAL" line)
      (search "FAILED" line)
      (search "ROLLBACK" line)))

(defun cached-log-lines (st key loader)
  "Return cached vector of log lines for ST and KEY, invoking LOADER on a miss."
  (let ((hit (sb-thread:with-mutex (*log-cache-lock*)
               (let ((entry (gethash st *log-cache*)))
                 (when (and entry (equal (car entry) key))
                   entry)))))
    (if hit
        (cdr hit)
        (let ((lines (funcall loader)))
          (sb-thread:with-mutex (*log-cache-lock*)
            (setf (gethash st *log-cache*) (cons key lines)))
          lines))))

(defun build-log-tail (lines total-lines &key (max-lines +max-visible-log-lines+)
                                              (max-chars +max-visible-log-chars+))
  "Build a bounded tail string from vector LINES representing TOTAL-LINES total lines.
Returns (VALUES TAIL-TEXT TOTAL-LINES SHOWN-LINES TRUNCATED-P)."
  (let ((count (length lines)))
    (if (zerop count)
        (values "" total-lines 0 (plusp total-lines))
        (let* ((limit-lines (max 1 max-lines))
               (limit-chars (max 1 max-chars))
               (window-start (max 0 (- count limit-lines)))
               (start count)
               (chars 0)
               (single-line-trimmed-p nil))
          (loop :for i :from (1- count) :downto window-start
                :for line = (aref lines i)
                :for added = (+ (length line) (if (< i (1- count)) 1 0))
                :do (cond
                      ((= i (1- count))
                       (setf start i
                             chars (min (length line) limit-chars)
                             single-line-trimmed-p (> (length line) limit-chars)))
                      ((<= (+ chars added) limit-chars)
                       (setf start i)
                       (incf chars added))
                      (t (loop-finish))))
          (let* ((shown-lines (- count start))
                 (tail-text
                   (if (and single-line-trimmed-p (= shown-lines 1))
                       (let ((last-line (aref lines (1- count))))
                         (subseq last-line (- (length last-line) limit-chars)))
                       (with-output-to-string (out)
                         (loop :for i :from start :below count
                               :do (when (> i start)
                                     (write-char #\Newline out))
                                   (write-string (aref lines i) out)))))
                 (truncated-p (or (< shown-lines total-lines)
                                  single-line-trimmed-p)))
            (values tail-text total-lines shown-lines truncated-p))))))

(defun cached-log-tail (st key loader &key (max-lines +max-visible-log-lines+)
                                           (max-chars +max-visible-log-chars+))
  "Return cached (VALUES TAIL-TEXT TOTAL-LINES SHOWN-LINES TRUNCATED-P) for ST and KEY.
LOADER is called on a cache miss and must return (VALUES LINES-VECTOR TOTAL-LINES)."
  (let* ((cache-key (list :tail key max-lines max-chars))
         (hit (sb-thread:with-mutex (*log-cache-lock*)
                (let ((entry (gethash st *log-cache*)))
                  (when (and entry (equal (car entry) cache-key))
                    entry)))))
    (if hit
        (values-list (cdr hit))
        (multiple-value-bind (lines total) (funcall loader)
          (multiple-value-bind (tail-text total-lines shown-lines truncated-p)
              (build-log-tail lines total :max-lines max-lines :max-chars max-chars)
            (let ((result (list tail-text total-lines shown-lines truncated-p)))
              (sb-thread:with-mutex (*log-cache-lock*)
                (setf (gethash st *log-cache*) (cons cache-key result)))
              (values-list result)))))))

(defun build-log-tail-chunks (lines total-lines &key (max-lines +max-visible-log-lines+)
                                                     (max-chars +max-visible-log-chars+)
                                                     (chunk-lines +log-chunk-lines+)
                                                     (chunk-max-chars +log-chunk-max-chars+))
  "Split the bounded tail of vector LINES (representing TOTAL-LINES total lines) into
culled (CHUNK-ID . CHUNK-TEXT) chunks.
Returns (VALUES CHUNKS TOTAL-LINES SHOWN-LINES TRUNCATED-P)."
  (let ((count (length lines)))
    (if (zerop count)
        (values nil total-lines 0 (plusp total-lines))
        (let* ((limit-lines (max 1 max-lines))
               (limit-chars (max 1 max-chars))
               (c-lines (max 1 chunk-lines))
               (c-chars (max 1 chunk-max-chars))
               (window-start (max 0 (- count limit-lines)))
               (start count)
               (chars 0)
               (single-line-trimmed-p nil))
          (loop :for i :from (1- count) :downto window-start
                :for line = (aref lines i)
                :for added = (+ (length line) (if (< i (1- count)) 1 0))
                :do (cond
                      ((= i (1- count))
                       (setf start i
                             chars (min (length line) limit-chars)
                             single-line-trimmed-p (> (length line) limit-chars)))
                      ((<= (+ chars added) limit-chars)
                       (setf start i)
                       (incf chars added))
                      (t (loop-finish))))
          (let* ((shown-lines (- count start))
                 (abs-base (- total-lines count))
                 (truncated-p (or (< shown-lines total-lines)
                                  single-line-trimmed-p))
                 (pool-size (length +log-chunk-id-pool+))
                 (used (make-array pool-size :element-type 'bit :initial-element 0))
                 (extra-counter 0)
                 (chunks '())
                 (pending '())
                 (pending-chars 0)
                 (pending-block nil))
            (labels ((pick-id (preferred)
                       (let ((slot (mod preferred pool-size)))
                         (if (zerop (sbit used slot))
                             (progn
                               (setf (sbit used slot) 1)
                               (svref +log-chunk-id-pool+ slot))
                             (loop :for offset :from 1 :below pool-size
                                   :for candidate = (mod (+ slot offset) pool-size)
                                   :when (zerop (sbit used candidate))
                                     :do (setf (sbit used candidate) 1)
                                         (return (svref +log-chunk-id-pool+ candidate))
                                   :finally (return (intern (format nil "LOG-CHUNK-EXTRA-~d"
                                                                    (incf extra-counter))
                                                            :keyword))))))
                     (emit-text (block-idx text)
                       (push (cons (pick-id block-idx)
                                   (if (zerop (length text)) " " text))
                             chunks))
                     (flush ()
                       (when pending
                         (let* ((ordered (nreverse pending))
                                (text (with-output-to-string (out)
                                        (loop :for part :in ordered
                                              :for idx :from 0
                                              :do (when (plusp idx)
                                                    (write-char #\Newline out))
                                                  (write-string part out)))))
                           (emit-text (or pending-block 0) text))
                         (setf pending nil
                               pending-chars 0
                               pending-block nil))))
              (loop :for i :from start :below count
                    :for raw-line = (aref lines i)
                    :for line = (if (and single-line-trimmed-p (= i start) (= shown-lines 1))
                                    (subseq raw-line (- (length raw-line) limit-chars))
                                    raw-line)
                    :for block-idx = (floor (+ abs-base i) c-lines)
                    :do (cond
                          ((> (length line) c-chars)
                           (flush)
                           (loop :for pos :from 0 :below (length line) :by c-chars
                                 :for slice-idx :from 0
                                 :do (emit-text (+ block-idx slice-idx)
                                                (subseq line pos (min (length line) (+ pos c-chars))))))
                          (t
                           (let ((added (+ (length line) (if pending 1 0))))
                             (when (and pending
                                        (or (/= block-idx pending-block)
                                            (> (+ pending-chars added) c-chars)))
                               (flush)
                               (setf added (length line)))
                             (unless pending
                               (setf pending-block block-idx))
                             (push line pending)
                             (incf pending-chars added)))))
              (flush))
            (values (nreverse chunks) total-lines shown-lines truncated-p))))))

(defun cached-log-tail-chunks (st key loader &key (max-lines +max-visible-log-lines+)
                                                  (max-chars +max-visible-log-chars+)
                                                  (chunk-lines +log-chunk-lines+)
                                                  (chunk-max-chars +log-chunk-max-chars+))
  "Return cached (VALUES CHUNKS TOTAL-LINES SHOWN-LINES TRUNCATED-P) for ST and KEY.
LOADER is called on a cache miss and must return (VALUES LINES-VECTOR TOTAL-LINES)."
  (let* ((cache-key (list :tail-chunks key max-lines max-chars chunk-lines chunk-max-chars))
         (hit (sb-thread:with-mutex (*log-cache-lock*)
                (let ((entry (gethash st *log-cache*)))
                  (when (and entry (equal (car entry) cache-key))
                    entry)))))
    (if hit
        (values-list (cdr hit))
        (multiple-value-bind (lines total) (funcall loader)
          (multiple-value-bind (chunks total-lines shown-lines truncated-p)
              (build-log-tail-chunks lines total
                                     :max-lines max-lines
                                     :max-chars max-chars
                                     :chunk-lines chunk-lines
                                     :chunk-max-chars chunk-max-chars)
            (let ((result (list chunks total-lines shown-lines truncated-p)))
              (sb-thread:with-mutex (*log-cache-lock*)
                (setf (gethash st *log-cache*) (cons cache-key result)))
              (values-list result)))))))

(defun log-error-marks (text)
  "Return code-view marks highlighting error/failure/rollback lines in TEXT."
  (loop :for line :in (u:split-lines text)
        :for num :from 1
        :when (error-line-p line)
          :collect (list num :field-invalid line)))
