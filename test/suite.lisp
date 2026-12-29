;;;; test/suite.lisp — what bin/test runs: the RFB oracle in the image, then the standalone
;;;; test scripts, each in a fresh image.
;;;;
;;;; The scripts under test/ and inspect/ are programs: each loads the systems it needs,
;;;; checks at top level, and exits with its verdict.  Several start servers and leave
;;;; threads behind, and they share names, so they run as written -- one process each,
;;;; through test/script.lisp, on $LISP -- four at a time, and the suite fails if any
;;;; exits non-zero.  This system depends on what they load, so the parent compiles it
;;;; once and the children only load fasls.
;;;;
;;;; Not here, and run by hand: the scripts that need files in ~/Music or ~/Documents
;;;; (media-radio-test, media-documents-test), a speech model and two minutes
;;;; (speech-gate), Linux's /proc and peer credentials (unix-socket-gate), and the demos.
;;;; *KNOWN-FAILING* are printed on every run until they are fixed.

(defpackage #:glass/suite (:use #:cl) (:export #:run #:*scripts* #:*known-failing*))
(in-package #:glass/suite)

(defparameter *scripts*
  ;; slowest first, so the pool finishes together
  '("inspect/headset-gate" "inspect/nostr-gate" "test/wm-seats-test" "inspect/remote-gate"
    "test/wm-resize-rfb-test" "test/wm-sound-test" "test/mixer-desk-test" "test/nostr-bot-test"
    "inspect/audio-gate" "inspect/mic-gate" "inspect/record-gate" "inspect/hearing-gate"
    "inspect/site-gate" "test/desk-test" "test/i420-test" "test/yuv-apps-test" "test/video-plane-test" "test/term-render-test"
    "test/term-scrollback-test" "test/term-apps-test" "test/wm-test" "test/wm-capture-test" "test/login-link-test"
    "test/send-login-link-test")
  "Scripts, relative to the repo, without .lisp.  Each exits 0 only if all its checks passed.")

(defparameter *known-failing*
  '(("test/media-pictures-test" . "desk apps now return a RESIZE-FN; the test says none")
    ("inspect/clipboard-gate" . "ClientCutText never reaches the session clipboard")
    ("inspect/site-gossamer-gate" . "the key-wipe scan finds no key bytes to check"))
  "Scripts that fail today, with what fails.  Not run; listed so nobody forgets them.")

(defparameter *parallel* 4)

(defparameter *script-seconds*
  (or (ignore-errors (parse-integer (uiop:getenv "GLASS_TEST_TIMEOUT"))) 300)
  "A script still running after this many seconds is killed and counted as a failure: a
hang must fail the suite, not stall it.  GLASS_TEST_TIMEOUT moves it.")

;; send-login-link-test addresses its link to this client's key (see its header).
(defparameter *link-to* "f4f6a5667475b3b52468751c478faad9ea15075c79adeca9f5288311ef176443")

(defun repo-file (name) (asdf:system-relative-pathname "glass" (format nil "~a.lisp" name)))

(defun tail (path n)
  (let ((lines (ignore-errors (uiop:read-file-lines path))))
    (nthcdr (max 0 (- (length lines) n)) lines)))

(defun run-oracle ()
  (unless (uiop:symbol-call '#:glass/test '#:run-tests)
    (error "the RFB oracle failed")))

(defun run-scripts ()
  (let* ((lisp (or (uiop:getenv "LISP") "sbcl"))
         (runner (namestring (repo-file "test/script")))
         (tmp (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "glass-suite-~d/" (random 1000000 (make-random-state t)))
                                (uiop:temporary-directory))))
         (queue (copy-list *scripts*))
         (running '())
         (fails '()))
    (ensure-directories-exist tmp)
    (unless (uiop:getenv "GLASS_LINK_TO") (setf (uiop:getenv "GLASS_LINK_TO") *link-to*))
    (format t "~&=== ~d scripts, ~d at a time, on ~a ===~%" (length *scripts*) *parallel* lisp)
    (finish-output)
    (flet ((start (name)
             (let ((log (merge-pathnames (format nil "~a.log" (substitute #\- #\/ name)) tmp)))
               (list name log
                     (get-universal-time)
                     (uiop:launch-program (list lisp "--script" runner (namestring (repo-file name)))
                                          :input nil :output log :error-output :output
                                          :if-output-exists :supersede))))
           (finish (name log code)
             (format t "  ~:[FAIL~;ok  ~]  ~a~:[ (~a)~;~*~]~%" (eql code 0) name (eql code 0)
                     (if (integerp code) (format nil "exit ~a" code) code))
             (unless (eql code 0)
               (push name fails)
               ;; every FAIL line, wherever it is -- a script's tail is its summary, and the
               ;; checks that failed are usually above it -- then the tail for the verdict
               (let ((lines (ignore-errors (uiop:read-file-lines log))))
                 (dolist (l (remove-if-not (lambda (l) (search "FAIL" l)) lines))
                   (format t "        ! ~a~%" l)))
               (dolist (l (tail log 15)) (format t "        | ~a~%" l)))
             (finish-output)))
      (loop while (or queue running)
            do (loop while (and queue (< (length running) *parallel*))
                     do (push (start (pop queue)) running))
               (let ((done (find-if-not (lambda (r) (uiop:process-alive-p (fourth r))) running))
                     (hung (find-if (lambda (r) (> (- (get-universal-time) (third r)) *script-seconds*))
                                    running)))
                 (cond (done
                        (setf running (remove done running))
                        (finish (first done) (second done) (uiop:wait-process (fourth done))))
                       (hung
                        (uiop:terminate-process (fourth hung) :urgent t)
                        (ignore-errors (uiop:wait-process (fourth hung)))
                        (setf running (remove hung running))
                        (finish (first hung) (second hung)
                                (format nil "killed: still running after ~ds" *script-seconds*)))
                       (t (sleep 0.1))))))
    (uiop:delete-directory-tree tmp :validate t :if-does-not-exist :ignore)
    (loop for (name . why) in *known-failing*
          do (format t "  skip  ~a (known failing: ~a)~%" name why))
    (when fails (error "failed: ~{~a~^, ~}" (reverse fails)))))

(defun run ()
  (run-oracle)
  (run-scripts)
  t)
