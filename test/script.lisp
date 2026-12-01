":" ; exec "${LISP:-sbcl}" --script "$0" "$@"
;;;; test/script.lisp — run one of glass's standalone test scripts the way bin/test does.
;;;;
;;;;   $LISP --script test/script.lisp test/wm-test.lisp
;;;;
;;;; The scripts under test/ and inspect/ were written for an image whose ~/.sbclrc had
;;;; loaded Quicklisp and pointed ASDF at the workspace.  --script reads no init file, so
;;;; this does both -- Quicklisp if it is installed, and the checkout's parent as the
;;;; source registry -- and then LOADs the script, which exits with its own verdict.

(require :asdf)
(let* ((repo (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*)))
       (ql (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (unless (or (find-package "QL") (not (probe-file ql))) (load ql))
  (asdf:initialize-source-registry
   `(:source-registry (:tree ,(uiop:pathname-parent-directory-pathname repo))
                      (:exclude "vendor" "deps" ".claude" ".git") :inherit-configuration)))

(let ((script (first (uiop:command-line-arguments))))
  (unless script
    (format *error-output* "usage: test/script.lisp FILE~%")
    (uiop:quit 2))
  (load (merge-pathnames script (uiop:getcwd))))
(uiop:quit 0)
