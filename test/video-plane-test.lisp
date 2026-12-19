;;;; test/video-plane-test.lisp — a window that says WHICH box it repainted, and a hardware video
;;;; plane shown through a window (FB-VIDEO, *VIDEO-PLANE-PLACE-HOOK*, FB-SHOW-VIDEO).
;;;;   sbcl --script test/video-plane-test.lisp   (with glass/wm findable by ASDF; exits 0 iff all pass)

(require :asdf)
(handler-bind ((warning #'muffle-warning))
  (let ((*standard-output* (make-broadcast-stream))) (asdf:load-system :glass/wm)))

(defpackage #:glass-video-plane-test (:use #:cl))
(in-package #:glass-video-plane-test)

(defvar *fails* 0)
(defun check (name ok)
  (format t "~&PLANE ~:[FAIL~;ok  ~] ~a~%" ok name)
  (unless ok (incf *fails*)))

(defparameter +key+ #xFF00FE)

;;; ---- FB-SHOW-VIDEO: the key painted once, noticed when covered --------------------------------
(dolist (format '(:xrgb :i420))
  (let ((fb (glass:make-framebuffer 200 120 #x101010 format)))
    (check (format nil "~a: the first show paints the key" format) (glass:fb-show-video fb 20 10 100 60 +key+))
    (check (format nil "~a: FB-VIDEO says where" format) (equal (glass:fb-video fb) (list 20 10 100 60 +key+)))
    (check (format nil "~a: the place reads back FB-GET-KEYED" format)
           (let ((k (glass:fb-get-keyed fb +key+)))
             (loop for y from 10 below 70 always (loop for x from 20 below 120 always (= (glass:fb-get fb x y) k)))))
    (check (format nil "~a: showing it again changes nothing" format) (not (glass:fb-show-video fb 20 10 100 60 +key+)))
    (glass:fb-rect fb 60 30 12 12 #x445566)
    (check (format nil "~a: a square drawn over it is seen, the key put back" format)
           (glass:fb-show-video fb 20 10 100 60 +key+))
    (check (format nil "~a: a new place is painted" format) (glass:fb-show-video fb 22 12 100 60 +key+))
    ;; a place running past FB's bottom right (a picture taller than its window): kept as shown
    (check (format nil "~a: a place past the edge is painted" format) (glass:fb-show-video fb 120 80 160 90 +key+))
    (check (format nil "~a: ... and then found in place, not painted every frame" format)
           (not (glass:fb-show-video fb 120 80 160 90 +key+)))
    (glass:fb-rect fb 180 100 8 8 #x445566)
    (check (format nil "~a: ... and what covers its visible part is still seen" format)
           (glass:fb-show-video fb 120 80 160 90 +key+))
    (glass:fb-resize fb 300 200)
    (check (format nil "~a: a resize forgets it" format) (null (glass:fb-video fb)))))

;;; ---- the window manager: a box repainted, a plane placed ----------------------------------------
(let* ((screen (glass:make-framebuffer 800 600))
       (wm (glass.wm:make-wm screen))
       (answer nil) (app-fb nil) (placed '()))
  (glass.wm:wm-register-app wm "Film"
                            (lambda (fb)
                              (setf app-fb fb)
                              (glass:fb-fill fb #x202020)
                              (values nil nil (lambda () (shiftf answer nil))))
                            :width 320 :height 200)
  (let* ((s (glass.wm:wm-open wm "Film"))
         (cx (glass.wm::sx s)) (cy (glass.wm::sy s)))
    (glass.wm:wm-tick wm)
    (glass:fb-take-frame screen)
    ;; a box: only that is damaged
    (glass:fb-rect app-fb 10 20 30 40 #x00FF00)
    (setf answer (list 10 20 30 40))
    (glass.wm:wm-tick wm)
    (multiple-value-bind (no damage) (glass:fb-take-frame screen)
      (declare (ignore no))
      (check (format nil "a window answering a box damages that box (~s)" damage)
             (equal damage (list (+ cx 10) (+ cy 20) (+ cx 40) (+ cy 60)))))
    (check "and it is on the screen" (= (glass:fb-get screen (+ cx 15) (+ cy 25)) #x00FF00))
    ;; T: the whole window
    (setf answer t)
    (glass.wm:wm-tick wm)
    (multiple-value-bind (no damage) (glass:fb-take-frame screen)
      (declare (ignore no))
      (check (format nil "T damages the whole window (~s)" damage)
             (and (consp damage) (<= (first damage) cx) (<= (second damage) cy)
                  (>= (third damage) (+ cx 320)) (>= (fourth damage) (+ cy 200)))))
    ;; a video plane through the window
    (glass:fb-show-video app-fb 40 30 160 90 +key+)
    (let ((glass:*video-plane-place-hook*
            (lambda (sfb x y w h clip key) (push (list sfb x y w h clip key) placed))))
      (setf answer t)
      (glass.wm:wm-tick wm))
    (let ((p (first placed)))
      (check (format nil "the plane is placed where the window shows it (~s)" (rest p))
             (and p (eq (first p) screen)
                  (equal (subseq p 1 5) (list (+ cx 40) (+ cy 30) 160 90))
                  (equal (sixth p) (list cx cy 320 200))
                  (eql (seventh p) +key+))))
    (check "the key is on the screen there" (= (glass:fb-get screen (+ cx 100) (+ cy 70)) +key+))))

(format t "~&video plane: ~:[~d FAILED~;all passed~]~%" (zerop *fails*) *fails*)
(uiop:quit (if (zerop *fails*) 0 1))
