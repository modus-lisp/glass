;;;; src/wm/workspace.lisp -- what is behind the windows: a colour, or the sky some minutes after sunset.
;;;;
;;;; The sky is a gradient of the workspace's green, darker overhead, with a low band of warmth along the bottom,
;;;; in steps a grain of ordered dither hides.  It is painted once for a screen's size and copied from, row by row, as
;;;; a window's content is; a fill costs the same.  It takes as much memory as the screen, so a small one goes without.

(in-package #:glass.wm)

(defvar *wm-backdrop* :auto
  "The sky behind the windows?  T; NIL, the look's own colour; :AUTO, where the look is dark and the screen is
   *BACKDROP-PIXELS* or more.")

(defparameter *backdrop-pixels* 700000 "The smallest screen, in pixels, that has the sky without being told to.")

(defvar *backdrops* '() "(WIDTH HEIGHT FORMAT FB) of each sky painted, the last used first.")

(defparameter *sky*
  '((0 32 57 65) (450 42 74 82) (800 63 100 105) (1000 80 114 118))
  "The sky from top to bottom: (THOUSANDTHS R G B).")
(defparameter *sky-glow*
  '((0 80 114 118) (400 96 130 129) (700 142 133 114) (1000 203 144 110))
  "And towards the horizon: how near, in thousandths, and the colour there.")

(defconstant +glow-top+ 790 "Where the horizon's warmth begins, in thousandths of the height.")

(defun %ramp (stops at)
  "STOPS' colour AT thousandths, as three values in 1/16 of a level."
  (loop for ((a r0 g0 b0) (b r1 g1 b1)) on stops
        when (or (null b) (<= at b))
          do (return (if (null b)
                         (values (* 16 r0) (* 16 g0) (* 16 b0))
                         (flet ((mix (u v) (floor (* 16 (+ (* u (- b at)) (* v (- at a)))) (- b a))))
                           (values (mix r0 r1) (mix g0 g1) (mix b0 b1)))))))

(defparameter *grain*
  (let ((m (make-array 64 :element-type 'fixnum)))
    ;; Bayer's 8 x 8: each bit of the threshold from the two coordinates' bits, the low ones first
    (dotimes (y 8 m)
      (dotimes (x 8)
        (setf (aref m (+ x (* 8 y)))
              (loop with v = 0 for i from 0 below 3
                    do (setf v (+ (* 4 v) (let ((a (ldb (byte 1 i) x)) (b (ldb (byte 1 i) y))) (+ (* 2 (logxor a b)) b))))
                    finally (return v))))))
  "Thresholds 0 to 63.")

(defconstant +sky-step+ 5 "Levels between two of the sky's shades.")

(defun %grain-rgb (r g b k)
  "R G B, in 1/16 of a level, at threshold K: the shade below or the one above."
  (declare (type fixnum r g b k))
  (let* ((unit (* 16 +sky-step+)) (up (floor (* unit (+ (* 2 k) 1)) 128)))
    (declare (type fixnum unit up))
    (flet ((q (v) (declare (type fixnum v)) (min 255 (* +sky-step+ (the fixnum (floor (+ v up) unit))))))
      (declare (inline q))
      (logior (ash (q r) 16) (ash (q g) 8) (q b)))))

(defun %glow-row (px o w grains gy up near r g b)
  "A row of W pixels at O in PX near the horizon: R G B, the sky there, warmed by how near it is -- UP the row, NEAR
   each eight columns, both in thousandths."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (type (simple-array fixnum (*)) grains near) (type fixnum o w gy up))
  (loop for x0 fixnum from 0 below w by 8
        do (let* ((v (floor (* up (aref near (floor x0 8))) 1000))
                  (v (floor (* v v (- 3000 (* 2 v))) 1000000))       ; eased in
                  (m (min 400 v)))                                   ; from the sky to the glow over its first two fifths
             (multiple-value-bind (gr gg gb) (%ramp *sky-glow* v)
               (flet ((mix (s e) (floor (+ (* s (- 400 m)) (* e m)) 400)))
                 (let ((r (mix r gr)) (g (mix g gg)) (b (mix b gb)))
                   (loop for x fixnum from x0 below (min w (+ x0 8))
                         do (setf (aref px (+ o x)) (%grain-rgb r g b (aref grains (+ gy (logand x 7))))))))))))

(defun %plain-row (px o w grains gy r g b)
  "The same away from the horizon: eight pixels, repeated."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (type (simple-array fixnum (*)) grains) (type fixnum o w gy))
  (dotimes (x (min 8 w)) (setf (aref px (+ o x)) (%grain-rgb r g b (aref grains (+ gy x)))))
  (loop with n fixnum = 8 while (< n w)
        do (let ((m (min n (- w n))))
             (replace px px :start1 (+ o n) :end1 (+ o n m) :start2 o)
             (incf n m))))

(defun paint-sky (w h format)
  "A framebuffer W x H of the sky."
  (let* ((out (glass:make-framebuffer w h 0 format)) (yuv (eq format :i420)) (band 32)
         (part (if yuv (glass:make-framebuffer w band 0 :xrgb) out))     ; a Y'CbCr screen's, some rows at a time
         (near (make-array (1+ (floor w 8)) :element-type 'fixnum)))
    ;; how near the horizon's brightest place each column is: 920 there, three quarters across, and 620 far from it
    (dotimes (i (length near))
      (let ((d (floor (* 1000 (abs (- (* 8 i) (floor (* w 775) 1000)))) (max 1 (floor (* w 388) 1000)))))
        (setf (aref near i) (+ 620 (floor 300000 (+ 1000 (floor (* d d) 1000)))))))
    (dotimes (y h out)
      (let* ((at (floor (* 1000 y) h)) (row (if yuv (mod y band) y)) (o (* row w)) (gy (* 8 (logand y 7))))
        (multiple-value-bind (r g b) (%ramp *sky* at)
          (if (<= at +glow-top+)
              (%plain-row (glass:fb-pixels part) o w *grain* gy r g b)
              (%glow-row (glass:fb-pixels part) o w *grain* gy (floor (* 1000 (- at +glow-top+)) (- 1000 +glow-top+)) near r g b)))
        (when (and yuv (or (= row (1- band)) (= y (1- h))))
          (glass:fb-xrgb-rect-i420 out part 0 (- y row) 0 (- y row) w (1+ y)))))))

(defun backdrop (w h format)
  "The sky for a W x H screen of FORMAT, or NIL where there is none."
  (when (if (eq *wm-backdrop* :auto) (and (glass:relief-p) (>= (* w h) *backdrop-pixels*)) *wm-backdrop*)
    (let ((e (find-if (lambda (e) (and (= (first e) w) (= (second e) h) (eq (third e) format))) *backdrops*)))
      (unless e
        (setf e (list w h format (paint-sky w h format)))
        ;; one kept besides: a second viewer's
        (setf *backdrops* (cons e (when *backdrops* (list (first *backdrops*))))))
      (fourth e))))

(defun draw-workspace (fb)
  "What is behind the windows, on FB, inside its clip."
  (let ((sky (backdrop (glass:fb-width fb) (glass:fb-height fb) (glass:fb-format fb))))
    (if sky (blit-fb sky 0 0 fb) (glass:fb-fill fb *wm-bg*))))
