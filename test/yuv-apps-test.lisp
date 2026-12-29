;;;; test/yuv-apps-test.lisp — the programs that wrote FB-PIXELS for themselves, on an :I420 desk.
;;;;   sbcl --non-interactive --load test/yuv-apps-test.lisp     (exits 0 iff every check passes)
;;;; (with glass and scribe findable by ASDF)
;;;;
;;;; Each draws the same thing into an :XRGB framebuffer (the reference) and an :I420 one, which
;;;; is read back through FB-GET.  Copies and magnifications must give the reference's luma
;;;; exactly; blends (glyphs, the clock's anti-aliasing) are held to a measured bound, because
;;;; :I420 blends in Y'CbCr where :XRGB blends in linear light.

(require :asdf)
(handler-bind ((warning #'muffle-warning))
  (let ((*standard-output* (make-broadcast-stream)))
    (asdf:load-system :glass/wm)
    (asdf:load-system :glass/client)))

(defpackage #:glass-yuv-apps-test (:use #:cl))
(in-package #:glass-yuv-apps-test)

(defvar *fails* 0)
(defun check (name ok) (format t "~&YUV-APPS ~:[FAIL~;ok  ~] ~a~%" ok name) (unless ok (incf *fails*)))

(defun luma (c) (glass::%rgb-y c))
(defun yplane (fb x y) (aref (glass:fb-y fb) (+ x (* y (glass:fb-width fb)))))
(defun luma-stats (ref yuv &optional (x0 0) (y0 0) (x1 (glass:fb-width ref)) (y1 (glass:fb-height ref)))
  "(values max mean) of |luma(ref) - stored luma(yuv)| over the box."
  (let ((m 0) (sum 0) (n 0))
    (loop for y from y0 below y1
          do (loop for x from x0 below x1
                   do (let ((d (abs (- (luma (glass:fb-get ref x y)) (yplane yuv x y)))))
                        (setf m (max m d)) (incf sum d) (incf n))))
    (values m (if (zerop n) 0 (/ sum n 1.0)))))
(defun chan-diff (c d) (max (abs (- (ldb (byte 8 16) c) (ldb (byte 8 16) d)))
                            (abs (- (ldb (byte 8 8) c) (ldb (byte 8 8) d)))
                            (abs (- (ldb (byte 8 0) c) (ldb (byte 8 0) d)))))

(defun pattern (w h format)
  "Blocks of colour on a grey: something whose magnification is easy to get wrong."
  (let ((fb (glass:make-framebuffer w h #x808080 format)))
    (glass:fb-rect fb 2 2 6 4 #xff0000)
    (glass:fb-rect fb 9 1 5 7 #x00c040)
    (glass:fb-rect fb 1 8 12 3 #x2040ff)
    (glass:fb-put fb 15 10 #xffffff)
    fb))

;;; ---- the WM's magnified blit (BLIT-FB-SCALED) and FB-BLIT-SCALED-REGION --------------------

(format t "~&== magnified blits~%")
(dolist (scale '(2 3 3/2))
  (let ((sx (pattern 17 12 :xrgb)) (sy (pattern 17 12 :i420))
        (dx (glass:make-framebuffer 64 48 #x101010 :xrgb))
        (dy (glass:make-framebuffer 64 48 #x101010 :i420)))
    (glass:with-fb-clip (dx 5 3 40 30) (glass.wm::blit-fb-scaled sx 3 2 dx scale))
    (glass:with-fb-clip (dy 5 3 40 30) (glass.wm::blit-fb-scaled sy 3 2 dy scale))
    (check (format nil "BLIT-FB-SCALED x~a, clipped: the reference's luma exactly" scale)
           (zerop (luma-stats dx dy)))))
(let ((sx (pattern 17 12 :xrgb)) (sy (pattern 17 12 :i420))
      (dx (glass:make-framebuffer 40 30 #x101010 :xrgb))
      (dy (glass:make-framebuffer 40 30 #x101010 :i420)))
  (glass:fb-blit-scaled-region dx sx 2 3 2 9 7)
  (glass:fb-blit-scaled-region dy sy 2 3 2 9 7)
  (check "FB-BLIT-SCALED-REGION x2: the reference's luma exactly" (zerop (luma-stats dx dy)))
  (check "...and nothing outside the region"
         (and (= (yplane dy 0 0) (luma #x101010)) (= (yplane dy 39 29) (luma #x101010))))
  (check "...colour in a block well inside a rectangle"
         (<= (chan-diff (glass:fb-get dy 8 7) #xff0000) 6)))
(let ((sx (pattern 17 12 :xrgb)) (sy (pattern 17 12 :i420))
      (dx (glass:make-framebuffer 40 30 #x101010 :xrgb))
      (dy (glass:make-framebuffer 40 30 #x101010 :i420)))
  (glass:fb-blit-scaled dx sx 1 1 2)
  (glass:fb-blit-scaled dy sy 1 1 2)
  (check "FB-BLIT-SCALED x2 :I420 (row path): the reference's luma exactly" (zerop (luma-stats dx dy))))

;;; ---- mixed formats: an :XRGB program on an :I420 desk -------------------------------------

(format t "~&== :XRGB into :I420~%")
(let ((sx (pattern 17 12 :xrgb))
      (dx (glass:make-framebuffer 30 20 #x101010 :xrgb))
      (dy (glass:make-framebuffer 30 20 #x101010 :i420)))
  (glass:fb-blit-clipped dx sx 5 3)
  (glass:fb-blit-clipped dy sx 5 3)
  (check "FB-BLIT-CLIPPED :XRGB into :I420: the reference's luma exactly" (zerop (luma-stats dx dy)))
  (check "...colour inside a block of one colour" (<= (chan-diff (glass:fb-get dy 8 6) #xff0000) 6))
  (glass.wm::blit-fb sx 4 4 dy)
  (check "BLIT-FB (the WM's) takes mixed formats too" (= (yplane dy 6 6) (luma #xff0000))))

;;; ---- FB-XRGB-VIEW: what the RFB encoder reads ---------------------------------------------

(format t "~&== the RFB encoder's view~%")
(let* ((fb (pattern 17 12 :i420)) (v (glass:fb-xrgb-view fb)) (ok t))
  (check "an :XRGB view of the same size" (and (eq (glass:fb-format v) :xrgb) (= (glass:fb-width v) 17)))
  (dotimes (y 12) (dotimes (x 17) (unless (= (glass:fb-get v x y) (glass:fb-get fb x y)) (setf ok nil))))
  (check "its pixels are FB-GET's" ok)
  (glass:fb-rect fb 0 0 4 4 #x00ffff)
  (let ((v2 (glass:fb-xrgb-view fb '(0 0 2 2))))
    (check "the same view again" (eq v v2))
    (check "the region converted" (= (glass:fb-get v 1 1) (glass:fb-get fb 1 1)))
    (check "outside it, not yet" (/= (glass:fb-get v 3 3) (glass:fb-get fb 3 3)))
    (glass:fb-xrgb-view fb '(0 0 17 12))
    (check "...until it is named" (= (glass:fb-get v 3 3) (glass:fb-get fb 3 3))))
  (glass:fb-resize fb 20 14)
  (check "a new size, a new view converted whole"
         (let ((v3 (glass:fb-xrgb-view fb '(0 0 1 1))))
           (and (= (glass:fb-width v3) 20) (= (glass:fb-get v3 19 13) (glass:fb-get fb 19 13)))))
  (let ((x (glass:make-framebuffer 4 4 0 :xrgb))) (check ":XRGB is its own view" (eq x (glass:fb-xrgb-view x)))))

;;; ---- FB-PUT-RGB8: a scribe/gesso canvas ----------------------------------------------------

(format t "~&== FB-PUT-RGB8~%")
(let* ((pw 13) (ph 9)
       (px (make-array (* 3 pw ph) :element-type '(unsigned-byte 8)))
       (dx (glass:make-framebuffer 20 16 #x101010 :xrgb)) (dy (glass:make-framebuffer 20 16 #x101010 :i420)))
  (dotimes (i (length px)) (setf (aref px i) (mod (* i 37) 256)))
  (dotimes (j 4) (dotimes (i 4) (let ((o (* 3 (+ (* (+ 4 j) pw) (+ 6 i)))))
                                  (setf (aref px o) 255 (aref px (+ o 1)) 0 (aref px (+ o 2)) 0))))
  (glass:fb-put-rgb8 dx px pw ph 3 -1)
  (glass:fb-put-rgb8 dy px pw ph 3 -1)
  (check "FB-PUT-RGB8 :XRGB: the bytes packed"
         (let ((o (* 3 (+ (* 2 pw) 1)))) (= (glass:fb-get dx 4 1) (logior (ash (aref px o) 16) (ash (aref px (1+ o)) 8) (aref px (+ 2 o))))))
  (check "FB-PUT-RGB8 :I420: the reference's luma exactly" (zerop (luma-stats dx dy)))
  (check "...a red 2x2 block is red" (<= (chan-diff (glass:fb-get dy 10 4) #xff0000) 6))
  (check "...and clipped (nothing past it)" (= (yplane dy 19 15) (luma #x101010))))

;;; ---- per-surface formats: a Y'CbCr surface on an X8R8G8B8 desk ------------------------------

(format t "~&== an :I420 surface on an :XRGB desk~%")
(defun same-as-get (dst src dx dy x0 y0 x1 y1 &optional (scale 1))
  "Every pixel of DST in the box is SRC's FB-GET at its (magnified) place."
  (let ((ok t) (sw (glass:fb-width src)) (sh (glass:fb-height src)))
    (loop for ty from y0 below y1
          do (loop for tx from x0 below x1
                   do (let ((sx (min (1- sw) (floor (* (- tx dx) sw) (round (* sw scale)))))
                            (sy (min (1- sh) (floor (* (- ty dy) sh) (round (* sh scale))))))
                        (unless (= (glass:fb-get dst tx ty) (glass:fb-get src sx sy)) (setf ok nil)))))
    ok))
(let ((src (pattern 17 12 :i420)))
  (let ((d (glass:make-framebuffer 40 30 #x101010 :xrgb)))
    (glass:fb-blit-clipped d src 5 3)
    (check "FB-BLIT-CLIPPED :I420 into :XRGB: FB-GET's pixels" (same-as-get d src 5 3 5 3 22 15))
    (check "...the rest untouched" (= (glass:fb-get d 0 0) #x101010)))
  (let ((d (glass:make-framebuffer 40 30 #x101010 :xrgb)))
    (glass:with-fb-clip (d 6 4 10 8) (glass.wm::blit-fb src 5 3 d))
    (check "BLIT-FB, clipped: inside the clip" (same-as-get d src 5 3 6 4 16 12))
    (check "...and nothing outside it" (= (glass:fb-get d 5 3) #x101010)))
  (dolist (scale '(2 3/2))
    (let ((d (glass:make-framebuffer 64 48 #x101010 :xrgb)))
      (glass:with-fb-clip (d 4 3 40 30) (glass.wm::blit-fb-scaled src 3 2 d scale))
      (check (format nil "BLIT-FB-SCALED x~a :I420 into :XRGB, clipped: FB-GET's pixels" scale)
             (same-as-get d src 3 2 4 3 (min 44 (+ 3 (round (* 17 scale)))) (min 33 (+ 2 (round (* 12 scale)))) scale))))
  (let* ((calls 0) (d (glass:make-framebuffer 40 30 0 :xrgb)))
    (let ((glass:*i420-row-xrgb-hook* (lambda (&rest args) (declare (ignore args)) (incf calls) nil)))
      (glass:fb-blit-clipped d src 0 0))
    (check "a platform's row hook is asked for each row (and NIL falls back)"
           (and (= calls 12) (same-as-get d src 0 0 0 0 17 12)))))
(let* ((pw 20) (ph 10)
       (ys (make-array (* pw ph) :element-type '(unsigned-byte 8)))
       (us (make-array (* 10 5) :element-type '(unsigned-byte 8)))
       (vs (make-array (* 10 5) :element-type '(unsigned-byte 8)))
       (dy (glass:make-framebuffer 30 20 0 :i420)) (dx (glass:make-framebuffer 30 20 0 :xrgb)) (ok t))
  (dotimes (i (length ys)) (setf (aref ys i) (mod (* i 13) 256)))
  (dotimes (i (length us)) (setf (aref us i) (mod (* i 29) 256) (aref vs i) (mod (* i 71) 256)))
  ;; 1:1 at an even column: both sample the picture's own chroma, so FB-GET of the :I420 one is
  ;; exactly what the :XRGB one must hold
  (glass:fb-blit-yuv dy 2 2 pw ph ys us vs pw ph pw 10)
  (glass:fb-blit-yuv dx 2 2 pw ph ys us vs pw ph pw 10)
  (loop for y from 2 below 12
        do (loop for x from 2 below 22
                 do (unless (= (glass:fb-get dx x y) (glass:fb-get dy x y)) (setf ok nil))))
  (check "...and nothing outside it" (= (glass:fb-get dx 1 1) 0))
  (check "FB-BLIT-YUV into :XRGB (a video preview in an X8R8G8B8 window): the picture's luma" ok))
(let* ((screen (glass:make-framebuffer 400 300 #x1E2530 :xrgb))
       (wm (glass.wm:make-wm screen)))
  (glass.wm:wm-register-app wm "Video" (lambda (fb) (glass:fb-fill fb #xff0000)
                                         (values nil nil (lambda () nil)))
                            :width 120 :height 80 :format :i420)
  (glass.wm:wm-register-app wm "Plain" (lambda (fb) (glass:fb-fill fb #x00ff00) (values nil nil (lambda () nil)))
                            :width 80 :height 60)
  (let ((v (glass.wm:wm-open wm "Video")) (p (glass.wm:wm-open wm "Plain")))
    (glass.wm:wm-tick wm)
    (check "WM-REGISTER-APP :FORMAT :I420 gives the window an :I420 surface"
           (eq (glass:fb-format (glass.wm::surf-fb v)) :i420))
    (check "...and the others the desk's" (eq (glass:fb-format (glass.wm::surf-fb p)) :xrgb))
    (check "the :I420 window reaches the :XRGB screen red"
           (<= (chan-diff (glass:fb-get screen (+ (glass.wm::surf-x v) 3) (+ (glass.wm::surf-y v) 70)) #xff0000) 4))))

;;; ---- FB-BLEND ----------------------------------------------------------------------------

(format t "~&== FB-BLEND~%")
(let ((dx (glass:make-framebuffer 8 8 #x202020 :xrgb)) (dy (glass:make-framebuffer 8 8 #x202020 :i420)))
  (dotimes (y 4) (dotimes (x 4) (glass:fb-blend dx (+ 2 x) (+ 2 y) #xe0e040 4096) (glass:fb-blend dy (+ 2 x) (+ 2 y) #xe0e040 4096)))
  (check "full coverage: the colour's luma" (= (yplane dy 3 3) (luma #xe0e040)))
  (check "a 2x2 block all covered takes the colour" (<= (chan-diff (glass:fb-get dy 2 2) #xe0e040) 6))
  (glass:fb-blend dy 0 0 #xffffff 2048)
  (check "half coverage: luma half way" (<= (abs (- (yplane dy 0 0) (round (+ (luma #x202020) (luma #xffffff)) 2))) 1))
  (glass:fb-blend dy 99 0 #xffffff 4096)
  (check "out of bounds: nothing" t))

;;; ---- the terminal ------------------------------------------------------------------------

(format t "~&== the terminal~%")
(flet ((term (format)
         (let* ((glass:*default-fb-format* format)
                (tm (glass-term::make-terminal :cols 20 :rows 3 :ppem 14 :pty (lambda (s) s) :nerd-font nil)))
           (loop for c across (format nil "Hello, ~c[31mred~c[0m world" #\Esc #\Esc)
                 do (glass-term::feed-cp tm (char-code c)))
           (glass-term::render tm)
           (glass-term::terminal-fb tm))))
  (let ((rx (term :xrgb)) (ry (term :i420)))
    (check "the terminal's surface is :I420 on an :I420 desk" (eq (glass:fb-format ry) :i420))
    (multiple-value-bind (m mean) (luma-stats rx ry)
      (format t "~&    terminal luma: max diff ~d, mean ~,2f~%" m mean)
      (check "its glyphs track the reference (mean luma diff < 3)" (< mean 3))
      (check "it drew something" (> (count-if (lambda (v) (> v 120)) (glass:fb-y ry)) 50))))
  (let ((dx (glass:make-framebuffer 30 20 0 :xrgb)) (dy (glass:make-framebuffer 30 20 0 :i420)))
    (glass-term::blit-image (pattern 17 12 :xrgb) 3 2 dx)
    (glass-term::blit-image (pattern 17 12 :i420) 3 2 dy)
    (check "BLIT-IMAGE (a sixel) :I420: the reference's luma" (zerop (luma-stats dx dy)))))

;;; ---- the station clock -------------------------------------------------------------------

(format t "~&== the station clock~%")
(flet ((clock (format)
         (let* ((fb (glass:make-framebuffer 160 160 0 format)) (boxes 0))
           (multiple-value-bind (a b dirty-p)
               (glass.desk::station-clock-app fb :damage (lambda (&rest box) (declare (ignore box)) (incf boxes)))
             (declare (ignore a b))
             (funcall dirty-p))
           (list fb boxes)))
       ;; no hand within two pixels: one goes over any given place, the second hand every minute
       (plain-p (fb x y)
         (loop for j from -2 to 2
               always (loop for i from -2 to 2 always (> (luma (glass:fb-get fb (+ x i) (+ y j))) 225)))))
  ;; both in one second: the clock reads the wall clock
  (destructuring-bind ((rx nx) (ry ny))
      (loop for at = (get-universal-time) for pair = (list (clock :xrgb) (clock :i420))
            until (= at (get-universal-time)) finally (return pair))
    (check "an :I420 clock reports its damage as the :XRGB one does" (= nx ny))
    (multiple-value-bind (m mean) (luma-stats rx ry)
      (format t "~&    clock luma: max diff ~d, mean ~,2f~%" m mean)
      (check "the dial is the reference's (mean luma diff < 1)" (< mean 1)))   ; the same drawing, converted
    (let ((at (loop for y from 30 to 130 by 5
                    thereis (loop for x from 30 to 130 by 5
                                  when (and (plain-p rx x y) (plain-p ry x y)) return (cons x y)))))
      (check "the face is as white where no hand is"
             (and at (<= (chan-diff (glass:fb-get ry (car at) (cdr at)) (glass:fb-get rx (car at) (cdr at))) 8))))))

(format t "~&YUV-APPS: ~:[~d FAILED~;all passed~]~%" (zerop *fails*) *fails*)
(uiop:quit (if (zerop *fails*) 0 1))
