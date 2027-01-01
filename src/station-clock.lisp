;;;; station-clock.lisp — a railway station clock: the second hand sweeps smoothly with the
;;;; seconds to the 58.5 s mark, stops there, then runs fast through the last 1.5 s of the dial to
;;;; reach twelve as the minute turns, and the minute hand steps on as it sets off again.
;;;;
;;;; Made to be watched at the display's own rate: it is dirty every frame the second hand moves,
;;;; so a 120 Hz desk redraws it 120 times a second, and any hitch in the desk's loop shows as a
;;;; stutter in the sweep.
;;;;
;;;; The dial is drawn once (and again on a resize) into FACE; a frame copies FACE into the
;;;; window and draws the three hands over it.  The hands are convex polygons and discs filled
;;;; with coverage anti-aliasing in FIXNUM arithmetic only -- 1/16-pixel coordinates, unit
;;;; normals scaled by 4096 -- and only along each row's span of the shape, so a frame is a few
;;;; thousand pixels of integer work besides the copy.  (Floating point here would box on modus:
;;;; a double per operation per pixel.)  The hands' sines and cosines are integer CORDIC too
;;;; (%SC-DIR), so a frame allocates nothing but the sweep's one NUM * 2^20.

(in-package :glass.desk)

(defconstant +sc-sub+ 16 "Subpixel units to a pixel.")
(defconstant +sc-one+ 4096 "A unit normal's length.")

(declaim (inline %sc-div255))
(defun %sc-div255 (x)
  "(FLOOR X 255) for 0 <= X <= 255*255+127, by shifts (checked exhaustively): a blend divides three
   times a pixel, and a CPU with no divide instruction does each in a loop."
  (declare (fixnum x))
  (ash (+ x 1 (ash x -8)) -8))

(defun %sc-blend (px i color a)
  "Pixel I of PX, COLOR over it at coverage A (0-255)."
  (declare (optimize (speed 3) (safety 0)) (type (simple-array (unsigned-byte 32) (*)) px) (fixnum i a color))
  (if (>= a 255)
      (setf (aref px i) color)
      (when (> a 0)
        (let* ((bg (aref px i)) (na (- 255 a)))
          (declare (fixnum bg na))
          (setf (aref px i)
                (logior (ash (%sc-div255 (+ (* (ldb (byte 8 16) bg) na) (* (ldb (byte 8 16) color) a) 127)) 16)
                        (ash (%sc-div255 (+ (* (ldb (byte 8 8) bg) na) (* (ldb (byte 8 8) color) a) 127)) 8)
                        (%sc-div255 (+ (* (ldb (byte 8 0) bg) na) (* (ldb (byte 8 0) color) a) 127))))))))


;;; The pixel loops (%SC-POLYGON, %SC-DISC, %SC-BLEND) are (SAFETY 0): every index is clipped to the
;;; framebuffer and every quantity is a declared fixnum, so the checks only cost -- on modus an
;;; overflow path at each add and index (a Psion: half of a frame).
;;; NOTHING HERE ALLOCATES A FRAME: points and edges are scratch fixnum vectors made with the window,
;;; and only FLOOR divides (modus's CEILING and ISQRT allocate on fixnums; FLOOR does not).  A clock
;;; that made 100 KB of garbage a frame brought the desk's collector round every few seconds.

(declaim (inline %sc-ceil))
(defun %sc-ceil (a b)
  "CEILING of A by a positive B, by FLOOR."
  (declare (fixnum a b))
  (- (floor (- a) b)))

(defun %sc-isqrt (n)
  "ISQRT of a non-negative fixnum N, by Newton's method in fixnums."
  (declare (fixnum n))
  (if (< n 2)
      n
      (let ((x (ash 1 (ash (1+ (integer-length n)) -1))))   ; at or above the root
        (declare (fixnum x))
        (loop (let ((y (ash (+ x (floor n x)) -1)))
                (declare (fixnum y))
                (when (>= y x) (return x))
                (setf x y))))))

(defun make-sc-scratch ()
  "Points (four, X Y each) and edges (four, NX NY C each, then six for each edge's row stepping) for
   one polygon at a time."
  (cons (make-array 8 :element-type 'fixnum :initial-element 0)
        (make-array 36 :element-type 'fixnum :initial-element 0)))

(defun %sc-polygon (fb pts n color ev)
  "Fill the convex polygon of the N points in PTS (X Y ..., 1/16 pixels) with COLOR, anti-aliased.
   EV is scratch for its edges, 3N fixnums.  (values X0 Y0 X1 Y1): the pixels it may have touched,
   inclusive, clipped to FB."
  (declare (optimize (speed 3) (safety 0)) (type (simple-array fixnum (*)) pts ev) (fixnum n color))
  (let ((cx 0) (cy 0)
        (minx most-positive-fixnum) (maxx most-negative-fixnum)
        (miny most-positive-fixnum) (maxy most-negative-fixnum))
    (declare (fixnum cx cy minx maxx miny maxy))
    (dotimes (i n)
      (let ((x (aref pts (* 2 i))) (y (aref pts (1+ (* 2 i)))))
        (incf cx x) (incf cy y)
        (setf minx (min minx x) maxx (max maxx x) miny (min miny y) maxy (max maxy y))))
    (setf cx (floor cx n) cy (floor cy n))
    ;; each edge as NX NY C: inside where NX*X + NY*Y <= C*4096, (NX,NY) the outward unit normal
    (dotimes (i n)
      (let* ((j (if (= (1+ i) n) 0 (1+ i)))
             (ax (aref pts (* 2 i))) (ay (aref pts (1+ (* 2 i))))
             (dx (- (aref pts (* 2 j)) ax)) (dy (- (aref pts (1+ (* 2 j))) ay))
             (len (max 1 (%sc-isqrt (+ (* dx dx) (* dy dy)))))
             (nx (floor (* dy +sc-one+) len)) (ny (floor (* (- dx) +sc-one+) len))
             (c (floor (+ (* nx ax) (* ny ay)) +sc-one+)))
        (declare (fixnum j ax ay dx dy len nx ny c))
        (when (> (- (floor (+ (* nx cx) (* ny cy)) +sc-one+) c) 0)   ; outward: the centre is inside
          (setf nx (- nx) ny (- ny) c (- c)))
        (setf (aref ev (* 3 i)) nx (aref ev (+ 1 (* 3 i))) ny (aref ev (+ 2 (* 3 i))) c)))
    (let* ((w (glass:fb-width fb)) (h (glass:fb-height fb)) (px (glass:fb-pixels fb))
           (y0 (max 0 (1- (floor miny +sc-sub+)))) (y1 (min (1- h) (1+ (%sc-ceil maxy +sc-sub+))))
           (xl (max 0 (1- (floor minx +sc-sub+)))) (xr (min (1- w) (1+ (%sc-ceil maxx +sc-sub+)))))
      (declare (type (simple-array (unsigned-byte 32) (*)) px) (fixnum w h y0 y1 xl xr))
      ;; FOUR EDGES, UNROLLED (the hands are bars).  With K a loop variable every (AREF EV (* 3 K))
      ;; was a checked multiply, every sum a checked add -- ~150 instructions an edge a pixel on
      ;; modus's ARM; with literal indices each is one load.  EV[12 + 6K ..]: edge K's row stepping.
      ;; Each edge's two row quotients -- R = (C+16)*4096 - NY*PY for the span and Q = (C-8)*4096 -
      ;; NY*PY for the interior, by |NX| -- step EXACTLY from row to row instead of dividing: PY grows
      ;; by 16, so R and Q fall by D = 16*NY, and floor(R/A) falls by floor(D/A) or one more, as the
      ;; remainder says.  A division a row an edge was a tenth of a frame on a CPU with no divide
      ;; instruction (a Psion's ARM710T).
      (unless (= n 4) (error "%SC-POLYGON: ~D points; it fills quadrilaterals" n))
      (macrolet ((each-edge (&body body)
                   ;; BODY four times, K a literal 0..3 in each copy
                   `(progn ,@(loop for kk below 4
                                   collect `(symbol-macrolet ((k ,kk)) ,@body))))
                 (ev-nx () `(aref ev (* 3 k)))
                 (ev-ny () `(aref ev (+ 1 (* 3 k))))
                 (ev-c () `(aref ev (+ 2 (* 3 k))))
                 (ev-st (i) `(aref ev (+ 12 (* 6 k) ,i))))
        (let ((py0 (+ (* y0 +sc-sub+) 8)))
          (declare (fixnum py0))
          (each-edge
            (let ((nx (ev-nx)) (ny (ev-ny)) (c (ev-c)))
              (declare (fixnum nx ny c))
              (unless (zerop nx)
                (let ((a (abs nx)))
                  (declare (fixnum a))
                  (multiple-value-bind (f m) (floor (- (* (+ c +sc-sub+) +sc-one+) (* ny py0)) a)
                    (setf (ev-st 0) f (ev-st 1) m))
                  (multiple-value-bind (f m) (floor (- (* (- c 8) +sc-one+) (* ny py0)) a)
                    (setf (ev-st 2) f (ev-st 3) m))
                  (multiple-value-bind (f m) (floor (* +sc-sub+ ny) a)
                    (setf (ev-st 4) f (ev-st 5) m)))))))
        (macrolet ((fringe (from to)
                     ;; each edge's NX*PX + NY*PY steps by 16*NX a pixel (a trusted add at SAFETY 0),
                     ;; and (ASH S -12) - C is the pixel's distance outside the edge, as ever
                     `(let* ((pxx (+ (* ,from +sc-sub+) 8))
                             (s0 (+ (* (aref ev 0) pxx) (* (aref ev 1) py)))
                             (s1 (+ (* (aref ev 3) pxx) (* (aref ev 4) py)))
                             (s2 (+ (* (aref ev 6) pxx) (* (aref ev 7) py)))
                             (s3 (+ (* (aref ev 9) pxx) (* (aref ev 10) py)))
                             (t0 (* (aref ev 0) +sc-sub+)) (t1 (* (aref ev 3) +sc-sub+))
                             (t2 (* (aref ev 6) +sc-sub+)) (t3 (* (aref ev 9) +sc-sub+))
                             (c0 (aref ev 2)) (c1 (aref ev 5)) (c2 (aref ev 8)) (c3 (aref ev 11)))
                        (declare (type (signed-byte 28) s0 s1 s2 s3)
                                 (type (signed-byte 20) t0 t1 t2 t3 c0 c1 c2 c3) (fixnum pxx))
                        (loop for x fixnum from ,from to ,to do
                          (let ((dmax (- (ash s0 -12) c0)) (d (- (ash s1 -12) c1)))
                            (declare (type (signed-byte 21) dmax d))
                            (when (> d dmax) (setq dmax d))
                            (setq d (- (ash s2 -12) c2)) (when (> d dmax) (setq dmax d))
                            (setq d (- (ash s3 -12) c3)) (when (> d dmax) (setq dmax d))
                            (%sc-blend px (+ x (* y w)) color (max 0 (min 255 (* (- 8 dmax) 16)))))
                          (setq s0 (+ s0 t0) s1 (+ s1 t1) s2 (+ s2 t2) s3 (+ s3 t3))))))
          (loop for y fixnum from y0 to y1 do
            (let ((py (+ (* y +sc-sub+) 8)) (lo xl) (hi xr) (ilo 0) (ihi 0))
              (declare (fixnum py lo hi ilo ihi))
              ;; the row's span (every edge's half-plane, widened by a pixel for the fringe), then its
              ;; INTERIOR: pixels a full pixel inside every edge, which the blend would set to COLOR
              ;; outright -- filled at once.  Conservative (NX*PX + NY*PY <= (C-8)*4096 for every edge,
              ;; so the coverage is 255 there), so the picture is unchanged.
              (each-edge
                (let ((nx (ev-nx)))
                  (declare (fixnum nx))
                  (cond ((> nx 0) (setf hi (min hi (ash (- (ev-st 0) 8) -4))))
                        ;; R/NX rounded up, NX negative: -(R/-NX) rounded down
                        ((< nx 0) (setf lo (max lo (%sc-ceil (- (- (ev-st 0)) 8) +sc-sub+))))
                        ((< (- (* (+ (ev-c) +sc-sub+) +sc-one+) (* (ev-ny) py)) 0)
                         (setf hi -1)))))
              (setf ilo lo ihi hi)
              (each-edge
                (let ((nx (ev-nx)))
                  (declare (fixnum nx))
                  (cond ((> nx 0) (setf ihi (min ihi (ash (- (ev-st 2) 8) -4))))
                        ((< nx 0) (setf ilo (max ilo (%sc-ceil (- (- (ev-st 2)) 8) +sc-sub+))))
                        ((< (- (* (- (ev-c) 8) +sc-one+) (* (ev-ny) py)) 0)
                         (setf ihi -1)))))
              (if (> ilo ihi)
                  (fringe lo hi)
                  (progn
                    (fringe lo (1- ilo))
                    (let ((a (+ ilo (* y w))) (e (+ ihi 1 (* y w))))
                      (declare (fixnum a e))
                      ;; a short span by hand: FILL's argument checks cost more than a few pixels
                      (if (< (- e a) 256)
                          (loop for i fixnum from a below e do (setf (aref px i) color))
                          (fill px color :start a :end e)))
                    (fringe (1+ ihi) hi)))
              ;; the next row's quotients
              (each-edge
                (let ((nx (ev-nx)))
                  (declare (fixnum nx))
                  (unless (zerop nx)
                    (let ((a (abs nx)) (dq (ev-st 4)) (dr (ev-st 5)))
                      (declare (fixnum a dq dr))
                      (let ((m (- (ev-st 1) dr)) (f (- (ev-st 0) dq)))
                        (declare (fixnum m f))
                        (when (< m 0) (setf m (+ m a) f (- f 1)))
                        (setf (ev-st 0) f (ev-st 1) m))
                      (let ((m (- (ev-st 3) dr)) (f (- (ev-st 2) dq)))
                        (declare (fixnum m f))
                        (when (< m 0) (setf m (+ m a) f (- f 1)))
                        (setf (ev-st 2) f (ev-st 3) m))))))))))
      (values xl y0 xr y1))))

(defun %sc-disc (fb cx cy r color)
  "Fill the disc of radius R at (CX,CY), all in 1/16 pixels, with COLOR, anti-aliased: the fringe's
   distance from the rim taken from the squared distance, (D^2 - R^2) / 2R, with no root a pixel.
   (values X0 Y0 X1 Y1): the pixels it may have touched, inclusive, clipped to FB."
  (declare (optimize (speed 3) (safety 0)) (fixnum cx cy r color))
  (let* ((w (glass:fb-width fb)) (h (glass:fb-height fb)) (px (glass:fb-pixels fb))
         (r1 (+ r +sc-sub+)) (rin (max 0 (- r 8)))
         (in2 (* rin rin)) (out2 (* (+ r 8) (+ r 8))) (r2 (* r r)) (2r (max 1 (* 2 r)))
         (y0 (max 0 (floor (- cy r1) +sc-sub+))) (y1 (min (1- h) (%sc-ceil (+ cy r1) +sc-sub+))))
    (declare (type (simple-array (unsigned-byte 32) (*)) px) (fixnum w h r1 rin in2 out2 r2 2r y0 y1))
    (loop for y fixnum from y0 to y1 do
      (let* ((dy (- (+ (* y +sc-sub+) 8) cy))
             (span (- (* r1 r1) (* dy dy))))
        (declare (fixnum dy span))
        (when (> span 0)
          (let* ((half (%sc-isqrt span))
                 (lo (max 0 (floor (- cx half) +sc-sub+)))
                 (hi (min (1- w) (%sc-ceil (+ cx half) +sc-sub+))))
            (declare (fixnum half lo hi))
            (loop for x fixnum from lo to hi do
              (let* ((dx (- (+ (* x +sc-sub+) 8) cx))
                     (d2 (+ (* dx dx) (* dy dy))))
                (declare (fixnum dx d2))
                (cond ((<= d2 in2) (%sc-blend px (+ x (* y w)) color 255))
                      ((< d2 out2)
                       (let ((dd (floor (- d2 r2) 2r)))
                         (declare (fixnum dd))
                         (%sc-blend px (+ x (* y w)) color (max 0 (min 255 (* (- 8 dd) 16)))))))))))))
    (values (max 0 (floor (- cx r1) +sc-sub+)) y0 (min (1- w) (%sc-ceil (+ cx r1) +sc-sub+)) y1)))

(defun %sc-bar (fb cx cy sn cs from to w-in w-out color scratch)
  "A hand: a bar along the direction (SN, CS) -- sine and cosine of its angle clockwise from twelve,
   times 65536 -- from FROM to TO out of (CX,CY), W-IN wide at FROM and W-OUT at TO; all fixnums, the
   lengths in 1/16 pixels.  SCRATCH is MAKE-SC-SCRATCH's."
  (declare (fixnum cx cy sn cs from to w-in w-out color))
  (let* ((pts (car scratch))
         (ux sn) (uy (- cs))                        ; along, on a screen whose y grows down
         (ax (+ cx (floor (* from ux) 65536))) (ay (+ cy (floor (* from uy) 65536)))
         (bx (+ cx (floor (* to ux) 65536))) (by (+ cy (floor (* to uy) 65536)))
         ;; across, half the width: (-UY, UX) / 2
         (ix (floor (* (- uy) w-in) 131072)) (iy (floor (* ux w-in) 131072))
         (ox (floor (* (- uy) w-out) 131072)) (oy (floor (* ux w-out) 131072)))
    (declare (type (simple-array fixnum (*)) pts) (fixnum ux uy ax ay bx by ix iy ox oy))
    (setf (aref pts 0) (+ ax ix) (aref pts 1) (+ ay iy)
          (aref pts 2) (+ bx ox) (aref pts 3) (+ by oy)
          (aref pts 4) (- bx ox) (aref pts 5) (- by oy)
          (aref pts 6) (- ax ix) (aref pts 7) (- ay iy))
    (%sc-polygon fb pts 4 color (cdr scratch))))

(defparameter +sc-atans+
  (make-array 24 :element-type 'fixnum
                 :initial-contents '(33554432 19808338 10466182 5312797 2666708 1334654 667490 333765
                                     166885 83443 41722 20861 10430 5215 2608 1304 652 326 163 81 41
                                     20 10 5))
  "atan(2^-i) for CORDIC, in units of which a right angle is 2^26.")

(defun %sc-turn-20 (num den)
  "(FLOOR (* NUM 2^20) DEN) for 0 <= NUM, 0 < DEN < 2^20, by long division in 9, 9 and 2 bits, so
   nothing passes 2^29: (* NUM 2^20) for a sweep's millionths is a bignum on a 30-bit image."
  (declare (fixnum num den))
  (if (>= den 1048576)
      (floor (* num 1048576) den)
      (multiple-value-bind (q1 r1) (floor (* num 512) den)
        (multiple-value-bind (q2 r2) (floor (* r1 512) den)
          (+ (ash q1 11) (ash q2 2) (floor (* r2 4) den))))))

(defun %sc-dir (num den)
  "(values SN CS): the sine and cosine of the angle NUM/DEN of a turn, times 65536, rounded.  In
   fixnums, by CORDIC: no float at all, so nothing boxes, and on a machine with no FPU (a Psion's
   ARM710T, a 68LC040) no soft-float SIN -- which was 75% of every frame there.  The angle goes to
   2^20 steps a turn, the quarter it is in is taken off, and 24 rotations in a 2^24 scale leave
   the pair within 1 of SBCL's (ROUND (* 65536 (SIN A))) over every 1/60, 1/720 and a seventh of
   the 1/1000000 turns.  Every intermediate fits 30 bits."
  (declare (fixnum num den))
  (let* ((a (mod (%sc-turn-20 num den) 1048576))
         (q (ash a -18))
         (z (ash (logand a 262143) 8))                  ; a right angle = 2^26
         (x 10188014) (y 0)                             ; the CORDIC gain's inverse, 2^24 scale
         (atans +sc-atans+))
    (declare (fixnum a q z x y) (type (simple-array fixnum (24)) atans))
    (dotimes (i 24)
      (let ((dx (ash y (- i))) (dy (ash x (- i))) (dz (aref atans i)))
        (declare (fixnum dx dy dz))
        (if (>= z 0)
            (setf x (- x dx) y (+ y dy) z (- z dz))
            (setf x (+ x dx) y (- y dy) z (+ z dz)))))
    (let ((s (ash (+ y 128) -8)) (c (ash (+ x 128) -8)))
      (declare (fixnum s c))
      (case q
        (0 (values s c))
        (1 (values c (- s)))
        (2 (values (- s) (- c)))
        (t (values (- c) s))))))

(defvar *station-clock-bg* #x282828
  "The colour around the dial, or a function of no arguments giving it: a desk's, whose looks change.  The dial itself
   is a railway's, black on white with a red second hand, wherever it hangs.")

(defun %sc-bg () (if (integerp *station-clock-bg*) *station-clock-bg* (funcall *station-clock-bg*)))

(defun %sc-draw-face (face)
  "The dial into FACE: a ring, the white face, sixty marks.  Its radius, 1/16 pixels."
  (glass:fb-fill face (%sc-bg))
  (let* ((w (glass:fb-width face)) (h (glass:fb-height face))
         (cx (* w 8)) (cy (* h 8))
         (rr (floor (* (min w h) +sc-sub+ 47) 100))       ; the ring's radius: 94% of the half-size
         (scratch (make-sc-scratch)))
    ;; proportions in thousandths of the radius: integers, so no float -- on a machine with no FPU
    ;; (a Nokia 105's ARM926, a Psion's ARM710T) each soft-float multiply and round of a literal
    ;; cost a tenth of a second, and the marks' 240 of them most of the clock's start-up
    (flet ((of (k) (round (* rr k) 1000)))
      (%sc-disc face cx cy rr #x505050)
      (%sc-disc face cx cy (floor (* rr 95) 100) #xfafafa)
      (let ((h0 (of 690)) (h1 (of 910)) (hw (of 75)) (m0 (of 850)) (m1 (of 910)) (mw (of 26)))
        (dotimes (i 60)
          (multiple-value-bind (sn cs) (%sc-dir i 60)
            (if (zerop (mod i 5))
                (%sc-bar face cx cy sn cs h0 h1 hw hw #x111111 scratch)
                (%sc-bar face cx cy sn cs m0 m1 mw mw #x111111 scratch))))))
    rr))

(defun %sc-wall-clock ()
  "A function answering the time now as (values UT MICROSECONDS): GET-UNIVERSAL-TIME's second and
   how far into it, its phase found by watching it change and carried between changes by the
   internal real clock -- all fixnums."
  (let ((base-ut nil) (base-irt 0) (last-ut (get-universal-time))
        (units internal-time-units-per-second))
    (lambda ()
      (let ((ut (get-universal-time)) (irt (get-internal-real-time)))
        (when (/= ut last-ut)
          ;; a second has just turned: anchor to it, or re-anchor if the carried phase is more than
          ;; 50 ms from the change just seen
          (setf last-ut ut)
          (multiple-value-bind (whole phase) (if base-ut (floor (- irt base-irt) units) (values 0 0))
            (when (or (null base-ut) (/= ut (+ base-ut whole))
                      (< (floor units 20) phase (- units (floor units 50))))
              (setf base-ut ut base-irt irt))))
        (if base-ut
            (multiple-value-bind (whole phase) (floor (- irt base-irt) units)
              (values (+ base-ut whole) (floor (* phase 1000000) units)))
            (values ut 0))))))

(defun %sc-restore (fb face box)
  "FACE's pixels over FB's inside BOX (x0 y0 x1 y1, inclusive), a row at a time.  A short row by
   hand: REPLACE's checks of its arguments cost more than a second hand's row of pixels (on modus,
   ~2000 instructions a call)."
  (let ((w (glass:fb-width fb)) (dst (glass:fb-pixels fb)) (src (glass:fb-pixels face))
        (n (+ (- (third box) (first box)) 1)))
    (declare (fixnum w n) (type (simple-array (unsigned-byte 32) (*)) dst src)
             (optimize (speed 3) (safety 0)))
    (loop for y fixnum from (second box) to (fourth box)
          do (let ((a (+ (* y w) (first box))))
               (declare (fixnum a))
               (if (< n 256)
                   (loop for i fixnum from a below (+ a n) do (setf (aref dst i) (aref src i)))
                   (replace dst src :start1 a :end1 (+ a n) :start2 a))))))

;; THE SECOND HAND'S MINUTE, in microseconds: with the seconds to the 58.5 s mark, a stop there,
;; then the last 1.5 s of the dial in the minute's last half second, eased in and out (smoothstep)
(defconstant +sc-stop-at+ 58500000 "Where (and when) the second hand stops.")
(defconstant +sc-go-at+ 59500000 "When it sets off for twelve, arriving as the minute turns.")

(defun %sc-sweep (sec-us)
  "The second hand's place in millionths of a turn, SEC-US microseconds into the minute.
   Fixnums only: the products stay under 2^29 (a 30-bit image's fixnum)."
  (declare (fixnum sec-us))
  (cond ((< sec-us +sc-stop-at+) (floor sec-us 60))     ; 60 s a turn: 10^6 / 6*10^7
        ((< sec-us +sc-go-at+) (floor +sc-stop-at+ 60))
        (t (let* ((dash (- 60000000 +sc-go-at+))
                  (tt (min 256 (floor (* (- sec-us +sc-go-at+) 256) dash)))     ; 256ths of the dash
                  (e (floor (* tt tt (- 768 (* 2 tt))) 65536)))                 ; smoothstep, 256ths
             (declare (fixnum dash tt e))
             (+ (floor +sc-stop-at+ 60) (floor (* e (floor (- 60000000 +sc-stop-at+) 60)) 256))))))

(defun station-clock-app (out &key zone damage lean (second-hand t))
  "A railway station clock filling FB (register it DENSITY-AWARE, so it draws in screen pixels).
   ZONE, hours west of Greenwich as DECODE-UNIVERSAL-TIME takes it, or NIL for the Lisp's own.
   DAMAGE, if given, is called (X0 Y0 X1 Y1), inclusive pixels, for each region a frame changed, so
   a host that copies FB somewhere slow -- a Psion's 4-bit LCD -- copies those boxes, not the face.
   The hour and minute hands are drawn into BASE (the dial and them) once a minute; a frame puts
   BASE back where the second hand was and draws only the second hand, its disc and the hub --
   the order they always went on in, so the picture is the same.
   LEAN: no FACE buffer (the dial alone, a third of the clock's memory) -- BASE gets the dial drawn
   again where it would have been copied from FACE, once a minute; the same pixels, for a machine
   whose heap is a few hundred KB (the Nokia 105 in 1-2 MB).
   SECOND-HAND NIL: the hour and minute hands only, no red second hand, disc or hub -- the clock
   changes once a minute, so DIRTY-P is true once a minute: for a screen where every frame
   costs, an e-ink panel's refresh and its battery (the Kindle desks).
   AN :I420 OUT (a Y'CbCr desk): the clock draws into an X8R8G8B8 framebuffer of its own, its
   anti-aliasing and all, and converts into OUT only the boxes a frame changed."
  (let* ((yuv (eq (glass:fb-format out) :i420))
         (fb (if yuv (glass:make-framebuffer (glass:fb-width out) (glass:fb-height out) (%sc-bg) :xrgb) out))
         (face (unless lean (glass:make-framebuffer (glass:fb-width fb) (glass:fb-height fb) (%sc-bg) :xrgb)))
         (scratch (make-sc-scratch))
         (now (%sc-wall-clock))
         (rr 0) (geo nil)
         (shown-sweep -1) (shown-m -1) (shown-h -1)
         (base (glass:make-framebuffer (glass:fb-width fb) (glass:fb-height fb) (%sc-bg) :xrgb))
         (base-m -1) (base-h -1) (base-boxes '())  ; the hour and minute hands BASE holds, and where
         (shown-boxes :full)                 ; where the second hand is in FB, or :FULL: all to draw
         (decoded-ut nil) (ds 0) (dm 0) (dh 0))
    (labels ((layout ()
               ;; the hands' lengths and widths in 1/16 pixels, once a size
               (setf rr (%sc-draw-face (or face base))
                     ;; thousandths of the radius, integers (see %SC-DRAW-FACE)
                     geo (map '(simple-array fixnum (*)) (lambda (k) (round (* rr k) 1000))
                              '(-240 640 130 105           ; hour: from, to, wide at each end
                                -240 900 105 80            ; minute
                                -320 620 26 22             ; second
                                620 105 30))               ; the second hand's disc: at, radius; the hub
                     shown-sweep -1 shown-boxes :full)))
      (layout)
      (values nil nil
              ;; DIRTY-P: every frame the hands are somewhere new, the (X Y W H) that changed
              (lambda ()
                (multiple-value-bind (ut us) (funcall now)
                  ;; DECODE-UNIVERSAL-TIME once a second, not a frame: UT is a bignum on a 30-bit
                  ;; image, and decoding it was most of a frame's arithmetic there
                  (unless (eql ut decoded-ut)
                    (multiple-value-setq (ds dm dh) (if zone (decode-universal-time ut zone) (decode-universal-time ut)))
                    (setf decoded-ut ut))
                  (let ((s ds) (m dm) (h dh))
                    (let* ((sec-us (+ (* s 1000000) us))
                           (sweep (if second-hand (%sc-sweep sec-us) 0)))
                      (declare (fixnum sec-us sweep))
                      (unless (and (= sweep shown-sweep) (= m shown-m) (= h shown-h))
                        (setf shown-sweep sweep shown-m m shown-h h)
                        (let ((cx (* (glass:fb-width fb) 8)) (cy (* (glass:fb-height fb) 8)) (g geo) (red #xd01010)
                              (full (eq shown-boxes :full)) (refresh '()) (boxes '())
                              (ux0 most-positive-fixnum) (uy0 most-positive-fixnum) (ux1 -1) (uy1 -1))   ; all that changed
                          (declare (type (simple-array fixnum (*)) g) (fixnum ux0 uy0 ux1 uy1))
                          (macrolet ((box (form)
                                       `(multiple-value-bind (x0 y0 x1 y1) ,form
                                          (when (and (<= x0 x1) (<= y0 y1)) (push (list x0 y0 x1 y1) boxes)))))
                            ;; the hour and minute hands into BASE when they moved (or the first time)
                            (when (or full (/= m base-m) (/= h base-h))
                              (cond ((null face) (%sc-draw-face base))   ; LEAN: the dial again
                                    (full (replace (glass:fb-pixels base) (glass:fb-pixels face)))
                                    (t (dolist (b base-boxes) (%sc-restore base face b))))
                              (multiple-value-bind (sn cs) (%sc-dir (+ (* 60 (mod h 12)) m) 720)
                                (box (%sc-bar base cx cy sn cs (aref g 0) (aref g 1) (aref g 2) (aref g 3) #x111111 scratch)))
                              (multiple-value-bind (sn cs) (%sc-dir m 60)
                                (box (%sc-bar base cx cy sn cs (aref g 4) (aref g 5) (aref g 6) (aref g 7) #x111111 scratch)))
                              (setf refresh (append base-boxes boxes) base-boxes boxes boxes '() base-m m base-h h))
                            ;; FB: BASE back where the second hand was and where the others moved
                            (if full
                                (replace (glass:fb-pixels fb) (glass:fb-pixels base))
                                (dolist (b (append refresh shown-boxes)) (%sc-restore fb base b)))
                            ;; the second hand, its disc and the hub
                            (when second-hand
                              (multiple-value-bind (sn cs) (%sc-dir sweep 1000000)
                                (box (%sc-bar fb cx cy sn cs (aref g 8) (aref g 9) (aref g 10) (aref g 11) red scratch))
                                (box (%sc-disc fb (+ cx (floor (* (aref g 12) sn) 65536)) (- cy (floor (* (aref g 12) cs) 65536))
                                               (aref g 13) red)))
                              (box (%sc-disc fb cx cy (aref g 14) red))))
                          (flet ((changed (x0 y0 x1 y1)
                                   (setf ux0 (min ux0 x0) uy0 (min uy0 y0) ux1 (max ux1 x1) uy1 (max uy1 y1))
                                   (when yuv
                                     (glass:fb-xrgb-rect-i420 out fb 0 0 x0 y0 (1+ x1) (1+ y1)))
                                   (when damage (funcall damage x0 y0 x1 y1))))
                            (if full
                                (changed 0 0 (1- (glass:fb-width fb)) (1- (glass:fb-height fb)))
                                (dolist (b (append refresh shown-boxes boxes)) (apply #'changed b))))
                          (setf shown-boxes boxes)
                          (glass:fb-touch out)
                          ;; only where the hands were and are: the window manager draws no more than that again
                          (if (< ux1 ux0) t (list ux0 uy0 (- (1+ ux1) ux0) (- (1+ uy1) uy0)))))))))
              nil
              nil
              ;; RESIZE-FN: a new dial at the new size, drawn at the next frame
              (lambda (w h)
                (glass:fb-resize out w h (%sc-bg))
                (when yuv (glass:fb-resize fb w h (%sc-bg)))
                (when face (glass:fb-resize face w h (%sc-bg)))
                (glass:fb-resize base w h (%sc-bg))
                (layout))))))
