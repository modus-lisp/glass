;;;; station-clock.lisp — a railway station clock: the second hand sweeps the dial in 58.5 s,
;;;; waits at twelve, and the minute hand steps on as it sets off again.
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
;;;; a double per operation per pixel.)

(in-package :glass.desk)

(defconstant +sc-sub+ 16 "Subpixel units to a pixel.")
(defconstant +sc-one+ 4096 "A unit normal's length.")

(defun %sc-blend (px i color a)
  "Pixel I of PX, COLOR over it at coverage A (0-255)."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (fixnum i a color))
  (if (>= a 255)
      (setf (aref px i) color)
      (when (> a 0)
        (let* ((bg (aref px i)) (na (- 255 a)))
          (declare (fixnum bg na))
          (setf (aref px i)
                (logior (ash (floor (+ (* (ldb (byte 8 16) bg) na) (* (ldb (byte 8 16) color) a) 127) 255) 16)
                        (ash (floor (+ (* (ldb (byte 8 8) bg) na) (* (ldb (byte 8 8) color) a) 127) 255) 8)
                        (floor (+ (* (ldb (byte 8 0) bg) na) (* (ldb (byte 8 0) color) a) 127) 255)))))))

(defun %sc-polygon (fb pts color)
  "Fill the convex polygon PTS (a list of (X . Y) in 1/16 pixels) with COLOR, anti-aliased."
  (let* ((n (length pts))
         (cx (round (reduce #'+ pts :key #'car) n)) (cy (round (reduce #'+ pts :key #'cdr) n))
         ;; each edge as NX NY C: inside where NX*X + NY*Y <= C*4096, (NX,NY) the outward unit normal
         (edges (loop for (a . rest) on pts
                      for b = (or (first rest) (first pts))
                      collect (let* ((dx (- (car b) (car a))) (dy (- (cdr b) (cdr a)))
                                     (len (max 1 (isqrt (+ (* dx dx) (* dy dy)))))
                                     (nx (round (* dy +sc-one+) len)) (ny (round (* (- dx) +sc-one+) len))
                                     (c (floor (+ (* nx (car a)) (* ny (cdr a))) +sc-one+)))
                                ;; outward: the centre must be inside
                                (if (> (- (floor (+ (* nx cx) (* ny cy)) +sc-one+) c) 0)
                                    (list (- nx) (- ny) (- c))
                                    (list nx ny c)))))
         (w (glass:fb-width fb)) (h (glass:fb-height fb)) (px (glass:fb-pixels fb))
         (y0 (max 0 (1- (floor (reduce #'min pts :key #'cdr) +sc-sub+))))
         (y1 (min (1- h) (1+ (ceiling (reduce #'max pts :key #'cdr) +sc-sub+))))
         (xl (max 0 (1- (floor (reduce #'min pts :key #'car) +sc-sub+))))
         (xr (min (1- w) (1+ (ceiling (reduce #'max pts :key #'car) +sc-sub+))))
         (ev (coerce (loop for e in edges append e) '(simple-array fixnum (*))))
         (ne (length edges)))
    (declare (type (simple-array (unsigned-byte 32) (*)) px) (type (simple-array fixnum (*)) ev)
             (fixnum w h y0 y1 xl xr ne))
    (loop for y fixnum from y0 to y1 do
      (let ((py (+ (* y +sc-sub+) 8)) (lo xl) (hi xr))
        (declare (fixnum py lo hi))
        ;; the row's span: every edge's half-plane, widened by a pixel for the fringe
        (dotimes (k ne)
          (let* ((nx (aref ev (* 3 k))) (ny (aref ev (+ 1 (* 3 k)))) (c (aref ev (+ 2 (* 3 k))))
                 (r (- (* (+ c +sc-sub+) +sc-one+) (* ny py))))
            (declare (fixnum nx ny c r))
            (cond ((> nx 0) (setf hi (min hi (floor (- (floor r nx) 8) +sc-sub+))))
                  ((< nx 0) (setf lo (max lo (ceiling (- (ceiling r nx) 8) +sc-sub+))))
                  ((< r 0) (setf hi -1)))))
        (loop for x fixnum from lo to hi do
          (let ((pxx (+ (* x +sc-sub+) 8)) (dmax most-negative-fixnum))
            (declare (fixnum pxx dmax))
            (dotimes (k ne)
              (let ((d (- (floor (+ (* (aref ev (* 3 k)) pxx) (* (aref ev (+ 1 (* 3 k))) py)) +sc-one+)
                          (aref ev (+ 2 (* 3 k))))))
                (declare (fixnum d))
                (when (> d dmax) (setf dmax d))))
            (%sc-blend px (+ x (* y w)) color (max 0 (min 255 (* (- 8 dmax) 16))))))))))

(defun %sc-disc (fb cx cy r color)
  "Fill the disc of radius R at (CX,CY), all in 1/16 pixels, with COLOR, anti-aliased."
  (let* ((w (glass:fb-width fb)) (h (glass:fb-height fb)) (px (glass:fb-pixels fb))
         (r1 (+ r +sc-sub+))
         (y0 (max 0 (floor (- cy r1) +sc-sub+))) (y1 (min (1- h) (ceiling (+ cy r1) +sc-sub+))))
    (declare (type (simple-array (unsigned-byte 32) (*)) px) (fixnum w h r r1 y0 y1 cx cy))
    (loop for y fixnum from y0 to y1 do
      (let* ((dy (- (+ (* y +sc-sub+) 8) cy))
             (span (- (* r1 r1) (* dy dy))))
        (declare (fixnum dy span))
        (when (> span 0)
          (let* ((half (isqrt span))
                 (lo (max 0 (floor (- cx half) +sc-sub+)))
                 (hi (min (1- w) (ceiling (+ cx half) +sc-sub+))))
            (declare (fixnum half lo hi))
            (loop for x fixnum from lo to hi do
              (let* ((dx (- (+ (* x +sc-sub+) 8) cx))
                     (d (- (isqrt (+ (* dx dx) (* dy dy))) r)))
                (declare (fixnum dx d))
                (%sc-blend px (+ x (* y w)) color (max 0 (min 255 (* (- 8 d) 16))))))))))))

(defun %sc-bar (fb cx cy angle from to w-in w-out color)
  "A hand: a bar from FROM to TO along ANGLE (radians clockwise from twelve) out of (CX,CY), WIDE
   W-IN at FROM and W-OUT at TO -- all lengths in 1/16 pixels."
  (let* ((s (sin angle)) (c (- (cos angle)))   ; along: (s, c) on a screen whose y grows down
         (ax (+ cx (* from s))) (ay (+ cy (* from c)))
         (bx (+ cx (* to s))) (by (+ cy (* to c)))
         (pi-x (* (- c) 0.5)) (pi-y (* s 0.5)))    ; across, half a unit
    (%sc-polygon fb (list (cons (round (+ ax (* pi-x w-in))) (round (+ ay (* pi-y w-in))))
                          (cons (round (+ bx (* pi-x w-out))) (round (+ by (* pi-y w-out))))
                          (cons (round (- bx (* pi-x w-out))) (round (- by (* pi-y w-out))))
                          (cons (round (- ax (* pi-x w-in))) (round (- ay (* pi-y w-in)))))
                 color)))

(defparameter *station-clock-bg* #x10141a)

(defun %sc-draw-face (face)
  "The dial into FACE: a black ring, the white face, sixty marks."
  (glass:fb-fill face *station-clock-bg*)
  (let* ((w (glass:fb-width face)) (h (glass:fb-height face))
         (cx (* w 8)) (cy (* h 8))
         (rr (floor (* (min w h) +sc-sub+ 47) 100)))       ; the ring's radius: 94% of the half-size
    (%sc-disc face cx cy rr #x3a3f47)
    (%sc-disc face cx cy (floor (* rr 95) 100) #xfafafa)
    (dotimes (i 60)
      (let ((a (* i (/ pi 30))))
        (if (zerop (mod i 5))
            (%sc-bar face cx cy a (* rr 0.69) (* rr 0.91) (* rr 0.075) (* rr 0.075) #x111111)
            (%sc-bar face cx cy a (* rr 0.85) (* rr 0.91) (* rr 0.026) (* rr 0.026) #x111111))))
    rr))

(defun %sc-wall-clock ()
  "A function answering the time now, as universal seconds with their fraction (a ratio of
   internal time units): GET-UNIVERSAL-TIME's second, its phase found by watching it change and
   carried between changes by the internal real clock."
  (let ((base-ut nil) (base-irt 0) (last-ut (get-universal-time))
        (units internal-time-units-per-second))
    (lambda ()
      (let ((ut (get-universal-time)) (irt (get-internal-real-time)))
        (when (/= ut last-ut)
          ;; a second has just turned: anchor to it, or re-anchor if the carried phase has drifted
          ;; more than 20 ms from the change we just saw
          (setf last-ut ut)
          (let ((phase (if base-ut (mod (- irt base-irt) units) 0)))
            (when (or (null base-ut) (< (* 50 units) (* 1000 phase) (* 980 units))
                      (/= ut (+ base-ut (floor (- irt base-irt) units))))
              (setf base-ut ut base-irt irt))))
        (if base-ut
            (+ base-ut (/ (- irt base-irt) units))
            ut)))))

(defun station-clock-app (fb &key zone)
  "A railway station clock filling FB (register it DENSITY-AWARE, so it draws in screen pixels).
   ZONE, hours west of Greenwich as DECODE-UNIVERSAL-TIME takes it, or NIL for the Lisp's own."
  (let* ((face (glass:make-framebuffer (glass:fb-width fb) (glass:fb-height fb) *station-clock-bg*))
         (rr (%sc-draw-face face))
         (now (%sc-wall-clock))
         (shown nil))
    (values nil nil
            ;; DIRTY-P: every frame the hands are somewhere new
            (lambda ()
              (let* ((tm (funcall now))
                     (ut (floor tm))
                     (frac (- tm ut)))
                (multiple-value-bind (s m h) (if zone (decode-universal-time ut zone) (decode-universal-time ut))
                  (let* ((sec (+ s frac))
                         ;; the sweep: 360 degrees in 58.5 s, then a rest at twelve for the minute's turn
                         (sweep (if (< sec 117/2) (/ sec 117/2) 0))
                         (key (list sweep m h)))
                    (unless (equal key shown)
                      (setf shown key)
                      (replace (glass:fb-pixels fb) (glass:fb-pixels face))
                      (let ((cx (* (glass:fb-width fb) 8)) (cy (* (glass:fb-height fb) 8))
                            (2pi (* 2 pi)))
                        (%sc-bar fb cx cy (* 2pi (/ (+ (mod h 12) (/ m 60)) 12))
                                 (* rr -0.24) (* rr 0.64) (* rr 0.13) (* rr 0.105) #x111111)
                        (%sc-bar fb cx cy (* 2pi (/ m 60))
                                 (* rr -0.24) (* rr 0.9) (* rr 0.105) (* rr 0.08) #x111111)
                        (let ((a (* 2pi (float sweep 1d0))) (red #xd01010))
                          (%sc-bar fb cx cy a (* rr -0.32) (* rr 0.62) (* rr 0.026) (* rr 0.022) red)
                          (%sc-disc fb (round (+ cx (* rr 0.62 (sin a)))) (round (- cy (* rr 0.62 (cos a))))
                                    (round (* rr 0.105)) red)
                          (%sc-disc fb cx cy (round (* rr 0.03)) red)))
                      (glass:fb-touch fb)
                      t)))))
            nil
            nil
            ;; RESIZE-FN: a new dial at the new size, drawn at the next frame
            (lambda (w h)
              (glass:fb-resize fb w h *station-clock-bg*)
              (glass:fb-resize face w h *station-clock-bg*)
              (setf rr (%sc-draw-face face) shown nil)))))
