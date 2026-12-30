;;;; src/wm/capture.lisp — choosing what to take a picture or a film of, the way a Mac asks.
;;;;
;;;; Two ways in, WM-CAPTURE's KIND:
;;;;
;;;;   :QUICK  (Command-Shift-4)  a crosshair with its place beside it.  Drag: a part of the screen, its size beside the
;;;;           pointer, taken at the release.  Meanwhile Space held moves the part, Shift holds one direction still,
;;;;           Option (Alt) grows it from its middle.  Space before the drag: a camera, and the window under it lights
;;;;           up; a click takes that window.  Escape: nothing is taken.
;;;;   :PANEL  (Command-Shift-5)  a panel: the screen, a window or a part of the screen; a film of the screen or of a
;;;;           part; Options (where it goes, a timer, and so on); Capture.  The part has eight handles, moves by its
;;;;           inside, and stays as it was for the next time.  Return takes it, Escape or the cross ends it.
;;;;
;;;; Nothing is taken here.  WM-CAPTURE's DONE is called with what was chosen once the choice is off the screen, and
;;;; the host, which knows where its pixels are, does the rest.
;;;;
;;;; HOW IT DRAWS.  The choice is an OVERLAY (wm.lisp) whose picture is a list of flat items -- tints, bars, small
;;;; pictures, cursors -- made afresh after every event.  What differs between two lists is what is drawn again
;;;; (%CAP-STALE), so a drag repaints the strips it uncovers and not the screen.  Its cursors are items too, not the
;;;; host's pointer: they change shape, and they are never a frame away from the line they pull.  The host hides its
;;;; own while (WM-CAPTURING wm) is true.

(in-package #:glass.wm)

;;; ---- shapes -----------------------------------------------------------------------------------
;;; Icons and cursors as lists of shapes, in quarters of a design pixel:
;;;   (:rr x y w h r)      a rectangle with corners of radius R     (:ring x y w h r t)  its outline, T thick
;;;   (:seg x0 y0 x1 y1 t) a stroke T thick with round ends         (:poly x y x y ...)  a polygon
;;; Each pixel's coverage is counted from sixteen points in it, in whole numbers.

(defun %shape-fn (s k g)
  "Shape S magnified K sixteenths of a pixel to its quarters and grown by G sixteenths all round:
   (values INSIDE X0 Y0 X1 Y1), INSIDE a function of (X Y), all in sixteenths of a pixel."
  (flet ((q (v) (round (* v k))))
    (ecase (first s)
      ((:rr :ring)
       (destructuring-bind (x y w h r &optional tk) (rest s)
         (labels ((rr (x0 y0 x1 y1 r)
                    (declare (type fixnum x0 y0 x1 y1 r))
                    (let ((rr (* r r)) (ax (+ x0 r)) (bx (- x1 r)) (ay (+ y0 r)) (by (- y1 r)))
                      (declare (type fixnum rr ax bx ay by))
                      (lambda (px py)
                        (declare (type fixnum px py))
                        (and (<= x0 px) (< px x1) (<= y0 py) (< py y1)
                             (let ((dx (cond ((< px ax) (- ax px)) ((> px bx) (- px bx)) (t 0)))
                                   (dy (cond ((< py ay) (- ay py)) ((> py by) (- py by)) (t 0))))
                               (declare (type fixnum dx dy))
                               (<= (+ (* dx dx) (* dy dy)) rr)))))))
           (let* ((x0 (- (q x) g)) (y0 (- (q y) g)) (x1 (+ (q (+ x w)) g)) (y1 (+ (q (+ y h)) g)) (r (+ (q r) g))
                  (out (rr x0 y0 x1 y1 r)))
             (values (if (eq (first s) :ring)
                         (let* ((n (+ (q tk) (* 2 g))) (in (rr (+ x0 n) (+ y0 n) (- x1 n) (- y1 n) (max 0 (- r n)))))
                           (lambda (px py) (and (funcall out px py) (not (funcall in px py)))))
                         out)
                     x0 y0 x1 y1)))))
      (:seg
       (destructuring-bind (ax ay bx by tk) (mapcar #'q (rest s))
         (declare (type fixnum ax ay bx by tk))
         (let* ((r (+ (ash tk -1) g)) (rr (* r r)) (dx (- bx ax)) (dy (- by ay)) (len2 (+ (* dx dx) (* dy dy))))
           (declare (type fixnum r rr dx dy len2))
           (values (lambda (px py)
                     (declare (type fixnum px py))
                     (let* ((ex (- px ax)) (ey (- py ay)) (dot (+ (* ex dx) (* ey dy))))
                       (declare (type fixnum ex ey dot))
                       (cond ((<= dot 0) (<= (+ (* ex ex) (* ey ey)) rr))
                             ((>= dot len2) (let ((fx (- px bx)) (fy (- py by)))
                                              (declare (type fixnum fx fy))
                                              (<= (+ (* fx fx) (* fy fy)) rr)))
                             (t (let ((c (- (* ex dy) (* ey dx))))
                                  (declare (type fixnum c))
                                  (<= (* c c) (* rr len2)))))))
                   (- (min ax bx) r) (- (min ay by) r) (+ (max ax bx) r 1) (+ (max ay by) r 1)))))
      (:poly
       (let* ((pts (loop for (x y) on (rest s) by #'cddr collect (cons (q x) (q y))))
              (edges (loop for (a . more) on pts collect (cons a (or (first more) (first pts)))))
              (near (and (plusp g)
                         (loop for ((ax . ay) . (bx . by)) in edges
                               collect (%shape-fn (list :seg ax ay bx by (* 2 g)) 1 0)))))
         (values (lambda (px py)
                   (declare (type fixnum px py))
                   (or (let ((in nil))
                         (loop for ((ax . ay) . (bx . by)) in edges
                               do (when (not (eq (> ay py) (> by py)))
                                    ;; PX left of where the edge crosses PY, without dividing
                                    (let ((l (* (- px ax) (- by ay))) (r (* (- bx ax) (- py ay))))
                                      (when (if (> by ay) (< l r) (> l r)) (setf in (not in))))))
                         in)
                       (some (lambda (f) (funcall f px py)) near)))
                 (- (loop for p in pts minimize (car p)) g) (- (loop for p in pts minimize (cdr p)) g)
                 (+ (loop for p in pts maximize (car p)) g 1) (+ (loop for p in pts maximize (cdr p)) g 1)))))))

(defun %paint (fb ox oy shape color &key (unit *wm-scale*) (grow 0))
  "SHAPE on FB in COLOR with its origin at pixel (OX,OY), UNIT pixels to a design pixel, GROW design pixels larger all
   round; inside FB's clip."
  (multiple-value-bind (in x0 y0 x1 y1) (%shape-fn shape (* 4 unit) (round (* 16 grow unit)))
    (declare (type fixnum x0 y0 x1 y1) (type function in))
    (let* ((clip (glass:fb-clip fb)) (fw (glass:fb-width fb)) (fh (glass:fb-height fb))
           (cx0 (max 0 (if clip (first clip) 0) (+ ox (floor x0 16)))) (cx1 (min fw (if clip (third clip) fw) (+ ox (ceiling x1 16))))
           (cy0 (max 0 (if clip (second clip) 0) (+ oy (floor y0 16)))) (cy1 (min fh (if clip (fourth clip) fh) (+ oy (ceiling y1 16)))))
      (declare (type fixnum cx0 cx1 cy0 cy1))
      (loop for y fixnum from cy0 below cy1
            for sy fixnum = (* 16 (- y oy))
            do (loop for x fixnum from cx0 below cx1
                     for sx fixnum = (* 16 (- x ox))
                     do (let ((n 0))
                          (declare (type fixnum n))
                          ;; the corners first: most pixels are all in or all out
                          (loop for j in '(2 14) do (loop for i in '(2 14) do (when (funcall in (+ sx i) (+ sy j)) (incf n))))
                          (cond ((= n 0))
                                ((= n 4) (glass:fb-put fb x y color))
                                (t (setf n 0)
                                   (loop for j from 2 below 16 by 4
                                         do (loop for i from 2 below 16 by 4 do (when (funcall in (+ sx i) (+ sy j)) (incf n))))
                                   (when (plusp n) (glass::fb-blend fb x y color (* n 256)))))))))))

(defun %paint-all (fb ox oy shapes color &rest keys)
  (dolist (s shapes) (apply #'%paint fb ox oy s color keys)))

;;; ---- cursors ---------------------------------------------------------------------------------
;;; (NAME X0 Y0 X1 Y1 INK EDGE . SHAPES): its box from the hot spot in design pixels, and its shapes from there too.

(defparameter *cap-cursors*
  `((:arrow -2 -2 14 20 #x101010 #xffffff
     (:poly 0 0 0 60 14 47 25 70 35 65 24 43 43 43))
    (:camera -16 -13 16 13 #x202020 #xffffff
     (:rr -52 -28 104 72 12) (:poly -24 -28 -16 -42 16 -42 24 -28))
    (:hand -10 -4 13 20 #xffffff #x101010
     (:rr -16 24 52 44 16) (:seg -10 8 -10 40 11) (:seg 3 0 3 40 11) (:seg 16 2 16 40 11) (:seg 29 10 29 44 11)
     (:seg -28 32 -14 50 12))
    (:fist -10 -2 13 18 #xffffff #x101010
     (:rr -18 14 52 44 18) (:seg -9 12 -9 30 12) (:seg 4 10 4 30 12) (:seg 17 10 17 30 12) (:seg 28 14 28 34 12))
    (:ew -13 -7 13 7 #x101010 #xffffff
     (:rr -28 -4 56 8 0) (:poly -44 0 -24 -18 -24 18) (:poly 44 0 24 -18 24 18))
    (:ns -7 -13 7 13 #x101010 #xffffff
     (:rr -4 -28 8 56 0) (:poly 0 -44 -18 -24 18 -24) (:poly 0 44 -18 24 18 24))
    (:nwse -11 -11 11 11 #x101010 #xffffff
     (:seg -20 -20 20 20 8) (:poly -34 -34 -6 -34 -34 -6) (:poly 34 34 6 34 34 6))
    (:nesw -11 -11 11 11 #x101010 #xffffff
     (:seg 20 -20 -20 20 8) (:poly 34 -34 6 -34 34 -6) (:poly -34 34 -6 34 -34 6))))

(defun %cap-px (n) "N design pixels." (round (* n *wm-scale*)))

(defun %cap-cursor-box (name x y)
  (destructuring-bind (x0 y0 x1 y1 &rest more) (rest (assoc name *cap-cursors*))
    (declare (ignore more))
    (list (+ x (floor (* x0 *wm-scale*))) (+ y (floor (* y0 *wm-scale*)))
          (ceiling (* (- x1 x0) *wm-scale*)) (ceiling (* (- y1 y0) *wm-scale*)))))

(defun %cap-draw-cursor (fb name x y)
  (destructuring-bind (ink edge &rest shapes) (nthcdr 5 (assoc name *cap-cursors*))
    (%paint-all fb x y shapes edge :grow 1.25)
    (%paint-all fb x y shapes ink)
    (case name
      (:camera (%paint fb x y '(:rr -18 -10 36 36 18) edge) (%paint fb x y '(:rr -12 -4 24 24 12) ink))
      ;; the hand's fingers apart
      (:hand (%paint-all fb x y '((:seg -4 22 -4 34 2) (:seg 9 20 9 34 2) (:seg 22 22 22 34 2)) edge)))))

;;; ---- the state -------------------------------------------------------------------------------

(defvar *capture-options* (list :target 0 :timer 0 :thumbnail t :remember t :pointer nil)
  "What the panel's Options say, kept from one time to the next: :TARGET the number of the place in WM-CAPTURE's TARGETS,
   :TIMER seconds, :THUMBNAIL whether to show what was taken, :REMEMBER whether the panel opens on the last part
   chosen, :POINTER whether the pointer is in the picture.")
(defvar *capture-last* (list :mode :area :movie nil :area nil) "The panel's last choice.")

(defstruct (cap (:conc-name cap-))
  wm overlay kind
  (mode :area)                          ; :AREA, :WINDOW or :SCREEN
  (movie nil)
  (area nil)                            ; (x y w h), or NIL
  (x 0) (y 0) (mask 0)                  ; the pointer
  (shift nil) (alt nil) (space nil)
  ;; the press being dragged: NIL, (:new) (:move x y box) (:size edges box) (:bar dx dy) (:button id) (:menu) (:take)
  (press nil)
  (ax 0) (ay 0) (cx 0) (cy 0)           ; a new part: where it began and where its other corner is
  (lock nil)                            ; Shift: (x y dir), the corner when it went down, DIR :X or :Y once known
  (targets nil) (movies nil) (done nil)
  (bar-at nil) (bar nil) (bar-key nil)  ; the panel: its corner, its picture, what that shows
  (menu nil)                            ; the options, open: (fb x y rows), ROWS ((y h key value) ...)
  (tips nil)                            ; ((text . picture) ...)
  (look '()))                           ; the items on the screen

(defvar *caps* '() "The choices being made: a CAP for each screen that has one.")
(defun %cap-of (wm) (find-if (lambda (c) (member (cap-overlay c) (wm-overlays wm))) *caps*))

(defun wm-capturing (wm)
  "The kind of choice being made on the current seat's screen, :QUICK or :PANEL, or NIL."
  (let ((c (%cap-of wm))) (and c (cap-kind c))))

;;; ---- the panel's picture ---------------------------------------------------------------------

(defparameter +cap-ink+ #xe8e8ea)
(defparameter +cap-dim+ #x9a9aa0)
(defparameter +cap-bg+ #x2b2b2e)
(defparameter +cap-sep+ #x4c4c52)

(defparameter *cap-buttons*
  '((:close "Close" 34) :sep
    (:screen "Capture Entire Screen" 46) (:window "Capture Selected Window" 46) (:area "Capture Selected Portion" 46) :sep
    (:movie-screen "Record Entire Screen" 46) (:movie-area "Record Selected Portion" 46) :sep
    (:options "Options" nil) (:take "Capture" nil))
  "The panel from the left: (ID NAME WIDTH), WIDTH NIL for one that shows its name.")

(defun %cap-dashes (x y w h)
  "A dashed rectangle's strokes, in quarters."
  (let ((out '()))
    (loop for i from 0 below 4
          for a = (+ x (floor (* i (- w 10)) 3))
          do (push (list :seg a y (+ a 10) y 6) out) (push (list :seg a (+ y h) (+ a 10) (+ y h) 6) out))
    (loop for i from 0 below 3
          for a = (+ y (floor (* i (- h 10)) 2))
          do (push (list :seg x a x (+ a 10) 6) out) (push (list :seg (+ x w) a (+ x w) (+ a 10) 6) out))
    out))

(defun %cap-icon (fb ox oy id ink)
  "Button ID's icon, 28 x 20 design pixels, at OX,OY."
  (let ((bg +cap-bg+))
    (ecase id
      (:close (%paint fb ox oy '(:rr 0 0 72 72 36) #x8a8a90)
       (%paint-all fb ox oy '((:seg 24 24 48 48 7) (:seg 48 24 24 48 7)) bg))
      ((:screen :movie-screen)
       (%paint fb ox oy '(:ring 0 0 112 80 12 7) ink)
       (%paint fb ox oy '(:rr 14 56 84 10 3) ink))
      (:window
       (%paint fb ox oy '(:ring 0 0 112 80 12 7) ink)
       (%paint fb ox oy '(:rr 4 4 104 20 6) ink)
       (%paint-all fb ox oy '((:rr 12 9 9 9 5) (:rr 26 9 9 9 5) (:rr 40 9 9 9 5)) bg))
      ((:area :movie-area) (%paint-all fb ox oy (%cap-dashes 3 3 106 74) ink)))
    (when (member id '(:movie-screen :movie-area))
      (%paint fb ox oy '(:rr 70 42 48 48 24) bg)
      (%paint fb ox oy '(:ring 74 46 40 40 20 6) ink)
      (%paint fb ox oy '(:rr 84 56 20 20 10) ink))))

(defun %cap-text (fb x cy text &key (size 13) (color +cap-ink+) bold)
  "TEXT with its middle on row CY, from X."
  (let ((s (max 1 (%cap-px size))))
    (glass:fb-text fb x (- cy (round (* s 5/8))) text :size s :color color :font (glass:default-font bold))))
(defun %cap-text-width (text &key (size 13) bold)
  (ceiling (glass:text-width text :size (max 1 (%cap-px size)) :font (glass:default-font bold))))

(defun %cap-take-name (c) (if (cap-movie c) "Record" "Capture"))
(defun %cap-chosen (c)
  (if (cap-movie c) (if (eq (cap-mode c) :screen) :movie-screen :movie-area) (cap-mode c)))

(defun %cap-buttons (c)
  "((ID NAME X W) ... ) in pixels from the panel's left, (:SEP NIL X W) between, and the panel's width."
  (let ((x (%cap-px 10)) (out '()))
    (dolist (b *cap-buttons* (values (nreverse out) (+ x (%cap-px 8))))
      (cond ((eq b :sep) (push (list :sep nil (+ x (%cap-px 6)) 1) out) (incf x (%cap-px 13)))
            ((and (not (cap-movies c)) (member (first b) '(:movie-screen :movie-area))))
            (t (destructuring-bind (id name w) b
                 (let* ((name (if (eq id :take) (%cap-take-name c) name))
                        (w (if w (%cap-px w) (+ (%cap-text-width (if (eq id :take) "Capture" name) :bold (eq id :take))
                                                (%cap-px (if (eq id :options) 34 26))))))
                   (push (list id name x w) out)
                   (incf x (+ w (%cap-px 2)))))))
      ;; no films: one line, not two side by side
      (when (and (eq b :sep) (not (cap-movies c)) (eq :sep (first (second out))))
        (pop out) (decf x (%cap-px 13))))))

(defun %cap-bar-height () (%cap-px 56))

(defun %cap-bar-box (c)
  (let ((w (nth-value 1 (%cap-buttons c))) (h (%cap-bar-height)) (at (cap-bar-at c)) (wm (cap-wm c)))
    (if at
        (list (max 0 (min (car at) (- (screen-w wm) w))) (max 0 (min (cdr at) (- (screen-h wm) h))) w h)
        (list (floor (- (screen-w wm) w) 2) (- (screen-h wm) h (%cap-px 60)) w h))))

(defun %cap-bar-hit (c x y)
  "The panel's button under (X,Y), T between them, or NIL off the panel."
  (destructuring-bind (bx by bw bh) (%cap-bar-box c)
    (when (and (<= bx x) (< x (+ bx bw)) (<= by y) (< y (+ by bh)))
      (let ((b (find-if (lambda (b) (and (not (eq (first b) :sep)) (<= (+ bx (third b)) x) (< x (+ bx (third b) (fourth b)))))
                        (%cap-buttons c))))
        (if b (first b) t)))))

(defun %cap-bar-picture (c hot)
  "The panel's picture, drawn again only when what it shows changed."
  (let ((key (list (%cap-chosen c) hot (and (cap-menu c) t) *wm-scale*)))
    (unless (equal key (cap-bar-key c))
      (multiple-value-bind (buttons w) (%cap-buttons c)
        (let* ((h (%cap-bar-height)) (fb (glass:make-framebuffer w h +cap-bg+ :xrgb)) (mid (floor h 2)) (chosen (%cap-chosen c)))
          (dolist (b buttons)
            (destructuring-bind (id name x bw) b
              (let ((ink (if (or (eq id chosen) (eq id hot) (member id '(:options :take))) #xffffff #xc4c4c8)))
                (cond ((eq id :sep) (glass:fb-rect fb x (%cap-px 12) (max 1 (%cap-px 1)) (- h (%cap-px 24)) +cap-sep+))
                      (t (when (or (eq id chosen) (eq id hot) (and (eq id :options) (cap-menu c)))
                           (%paint fb x (%cap-px 9) (list :rr 0 0 (/ (* 4 bw) *wm-scale*) (* 4 38) 28)
                                   (if (eq id chosen) #x5a5a62 #x3e3e44)))
                         (case id
                           (:options
                            (let ((end (+ x (%cap-px 9) (%cap-text-width name))))
                              (%cap-text fb (+ x (%cap-px 9)) mid name :color ink)
                              (%paint-all fb (+ end (%cap-px 7)) (- mid (%cap-px 2)) '((:seg 0 0 14 16 6) (:seg 14 16 28 0 6)) ink)))
                           (:take (%cap-text fb (+ x (floor (- bw (%cap-text-width name :bold t)) 2)) mid name :color ink :bold t))
                           (:close (%cap-icon fb (+ x (floor (- bw (%cap-px 18)) 2)) (- mid (%cap-px 9)) id ink))
                           (t (%cap-icon fb (+ x (floor (- bw (%cap-px 28)) 2)) (- mid (%cap-px 10)) id ink))))))))
          (setf (cap-bar c) fb (cap-bar-key c) key))))
    (cap-bar c)))

(defun %cap-tip (c text)
  "TEXT on a small dark plate, kept."
  (or (cdr (assoc text (cap-tips c) :test #'string=))
      (let* ((w (+ (%cap-text-width text :size 12) (%cap-px 18))) (h (%cap-px 24))
             (fb (glass:make-framebuffer w h #x1c1c1e :xrgb)))
        (%cap-text fb (%cap-px 9) (floor h 2) text :size 12)
        (push (cons text fb) (cap-tips c))
        fb)))

;;; ---- the options -----------------------------------------------------------------------------

(defun %cap-menu-rows (c)
  "((TEXT KEY VALUE) ...): KEY NIL a heading, TEXT NIL a line between."
  (append
   (when (cap-targets c)
     (append (list (list "Save to" nil nil))
             (loop for name in (cap-targets c) for i from 0 collect (list name :target i))
             (list (list nil nil nil))))
   (list (list "Timer" nil nil) (list "None" :timer 0) (list "5 Seconds" :timer 5) (list "10 Seconds" :timer 10)
         (list nil nil nil)
         (list "Options" nil nil) (list "Show Floating Thumbnail" :thumbnail t) (list "Remember Last Selection" :remember t)
         (list "Show Mouse Pointer" :pointer t))))

(defun %cap-row-on-p (key value)
  (let ((v (getf *capture-options* key))) (if (eq value t) (and v t) (eql v value))))

(defun %cap-menu-open (c &optional hot)
  "The options' picture above the panel's button (or under it, where there is no room); row HOT lit."
  (let* ((rows (%cap-menu-rows c)) (rh (%cap-px 24)) (sh (%cap-px 9)) (pad (%cap-px 7))
         (w (+ (%cap-px 48) (loop for (text) in rows when text maximize (%cap-text-width text))))
         (h (+ (* 2 pad) (loop for (text) in rows sum (if text rh sh))))
         (fb (glass:make-framebuffer w h +cap-bg+ :xrgb)) (y pad) (placed '()))
    (loop for (text key value) in rows for i from 0
          do (cond ((null text) (glass:fb-rect fb (%cap-px 12) (+ y (floor sh 2)) (- w (%cap-px 24)) (max 1 (%cap-px 1)) +cap-sep+))
                   ((null key) (%cap-text fb (%cap-px 14) (+ y (floor rh 2)) text :size 11 :color +cap-dim+ :bold t))
                   (t (when (eql i hot)
                        (%paint fb (%cap-px 5) y (list :rr 0 0 (- (/ (* 4 w) *wm-scale*) 40) 96 20) (glass:rgb 64 159 190)))
                      (when (%cap-row-on-p key value)
                        (%paint-all fb (%cap-px 13) (+ y (%cap-px 7)) '((:seg 0 20 12 32 7) (:seg 12 32 34 4 7)) +cap-ink+))
                      (%cap-text fb (%cap-px 30) (+ y (floor rh 2)) text)))
             (push (list y (if text rh sh) key value) placed)
             (incf y (if text rh sh)))
    (destructuring-bind (bx by bw bh) (%cap-bar-box c)
      (declare (ignore bw))
      (let* ((o (find :options (%cap-buttons c) :key #'first))
             (mx (max 0 (min (- (+ bx (third o)) (%cap-px 8)) (- (screen-w (cap-wm c)) w))))
             (my (if (>= (- by h (%cap-px 6)) 0) (- by h (%cap-px 6)) (+ by bh (%cap-px 6)))))
        (setf (cap-menu c) (list fb mx my (nreverse placed) hot))))))

(defun %cap-menu-hit (c x y)
  "The options' row under (X,Y): its number, T on the menu but on none, NIL off it."
  (destructuring-bind (fb mx my rows hot) (cap-menu c)
    (declare (ignore hot))
    (when (and (<= mx x) (< x (+ mx (glass:fb-width fb))) (<= my y) (< y (+ my (glass:fb-height fb))))
      (or (loop for (ry h key) in rows for i from 0
                when (and key (<= (+ my ry) y) (< y (+ my ry h))) return i)
          t))))

(defun %cap-menu-choose (c row)
  (destructuring-bind (y h key value) (nth row (fourth (cap-menu c)))
    (declare (ignore y h))
    (setf *capture-options* (copy-list *capture-options*)    ; not the literal it began as
          (getf *capture-options* key) (if (eq value t) (not (getf *capture-options* key)) value))))

;;; ---- the part of the screen ------------------------------------------------------------------

(defparameter *cap-handles*
  '((:nw 0 0) (:n 1 0) (:ne 2 0) (:w 0 1) (:e 2 1) (:sw 0 2) (:s 1 2) (:se 2 2)) "(EDGES X Y), in halves of the part.")

(defun %cap-handle-at (box h)
  (destructuring-bind (x y w ht) box
    (destructuring-bind (e hx hy) h (declare (ignore e)) (values (+ x (floor (* hx w) 2)) (+ y (floor (* hy ht) 2))))))

(defun %cap-area-hit (c x y)
  "What of the part is under (X,Y): a handle's edges, :INSIDE or NIL."
  (let ((a (cap-area c)) (r (%cap-px 9)))
    (when a
      (or (first (find-if (lambda (h) (multiple-value-bind (hx hy) (%cap-handle-at a h)
                                        (and (<= (abs (- x hx)) r) (<= (abs (- y hy)) r))))
                          *cap-handles*))
          (destructuring-bind (ax ay aw ah) a
            (and (<= ax x) (< x (+ ax aw)) (<= ay y) (< y (+ ay ah)) :inside))))))

(defun %cap-corners (c x0 y0 x1 y1)
  "The part between two corners.  The pointer's last pixel stands for the screen's edge."
  (let* ((sw (screen-w (cap-wm c))) (sh (screen-h (cap-wm c))))
    (flet ((edge (v n) (cond ((<= v 0) 0) ((>= v (1- n)) n) (t v))))
      (let ((x0 (edge (min x0 x1) sw)) (x1 (edge (max x0 x1) sw)) (y0 (edge (min y0 y1) sh)) (y1 (edge (max y0 y1) sh)))
        (and (< x0 x1) (< y0 y1) (list x0 y0 (- x1 x0) (- y1 y0)))))))

(defun %cap-new-area (c)
  "The part being drawn, from where it began (or, with Option, about it) to its other corner."
  (let ((ax (cap-ax c)) (ay (cap-ay c)) (cx (cap-cx c)) (cy (cap-cy c)))
    (if (cap-alt c)
        (%cap-corners c (- (* 2 ax) cx) (- (* 2 ay) cy) cx cy)
        (%cap-corners c ax ay cx cy))))

(defun %cap-drag-new (c dx dy)
  "The pointer moved by DX,DY while a part is being drawn."
  (cond ((cap-space c) (incf (cap-ax c) dx) (incf (cap-ay c) dy) (incf (cap-cx c) dx) (incf (cap-cy c) dy))
        ((cap-shift c)
         ;; the first direction it goes in is the one it may go in
         (unless (cap-lock c) (setf (cap-lock c) (list (cap-cx c) (cap-cy c) nil)))
         (destructuring-bind (lx ly dir) (cap-lock c)
           (let* ((nx (+ (cap-cx c) dx)) (ny (+ (cap-cy c) dy))
                  (dir (or dir (if (>= (abs (- nx lx)) (abs (- ny ly))) :x :y))))
             (setf (third (cap-lock c)) dir)
             (if (eq dir :x) (setf (cap-cx c) nx (cap-cy c) ly) (setf (cap-cx c) lx (cap-cy c) ny)))))
        (t (setf (cap-lock c) nil)
           (incf (cap-cx c) dx) (incf (cap-cy c) dy)))
  (setf (cap-area c) (%cap-new-area c)))

(defun %cap-resize (c edges box x y)
  (destructuring-bind (bx by bw bh) box
    (let* ((name (symbol-name edges)) (x0 bx) (y0 by) (x1 (+ bx bw)) (y1 (+ by bh)))
      (when (find #\W name) (setf x0 x))
      (when (find #\E name) (setf x1 x))
      (when (find #\N name) (setf y0 y))
      (when (find #\S name) (setf y1 y))
      (let ((a (%cap-corners c x0 y0 x1 y1)))
        (when a (setf (cap-area c) a))))))

(defun %cap-move (c box dx dy)
  (destructuring-bind (x y w h) box
    (setf (cap-area c) (list (max 0 (min (+ x dx) (- (screen-w (cap-wm c)) w))) (max 0 (min (+ y dy) (- (screen-h (cap-wm c)) h))) w h))))

(defun %cap-window (c)
  "The window under the pointer."
  (find-if (lambda (s) (destructuring-bind (x y w h) (window-box s)
                         (and (<= x (cap-x c)) (< (cap-x c) (+ x w)) (<= y (cap-y c)) (< (cap-y c) (+ y h)))))
           (stack (cap-wm c))))

;;; ---- what is on the screen -------------------------------------------------------------------
;;; An item: (:TINT COLOR A X Y W H)  (:RECT COLOR X Y W H)  (:DASH X Y W H), white and dark in turn, fixed to the
;;; screen  (:HANDLE X Y)  (:PIC FB X Y), its corners rounded  (:LABEL X Y LINE...)  (:CURSOR NAME X Y)

(defun %cap-outline (kind box tk)
  "BOX's edge as four items, TK thick, inside it."
  (destructuring-bind (x y w h) box
    (let ((head (if (eq kind :dash) '(:dash) (list :rect kind))) (tk (min tk w h)))
      (list (append head (list x y w tk)) (append head (list x (- (+ y h) tk) w tk))
            (append head (list x y tk h)) (append head (list (- (+ x w) tk) y tk h))))))

(defun %cap-label-size () (%cap-px 11))
(defun %cap-label-box (x y lines)
  (let ((s (%cap-label-size)))
    (list (- x 1) (- y 1) (+ 4 (loop for l in lines maximize (ceiling (glass:text-width l :size s :font (glass:default-font t)))))
          (+ 4 (* (length lines) (+ s (%cap-px 2)))))))

(defun %cap-label (c x y lines)
  "LINES by the pointer at X,Y: right of it and below, or on the other side at the screen's edge."
  (destructuring-bind (bx by w h) (%cap-label-box 0 0 lines)
    (declare (ignore bx by))
    (let ((d (%cap-px 8)))
      (list* :label (if (> (+ x d w) (screen-w (cap-wm c))) (- x d w) (+ x d))
             (if (> (+ y d h) (screen-h (cap-wm c))) (- y d h) (+ y d)) lines))))

(defun %cap-cross (x y)
  "The crosshair: dark lines with a light edge."
  (let ((n (%cap-px 12)) (tk (max 1 (%cap-px 1))))
    (list (list :rect #xffffff (- x n) (- y tk) (+ (* 2 n) tk) (* 3 tk)) (list :rect #xffffff (- x tk) (- y n) (* 3 tk) (+ (* 2 n) tk))
          (list :rect #x000000 (- x n) y (+ (* 2 n) tk) tk) (list :rect #x000000 x (- y n) tk (+ (* 2 n) tk)))))

(defun %cap-screen (c) (screen-box (cap-wm c)))

(defun %cap-window-items (c)
  (let ((s (%cap-window c)))
    (when s
      (let ((b (box-intersect (window-box s) (%cap-screen c))))
        (when b (cons (list* :tint #x4a90e2 90 b) (%cap-outline #x4a90e2 b (max 1 (%cap-px 2)))))))))

(defun %cap-quick-items (c)
  (let ((x (cap-x c)) (y (cap-y c)))
    (if (eq (cap-mode c) :window)
        (append (%cap-window-items c) (list (list :cursor :camera x y)))
        (let ((a (and (cap-press c) (cap-area c))))
          (append (when a (cons (list* :tint #xffffff 56 a) (%cap-outline #xd8d8d8 a (max 1 (%cap-px 1)))))
                  (%cap-cross x y)
                  (list (%cap-label c x y (if (cap-press c)
                                              (list (princ-to-string (if a (third a) 0)) (princ-to-string (if a (fourth a) 0)))
                                              (list (princ-to-string x) (princ-to-string y))))))))))

(defun %cap-panel-cursor (c hit)
  "The pointer's shape: over the panel or the options an arrow, else by what a press there would do."
  (let ((p (first (cap-press c))))
    (flet ((edges (e) (ecase e ((:n :s) :ns) ((:e :w) :ew) ((:nw :se) :nwse) ((:ne :sw) :nesw))))
      (cond ((eq p :move) :fist)
            ((eq p :size) (edges (second (cap-press c))))
            ((eq p :new) :cross)
            ((or p hit (cap-menu c)) :arrow)
            ((not (eq (cap-mode c) :area)) :camera)
            (t (let ((h (%cap-area-hit c (cap-x c) (cap-y c))))
                 (cond ((null h) :cross) ((eq h :inside) :hand) (t (edges h)))))))))

(defun %cap-panel-items (c)
  (let* ((x (cap-x c)) (y (cap-y c)) (screen (%cap-screen c)) (a (cap-area c)) (press (first (cap-press c)))
         (in-menu (and (cap-menu c) (%cap-menu-hit c x y)))
         (hit (and (not in-menu) (not (member press '(:new :move :size))) (%cap-bar-hit c x y)))
         (hot (and hit (not (eq hit t)) (or (null press) (equal (cap-press c) (list :button hit))) hit))
         (bar (%cap-bar-box c)) (cursor (%cap-panel-cursor c (or hit in-menu))))
    (append
     (ecase (cap-mode c)
       (:area (append (mapcar (lambda (b) (list* :tint #x000000 110 b)) (if a (box-difference screen a) (list screen)))
                      (when a (%cap-outline :dash a (max 1 (%cap-px 1))))
                      (when (and a (not (eq press :new)))
                        (loop for h in *cap-handles* collect (multiple-value-bind (hx hy) (%cap-handle-at a h) (list :handle hx hy))))
                      (when (and a (member press '(:new :size)))
                        (list (%cap-label c (+ (first a) (third a) (%cap-px 6)) (+ (second a) (fourth a) (%cap-px 6))
                                          (list (format nil "~D x ~D" (third a) (fourth a))))))))
       (:window (and (not hit) (not in-menu) (not (cap-menu c)) (%cap-window-items c)))
       (:screen (%cap-outline #x4a90e2 screen (max 2 (%cap-px 3)))))
     (unless (member press '(:new :size :move))          ; out of the way while the part is being placed
       (append (list (list :pic (%cap-bar-picture c hot) (first bar) (second bar)))
               (when (and hot (not (cap-menu c)) (not (member hot '(:options :take))))
                 (let* ((b (find hot (%cap-buttons c) :key #'first)) (tip (%cap-tip c (second b))) (w (glass:fb-width tip)))
                   (list (list :pic tip (max 0 (min (- (screen-w (cap-wm c)) w)
                                                    (- (+ (first bar) (third b) (floor (fourth b) 2)) (floor w 2))))
                               (if (> (second bar) (%cap-px 40)) (- (second bar) (%cap-px 32)) (+ (second bar) (fourth bar) (%cap-px 8)))))))
               (when (cap-menu c) (list (list :pic (first (cap-menu c)) (second (cap-menu c)) (third (cap-menu c)))))))
     (if (eq cursor :cross) (%cap-cross x y) (list (list :cursor cursor x y))))))

(defun %cap-items (c) (if (eq (cap-kind c) :quick) (%cap-quick-items c) (%cap-panel-items c)))

(defun %cap-item-box (i)
  (ecase (first i)
    (:tint (nthcdr 3 i))
    (:rect (nthcdr 2 i))
    (:dash (rest i))
    (:handle (let ((r (%cap-px 7))) (list (- (second i) r) (- (third i) r) (1+ (* 2 r)) (1+ (* 2 r)))))
    (:pic (list (third i) (fourth i) (glass:fb-width (second i)) (glass:fb-height (second i))))
    (:label (%cap-label-box (second i) (third i) (nthcdr 3 i)))
    (:cursor (%cap-cursor-box (second i) (third i) (fourth i)))))

(defun %cap-blit-round (src ox oy fb)
  "SRC at OX,OY, its corners rounded, a thin light edge round it."
  (let* ((w (glass:fb-width src)) (h (glass:fb-height src)) (r (min (%cap-px 10) (floor h 2))) (rr (* 4 r r)))
    ;; whole where it is square, and in each corner's rows only what is inside its circle
    (glass:with-fb-clip (fb ox (+ oy r) w (- h (* 2 r))) (blit-fb src ox oy fb))
    (dotimes (j r)
      (let* ((dy (- (* 2 (- r j)) 1)) (n (loop for i from 0 below r for dx = (- (* 2 (- r i)) 1)
                                               while (> (+ (* dx dx) (* dy dy)) rr) count t)))
        (glass:with-fb-clip (fb (+ ox n) (+ oy j) (- w (* 2 n)) 1) (blit-fb src ox oy fb))
        (glass:with-fb-clip (fb (+ ox n) (+ oy (- h j 1)) (- w (* 2 n)) 1) (blit-fb src ox oy fb))))
    (%paint fb ox oy (list :ring 0 0 (/ (* 4 w) *wm-scale*) (/ (* 4 h) *wm-scale*) (/ (* 4 r) *wm-scale*) 4) #x68686e)))

(defun %cap-draw-dashes (fb x y w h)
  "White and dark in turns of four pixels, counted from the screen's corner so a line that grows does not crawl."
  (let ((n (max 2 (%cap-px 4))) (flat (>= w h)))
    (loop with end = (if flat (+ x w) (+ y h))
          for at = (if flat x y) then next
          for next = (min end (* n (1+ (floor at n))))
          while (< at end)
          do (let ((color (if (evenp (floor at n)) #xffffff #x505050)))
               (if flat (glass:fb-rect fb at y (- next at) h color) (glass:fb-rect fb x at w (- next at) color))))))

(defun %cap-draw-item (fb i keep)
  (ecase (first i)
    (:tint (destructuring-bind (color a x y w h) (rest i) (glass:fb-tint fb x y w h color a keep)))
    (:rect (destructuring-bind (color x y w h) (rest i) (glass:fb-rect fb x y w h color)))
    (:dash (apply #'%cap-draw-dashes fb (rest i)))
    (:handle (%paint fb (second i) (third i) '(:rr -20 -20 40 40 20) #x606066)
     (%paint fb (second i) (third i) '(:rr -15 -15 30 30 15) #xffffff))
    (:pic (%cap-blit-round (second i) (third i) (fourth i) fb))
    (:label (destructuring-bind (x y &rest lines) (rest i)
              (let ((s (%cap-label-size)) (y (1+ y)) (x (1+ x)) (font (glass:default-font t)))
                (dolist (l lines)
                  (loop for (dx dy) in '((-1 -1) (0 -1) (1 -1) (-1 0) (1 0) (-1 1) (0 1) (1 1))
                        do (glass:fb-text fb (+ x dx) (+ y dy) l :size s :color #xffffff :font font))
                  (glass:fb-text fb x y l :size s :color #x000000 :font font)
                  (incf y (+ s (%cap-px 2)))))))
    (:cursor (%cap-draw-cursor fb (second i) (third i) (fourth i)))))

(defun %cap-draw (c fb)
  (let ((clip (clip-box fb))
        (keep (loop for s in (wm-surfaces (cap-wm c)) for v = (glass:fb-video (surf-fb s))
                    when v return (glass:fb-get-keyed fb (fifth v)))))      ; a film on a plane shows where its key is
    (dolist (i (cap-look c))
      (when (or (null clip) (box-intersect clip (%cap-item-box i)))
        (%cap-draw-item fb i keep)))))

(defun %boxes-minus (boxes less)
  (dolist (l less boxes) (setf boxes (loop for b in boxes append (box-difference b l)))))

(defun %cap-stale (old new)
  "The boxes to draw again when the items go from OLD to NEW.  A tint is flat: only where one is and the other is not."
  (let ((out '()))
    (flet ((tints (items) (remove :tint items :key #'first :test-not #'eq))
           (rest-of (items) (remove :tint items :key #'first)))
      (let ((kinds (remove-duplicates (mapcar (lambda (i) (list (second i) (third i))) (append (tints old) (tints new))) :test #'equal)))
        (dolist (k kinds)
          (flet ((of (items) (loop for i in (tints items) when (equal k (list (second i) (third i))) collect (%cap-item-box i))))
            (let ((a (of old)) (b (of new)))
              (setf out (append (%boxes-minus a b) (%boxes-minus b a) out))))))
      (let ((a (rest-of old)) (b (rest-of new)))
        (dolist (i a) (unless (member i b :test #'equal) (push (%cap-item-box i) out)))
        (dolist (i b) (unless (member i a :test #'equal) (push (%cap-item-box i) out)))))
    (remove-duplicates out :test #'equal)))

(defun %cap-show (c)
  "Bring what is on the screen up to date with the state."
  (let ((old (cap-look c)) (new (%cap-items c)) (o (cap-overlay c)))
    (unless (equal old new)
      (setf (cap-look c) new
            (overlay-stale o) (append (overlay-stale o)
                                      (loop for b in (%cap-stale old new)
                                            ;; whole blocks of a Y'CbCr screen's colour
                                            for e = (destructuring-bind (x y w h) b
                                                      (let ((x0 (* 2 (floor x 2))) (y0 (* 2 (floor y 2))))
                                                        (list x0 y0 (- (* 2 (ceiling (+ x w) 2)) x0) (- (* 2 (ceiling (+ y h) 2)) y0))))
                                            for on = (box-intersect e (%cap-screen c))
                                            when on collect on))))))

;;; ---- the end ---------------------------------------------------------------------------------

(defun %cap-end (c)
  (setf *caps* (remove c *caps*))
  (wm-remove-overlay (cap-wm c) (cap-overlay c)))

(defun %cap-remember (c)
  (when (eq (cap-kind c) :panel)
    (setf *capture-last* (list :mode (cap-mode c) :movie (cap-movie c)
                               :area (if (cap-area c) (copy-list (cap-area c)) (getf *capture-last* :area))
                               :bar-at (cap-bar-at c)))))

(defun %cap-finish (c what)
  "The choice is made: WHAT, a plist, or NIL for none.  Off the screen first, then the host is told."
  (%cap-remember c)
  (%cap-end c)
  (let ((opts *capture-options*) (panel (eq (cap-kind c) :panel)))
    (funcall (cap-done c)
             (and what
                  ;; the panel's timer and pointer are the panel's
                  (append what (list :movie (cap-movie c) :target (getf opts :target) :thumbnail (getf opts :thumbnail)
                                     :timer (if panel (getf opts :timer) 0) :pointer (and panel (getf opts :pointer))))))))

(defun %cap-take (c)
  "Capture (or Record) as things stand."
  (ecase (cap-mode c)
    (:screen (%cap-finish c (list :what :screen)))
    (:window (let ((s (or (and (null (%cap-bar-hit c (cap-x c) (cap-y c))) (%cap-window c)) (wm-topmost (cap-wm c)))))
               (when s (%cap-finish c (list :what :window :window s :box (window-box s))))))
    (:area (when (cap-area c) (%cap-finish c (list :what :area :box (cap-area c)))))))

(defun wm-capture-cancel (wm)
  "End the choice being made on the current seat's screen, as Escape does.  True if there was one."
  (let ((c (%cap-of wm))) (when c (%cap-finish c nil) t)))

;;; ---- events ----------------------------------------------------------------------------------

(defun %cap-button (c id)
  "Button ID of the panel was pressed."
  (flet ((mode (m movie) (setf (cap-mode c) m (cap-movie c) movie (cap-menu c) nil)))
    (case id
      (:close (%cap-finish c nil))
      (:screen (mode :screen nil))
      (:window (mode :window nil))
      (:area (mode :area nil))
      (:movie-screen (mode :screen t))
      (:movie-area (mode :area t))
      (:options (if (cap-menu c) (setf (cap-menu c) nil) (%cap-menu-open c)))
      (:take (%cap-take c)))))

(defun %cap-begin-area (c x y)
  (setf (cap-press c) (list :new (cap-area c)) (cap-ax c) x (cap-ay c) y (cap-cx c) x (cap-cy c) y (cap-lock c) nil (cap-area c) nil))

(defun %cap-press (c x y)
  (if (eq (cap-kind c) :quick)
      (if (eq (cap-mode c) :window) (setf (cap-press c) (list :take)) (%cap-begin-area c x y))
      (let ((row (and (cap-menu c) (%cap-menu-hit c x y))) (hit (%cap-bar-hit c x y)))
        (cond (row (setf (cap-press c) (list :menu)))
              ((and (cap-menu c) (not (eq hit :options))) (setf (cap-menu c) nil (cap-press c) (list :nothing)))
              ((eq hit t) (destructuring-bind (bx by bw bh) (%cap-bar-box c)
                            (declare (ignore bw bh))
                            (setf (cap-press c) (list :bar (- x bx) (- y by)))))
              (hit (setf (cap-press c) (list :button hit)))
              ((not (eq (cap-mode c) :area)) (setf (cap-press c) (list :take)))
              (t (let ((h (%cap-area-hit c x y)))
                   (cond ((null h) (%cap-begin-area c x y))
                         ((eq h :inside) (setf (cap-press c) (list :move x y (cap-area c))))
                         (t (setf (cap-press c) (list :size h (cap-area c)))))))))))

(defun %cap-drag (c x y dx dy)
  (let ((p (cap-press c)))
    (case (first p)
      (:new (%cap-drag-new c dx dy))
      (:move (%cap-move c (fourth p) (- x (second p)) (- y (third p))))
      (:size (%cap-resize c (second p) (third p) x y))
      (:bar (setf (cap-bar-at c) (cons (- x (second p)) (- y (third p))) (cap-menu c) nil)))))

(defun %cap-release (c x y)
  (let ((p (shiftf (cap-press c) nil)) (small (%cap-px 4)))
    (case (first p)
      (:new (let ((a (cap-area c)))
              (if (and a (>= (third a) small) (>= (fourth a) small))
                  (when (eq (cap-kind c) :quick) (%cap-take c))
                  ;; a click, not a drag: the quick way takes nothing, the panel keeps the part it had
                  (if (eq (cap-kind c) :quick) (%cap-finish c nil) (setf (cap-area c) (second p))))))
      (:take (cond ((eq (cap-mode c) :window)
                    (let ((s (%cap-window c))) (when s (%cap-finish c (list :what :window :window s :box (window-box s))))))
                   (t (%cap-take c))))
      (:button (when (eq (second p) (%cap-bar-hit c x y)) (%cap-button c (second p))))
      (:menu (let ((row (%cap-menu-hit c x y)))
               (when (integerp row) (%cap-menu-choose c row) (setf (cap-menu c) nil)))))))

(defun %cap-pointer (c mask x y)
  (let* ((was (cap-mask c)) (dx (- x (cap-x c))) (dy (- y (cap-y c))))
    (setf (cap-mask c) mask (cap-x c) x (cap-y c) y)
    (cond ((logtest 1 (logandc2 mask was)) (%cap-press c x y))
          ((logtest 1 (logandc2 was mask)) (when (cap-press c) (%cap-drag c x y dx dy) (%cap-release c x y)))
          ((cap-press c) (%cap-drag c x y dx dy)))
    (when (cap-menu c)                                       ; the row under the pointer lights up
      (let* ((row (%cap-menu-hit c x y)) (hot (and (integerp row) row)))
        (unless (eql hot (fifth (cap-menu c))) (%cap-menu-open c hot))))
    (when (member c *caps*) (%cap-show c))
    t))

(defun %cap-key (c down ks)
  (let ((new (eq (first (cap-press c)) :new)))
    (case ks
      ((#xffe1 #xffe2) (setf (cap-shift c) down (cap-lock c) nil))
      ((#xffe9 #xffea) (setf (cap-alt c) down) (when new (setf (cap-area c) (%cap-new-area c))))
      (32 (let ((was (shiftf (cap-space c) down)))           ; a held key repeats: once
            (when (and down (not was) (eq (cap-kind c) :quick) (null (cap-press c)))
              (setf (cap-mode c) (if (eq (cap-mode c) :window) :area :window)))))
      (#xff1b (when down (if (cap-menu c) (setf (cap-menu c) nil) (%cap-finish c nil))))
      ((#xff0d #xff8d) (when (and down (eq (cap-kind c) :panel) (null (cap-press c))) (%cap-take c))))
    (when (member c *caps*) (%cap-show c))
    t))                                                      ; no key goes to a window meanwhile

(defun %cap-first-area (wm)
  "The panel's part when it has none to remember: the middle of the screen."
  (let ((w (floor (* 2 (screen-w wm)) 5)) (h (floor (* 2 (screen-h wm)) 5)))
    (list (floor (- (screen-w wm) w) 2) (floor (- (screen-h wm) h) 2) w h)))

(defun wm-capture (wm done &key (kind :quick) targets movies x y)
  "Ask for a part of the current seat's screen, KIND :QUICK or :PANEL (see above).  DONE is then called with NIL, for
   nothing, or a plist: :WHAT :SCREEN, :WINDOW (and the window's surface as :WINDOW) or :AREA; :BOX (X Y W H) of the
   last two; and what the options say, :MOVIE :TIMER :TARGET :THUMBNAIL :POINTER.  TARGETS: names of places the
   panel offers to save to.  MOVIES: the host can take a film.  X, Y: where the pointer is, if that is not where its
   last event said.  One at a time: true if this one began."
  (unless (%cap-of wm)
    (let* ((seat (cur-seat wm)) (last (and (eq kind :panel) *capture-last*)) (box (getf last :area))
           (box (if (and box (getf *capture-options* :remember) (box-inside-p box (screen-box wm))) box (%cap-first-area wm)))
           (c (make-cap :wm wm :kind kind :done done :targets targets :movies movies
                        :x (or x (seat-px seat)) :y (or y (seat-py seat))
                        :mode (if last (getf last :mode) :area) :movie (and movies (getf last :movie))
                        :bar-at (getf last :bar-at) :area (and last box)))
           (o (make-overlay)))
      (when (and targets (>= (getf *capture-options* :target) (length targets)))
        (setf *capture-options* (list* :target 0 *capture-options*)))
      (setf (overlay-draw o) (lambda (fb) (%cap-draw c fb))
            (overlay-boxes o) (lambda () (loop for i in (cap-look c) unless (eq (first i) :tint) collect (%cap-item-box i)))
            (overlay-pointer o) (lambda (mask x y) (%cap-pointer c mask x y))
            (overlay-key o) (lambda (down ks) (%cap-key c down ks))
            (overlay-gone o) (lambda () (setf *caps* (remove c *caps*)) (funcall done nil))
            (cap-overlay c) o
            (cap-look c) (%cap-items c)
            *caps* (cons c *caps*))
      (wm-add-overlay wm o)
      t)))

;;; ---- a notice --------------------------------------------------------------------------------

(defun wm-notice (wm text &key button on-button dot)
  "A small plate with TEXT at the bottom of the current seat's screen, over everything, the desk going on under it: a
   countdown, a film being taken.  BUTTON: words to press on it, which calls ON-BUTTON.  DOT: a red dot before the text.
   A function: called with a string it shows that instead, with NIL it takes the plate away; with :BOX it says where."
  (let ((o (make-overlay)) (fb nil) (at '(0 0 1 1)) (button-x nil) (down nil) (seat (cur-seat wm)))
    (labels ((render ()
               (let* ((pad (%cap-px 14)) (h (%cap-px 36)) (dw (if dot (%cap-px 18) 0)) (tw (%cap-text-width text))
                      (bw (if button (+ (%cap-text-width button :bold t) (* 2 (%cap-px 12))) 0))
                      (w (+ pad dw tw pad bw)))
                 (setf fb (glass:make-framebuffer w h +cap-bg+ :xrgb))
                 (when dot (%paint fb pad (floor h 2) '(:rr 0 -20 40 40 20) #xff453a))
                 (%cap-text fb (+ pad dw) (floor h 2) text)
                 (when button
                   (setf button-x (- w bw (%cap-px 4)))
                   (%paint fb button-x (%cap-px 5) (list :rr 0 0 (/ (* 4 bw) *wm-scale*) 104 24) #x5a5a62)
                   (%cap-text fb (+ button-x (%cap-px 12)) (floor h 2) button :bold t))
                 (setf at (list (floor (- (screen-w wm) w) 2) (- (screen-h wm) h (%cap-px 24)) w h))))
             (in (x y) (destructuring-bind (bx by w h) at (and (<= bx x) (< x (+ bx w)) (<= by y) (< y (+ by h))))))
      (render)
      (setf (overlay-draw o) (lambda (screen) (%cap-blit-round fb (first at) (second at) screen))
            (overlay-boxes o) (lambda () (list at))
            (overlay-pointer o) (lambda (mask x y)
                                  (let ((on (and button (in x y) (>= (- x (first at)) button-x))))
                                    (cond (down (unless (logtest mask 1)
                                                  (setf down nil)
                                                  (when on (funcall on-button)))
                                                t)
                                          ((and (in x y) (logtest mask 7)) (setf down t) t)))))
      (wm-add-overlay wm o)
      (lambda (new)
        (let ((*seat* seat))
          (cond ((eq new :box) at)
                ((null new) (wm-remove-overlay wm o))
                ((string/= new text)
                 (let ((old at))
                   (setf text new) (render)
                   (setf (overlay-stale o) (list* old at (overlay-stale o)))))))))))
