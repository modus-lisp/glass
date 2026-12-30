;;;; look.lisp -- the desk's look: the colours things are drawn in, and the parts they are drawn with.
;;;;
;;;; An application does not choose colours.  It asks for what a colour is for -- (LOOK :PAPER), (LOOK :INK) -- and
;;;; gets the desk's, dark or light, as it is now; USE-LOOK changes them all at once.  The parts are OPEN LOOK's:
;;;; a raised plate, a sunken pane, a button with round ends, the setting whose check overshoots its box, a field
;;;; that is a line to write on, a scrollbar whose elevator rides a cable.  In the dark they have relief, light from
;;;; the upper left; in the light they are OpenWindows's black lines on white.
;;;;
;;;; THE DARK LOOK IS GREY: its steps differ in lightness alone, so nothing leans to blue, or to brown beside the
;;;; workspace's green.  Text on each step was measured: ink at least 8:1, dim at least 4:1.

(in-package #:glass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *look-roles*
    #(:paper      ; a window's background, its frame's and a menu's
      :well       ; what is sunk into it: a pane of text, a pressed button, the title bar with the keyboard
      :plate      ; what stands out of it: a button, a corner to resize by
      :row        ; a row of a list
      :head       ; a heading's band
      :grid       ; a thin line between things
      :sel        ; what is selected
      :hi :lo     ; relief: the edge the light falls on, and the edge in shadow
      :edge       ; the far edge of what is sunk; the trough of a meter, the cable of a scrollbar
      :ink :soft :dim   ; text; text that matters less; labels, and what cannot be chosen
      :line       ; an outline
      :warm       ; the one warm colour: where the typing goes, and little else
      :good :busy :bad  ; states: on or done, waiting, failed
      :workspace)       ; the desk itself, where it is one colour
    "What a colour can be asked for as.")
  (defun %look-index (role) (or (position role *look-roles*) (error "no colour is called ~s: one of ~a" role *look-roles*))))

(defparameter *looks*
  '((:light :paper #xFFFFFF :well #xFFFFFF :plate #xFFFFFF :row #xF4F4F4 :head #xE6E6E6 :grid #xC8C8C8 :sel #xD6D6D6
            :hi #x000000 :lo #x000000 :edge #xC8C8C8 :ink #x000000 :soft #x333333 :dim #x666666 :line #x000000
            :warm #xB8481C :good #x1D7A3E :busy #x8A5A00 :bad #xB3261E :workspace #x409FBE)
    (:dark :paper #x282828 :well #x1E1E1E :plate #x373737 :row #x2E2E2E :head #x363636 :grid #x3B3B3B :sel #x464646
           :hi #x5A5A5A :lo #x101010 :edge #x484848 :ink #xEBEBEB :soft #xC4C4C4 :dim #xA9A9A9 :line #x101010
           :warm #xE89C76 :good #x5ABE82 :busy #xE8C06A :bad #xF0786E :workspace #x2C5C67))
  "The looks USE-LOOK knows, (NAME ROLE COLOUR ...) each.")

(defun %look-vector (name)
  (let ((l (rest (or (assoc name *looks*) (error "no look ~s: one of ~{~s~^, ~}" name (mapcar #'first *looks*))))))
    (map 'vector (lambda (r) (getf l r)) *look-roles*)))

(defvar *look* :dark "The look in use (USE-LOOK).")
(defvar *look-colours* (%look-vector *look*) "Its colours, in *LOOK-ROLES*' order.")

(defmacro look (role)
  "The colour of ROLE, a keyword of *LOOK-ROLES*, in the look in use.  Ask when drawing: it can change."
  (if (keywordp role) `(svref *look-colours* ,(%look-index role)) `(svref *look-colours* (%look-index ,role))))

(defun use-look (name)
  "NAME's colours (:DARK or :LIGHT) from now on.  Drawing again what is drawn already is the caller's business."
  (setf *look-colours* (%look-vector name) *look* name))

(declaim (inline relief-p))
(defun relief-p () "Do things stand out and sink in, or are they outlines?" (/= (look :hi) (look :lo)))

;;; ---- parts -----------------------------------------------------------------------------------
;;; L is a line's thickness in pixels, for a screen of more than one to the point.

(defun fb-relief (fb x y w h &key down (l 1) (hi (look :hi)) (lo (look :lo)) (edge (if (relief-p) (look :edge) (look :line))))
  "The edges of a W x H box at (X,Y): raised, lit at the top and left; DOWN, sunk."
  (let ((a (if down lo hi)) (b (if down edge lo)))
    (fb-rect fb x y w l a) (fb-rect fb x y l h a)
    (fb-rect fb x (+ y (- h l)) w l b) (fb-rect fb (+ x (- w l)) y l h b)))

(defun fb-plate (fb x y w h &key down (l 1) (face (if down (look :well) (look :plate))))
  "A raised plate, or DOWN a sunken pane, FACE inside its edges."
  (fb-rect fb x y w h face)
  (fb-relief fb x y w h :down down :l l))

(defun fb-pane (fb x y w h &key (l 1) (face (look :well)))
  "A pane sunk into the window: a list, a page of text, a picture."
  (fb-plate fb x y w h :down t :l l :face face))

(defun fb-groove (fb x y w &optional (l 1))
  "A line scored across a window or a menu, W long."
  (if (relief-p)
      (progn (fb-rect fb x y w l (look :lo)) (fb-rect fb x (+ y l) w l (look :edge)))
      (fb-rect fb x y w l (look :line))))

(defun fb-round (fb x y w h r color &optional (below color))
  "A filled W x H box at (X,Y), its corners rounded to radius R (at most half its height: a capsule); its lower half
   in BELOW."
  (let* ((r (min r (floor w 2) (floor h 2))) (d (* 2 r)) (half (ceiling h 2)))
    (dotimes (i r)
      (let* ((dy (- d (* 2 i) 1))                       ; twice the row's distance from the corner's centre
             (in (floor (1+ (- d (isqrt (max 0 (- (* d d) (* dy dy)))))) 2)))
        (fb-rect fb (+ x in) (+ y i) (- w (* 2 in)) 1 color)
        (fb-rect fb (+ x in) (+ y h -1 (- i)) (- w (* 2 in)) 1 below)))
    (when (> h d)
      (let ((top (max 0 (- half r))))
        (fb-rect fb x (+ y r) w top color)
        (fb-rect fb x (+ y r top) w (- h d top) below)))))

(defun fb-capsule (fb x y w h &key down (l 1) (face (if down (look :well) (look :plate))) (r (floor h 2)))
  "A button's shape: round ends, lit from above, or DOWN pressed in."
  (if (relief-p)
      (fb-round fb x y w h r (if down (look :lo) (look :hi)) (if down (look :hi) (look :lo)))
      (fb-round fb x y w h r (look :line)))
  ;; without relief a line does it, twice as heavy below, and pressed is dark inside
  (let ((heavy (if (relief-p) l (* 2 l))))
    (fb-round fb (+ x l) (+ y l) (- w l heavy) (- h l heavy) (max 0 (- r l))
              (if (and down (not (relief-p))) (look :sel) face))))

(defun fb-tri (fb x y size color &optional (way :down) (paper nil) (l 1))
  "A hollow triangle in a SIZE x SIZE square at (X,Y), pointing :DOWN, :UP or :RIGHT; PAPER is inside it (NIL: solid)."
  (let* ((n (logior size 1)) (half (floor n 2)))
    (flet ((solid (in color)
             ;; rows, or columns, from the wide end, two pixels narrower each; IN is taken off every side
             (loop for i from in to (- half in)
                   for from = (+ i in) for len = (- n (* 2 from))
                   while (plusp len)
                   do (let ((at (+ i (floor half 2))))
                        (ecase way
                          (:down (fb-rect fb (+ x from) (+ y at) len 1 color))
                          (:up (fb-rect fb (+ x from) (+ y (- n 1 at)) len 1 color))
                          (:right (fb-rect fb (+ x at) (+ y from) 1 len color)))))))
      (solid 0 color)
      (when paper (solid l paper)))))

(defun %part-text (fb x y w h text color size font &optional (align :middle))
  "TEXT in the middle of a W x H box at (X,Y), or from its :LEFT; its capitals in the middle of the height."
  (let ((tw (text-width text :size size :font font)) (asc (text-ascent font size)))
    (fb-text fb (if (eq align :left) x (+ x (max 0 (floor (- w tw) 2))))
             ;; a capital is about 7/10 of the size tall
             (- (+ y (floor (+ h (round (* size 7) 10)) 2)) asc)
             text :size size :color color :font font)))

(defun fb-button (fb x y w h label &key on default menu dim (color nil) (size 12) (font (default-font)) (l 1))
  "An OPEN LOOK button: LABEL in a capsule W x H at (X,Y).  ON: pressed in, a choice that is made.  DEFAULT: the ring of
   the one Return would press.  MENU: a mark that it opens a menu.  DIM: it cannot be pressed now.  COLOR: its text's."
  (when default
    (let ((g (* 2 l)))
      (fb-round fb (- x g l) (- y g l) (+ w (* 2 (+ g l))) (+ h (* 2 (+ g l))) (+ (floor h 2) g l) (look :dim))
      (fb-round fb (- x g) (- y g) (+ w (* 2 g)) (+ h (* 2 g)) (+ (floor h 2) g) (look :paper))))
  (fb-capsule fb x y w h :down on :l l)
  (let ((ink (cond (color) (dim (look :dim)) (t (look :ink)))) (mark (if menu (+ 7 (* 9 l)) 0)))
    (%part-text fb x y (- w mark) h label ink size font)
    (when menu (fb-tri fb (- (+ x w) mark) (+ y (floor (- h (* 9 l)) 2)) (* 9 l) ink :down (look :plate) l))))

(defun button-width (label &key menu (size 12) (font (default-font)) (l 1))
  "How wide a button LABEL wants."
  (+ (text-width label :size size :font font) (* 24 l) (if menu (+ 7 (* 9 l)) 0)))

(defun fb-choice (fb x y w h label on &key (size 12) (font (default-font)) (l 1))
  "One of a row of choices that touch, of which one is made: a square plate, pressed in when ON."
  (cond ((relief-p) (fb-plate fb x y w h :down on :l l))
        (t (fb-rect fb x y w h (look :plate)) (fb-frame fb x y w h (look :line) (if on (* 2 l) l))))
  (%part-text fb x y w h label (if on (look :ink) (look :dim)) size font))

(defun fb-check (fb x y on &key (size 13) (l 1))
  "A box to check, SIZE square; the mark, when ON, goes past its corner."
  (if (relief-p) (fb-plate fb x y size size :l l) (fb-frame fb x y size size (look :line) l))
  (when on
    (let ((ink (look :ink)) (n (floor size 3)))
      (dotimes (i n) (fb-rect fb (+ x l l i) (+ y (floor size 2) i -1) (* 2 l) (* 2 l) ink))
      (dotimes (i (- size n -2)) (fb-rect fb (+ x l l n (floor (* i 3) 4)) (+ y (floor size 2) n -1 (- i)) (* 2 l) (* 2 l) ink)))))

(defun %part-fit (text w size font keep)
  "TEXT, or as much of its KEEP (:START or :END) as W pixels hold."
  (loop while (and (plusp (length text)) (> (text-width text :size size :font font) w))
        do (setf text (if (eq keep :end) (subseq text 1) (subseq text 0 (1- (length text))))))
  text)

(defun fb-field (fb x y w h text &key on hint (size 12) (font (default-font)) (l 1))
  "A line to write on: TEXT, or HINT when there is none; ON, it is being typed into: the caret shows, and the end of
   a text longer than the line."
  (let* ((base (+ y (- h l 1))) (empty (zerop (length text))) (room (- w (if on (* 8 l) 0))))
    (fb-rect fb x base w l (if on (look :warm) (look :dim)))
    (let ((end (if (and empty (not on))
                   (%part-text fb x y w (- h 2) (%part-fit (or hint "") room size font :start) (look :dim) size font :left)
                   (%part-text fb x y w (- h 2) (%part-fit text room size font (if on :end :start)) (look :ink) size font :left))))
      (when on
        ;; OPEN LOOK's caret, a triangle standing on the line where the next letter goes
        (dotimes (i (* 4 l)) (fb-rect fb (- (+ end (* 4 l)) i) (- base (* 4 l) (- i)) (1+ (* 2 i)) 1 (look :warm)))))
    text))

(defparameter *look-series*
  '((:dark #x6AB0FF #xFFB454 #x5FD38A #xC78BFF #xFF7A90 #x4FD1C5 #xE6D35A #xA9A9A9)
    (:light #x2A6FC9 #xC2660A #x1D7A3E #x8447C4 #xC92C4C #x0E7F78 #x857100 #x6A6A6A))
  "What a chart's kinds of thing are told apart by, in order.")

(defun look-series (n)
  "The colour of a chart's series N, from 0."
  (nth (mod n 8) (rest (or (assoc *look* *look-series*) (first *look-series*)))))

(defconstant +scrollbar-width+ 16 "A scrollbar's, in design pixels.")

(defun fb-scrollbar (fb x y h at shown &key (l 1))
  "A scrollbar H tall at (X,Y): a cable between two anchors, thick where the part in view is, and the elevator with an
   arrow at each end.  AT and SHOWN, 0 to 1000: how far down the view starts, and how much of the whole is in view.
   (values TOP HEIGHT) of the elevator."
  (let* ((w (* l +scrollbar-width+)) (a (* 7 l)) (top (+ y a (* 3 l))) (n (- h (* 2 (+ a (* 3 l))))) (e (* 44 l)) (third (floor e 3))
         (shown (max 0 (min 1000 shown))) (at (max 0 (min at (- 1000 shown))))
         (cy (+ top (floor (* at n) 1000))) (ch (max 1 (floor (* shown n) 1000))))
    (flet ((plate (y h) (if (relief-p) (fb-plate fb x y w h :l l)
                            (progn (fb-rect fb x y w h (look :plate)) (fb-frame fb x y w h (look :line) l)))))
      (plate y a) (plate (+ y (- h a)) a)
      (fb-rect fb (+ x (* 7 l)) top (* 2 l) n (look :edge))
      (fb-rect fb (+ x (* 6 l)) cy (* 4 l) ch (look :dim))
      (if (or (>= shown 1000) (< n e))
          (values top 0)
          (let ((ey (+ top (floor (* at (- n e)) (- 1000 shown)))))
            (plate ey third) (plate (+ ey third) (- e (* 2 third))) (plate (+ ey (- e third)) third)
            (fb-tri fb (+ x (* 4 l)) (+ ey (* 3 l)) (* 7 l) (if (zerop at) (look :dim) (look :ink)) :up (look :plate) l)
            (fb-tri fb (+ x (* 4 l)) (+ ey (- e third) (* 3 l)) (* 7 l) (if (>= (+ at shown) 1000) (look :dim) (look :ink)) :down (look :plate) l)
            (values ey e))))))

(defun fb-slider (fb x y w at &key (l 1))
  "A slider W long at (X,Y), 18 design pixels tall: its bar full up to the knob, which is AT of 1000 along."
  (let* ((bar (+ y (* 7 l))) (k (* 10 l)) (kx (+ x (floor (* (- w k) (max 0 (min 1000 at))) 1000))))
    (fb-round fb x bar w (* 5 l) (* 2 l) (look :lo) (look :lo))
    (fb-round fb (+ x l) (+ bar l) (- w l l) (* 3 l) l (if (relief-p) (look :edge) (look :plate)))
    (fb-round fb (+ x l) (+ bar l) (max 0 (- kx x)) (* 3 l) l (look :dim))
    (fb-capsule fb kx y k (* 18 l) :r (* 3 l) :l l)
    kx))
