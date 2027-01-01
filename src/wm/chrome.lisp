;;;; src/wm/chrome.lisp — how the window manager looks: density, the window's frame, blits, menus.
;;;;
;;;; OPEN LOOK as OpenWindows drew it on a workstation's screen in 1990 (or that in the dark: WM-SET-LOOK): white windows inside a black line, resize
;;;; corners at all four, the title in bold, the window menu's button at its left, a rule under it --
;;;; and for the window that has the keyboard a heavy one, and another above.  The sizes were measured on a picture
;;;; of that screen; the text and the button are its own bitmaps (openlook.lisp).
;;;;
;;;; It had no close box: a window goes by its menu.  A finger wants one, so title bars drawn larger than the
;;;; mouse's have it (*WM-TITLE-BUTTONS*).

(in-package #:glass.wm)

;;; ---- density -------------------------------------------------------------------------------

(defconstant +wm-titleh-1x+ 22 "The title bar's height, its rule included, in DESIGN pixels (1x).")
(defconstant +wm-border-1x+ 6  "A window's frame, its outline included, in DESIGN pixels (1x).")
(defconstant +menu-itemh-1x+ 18 "Height of one menu item, in DESIGN pixels (1x).")
(defconstant +menu-titleh-1x+ 27 "Height of a menu above its first item, in DESIGN pixels (1x).")
(defconstant +menu-foot-1x+ 8 "And below its last.")

(defvar *wm-scale* 1
  "The density the chrome is drawn and hit-tested at: 1 is a workstation's.  A host on
   a dense screen (a phone at one desk pixel per device pixel) sets it to 2 for touch-sized
   title bars and menu rows.  Drawing and hit testing both read it, so they cannot disagree.")

(defvar *wm-title-scale* nil
  "The title bars' own density, or NIL for *WM-SCALE*'s.  The rack (rack.lisp) draws its title
   bars smaller than the menus: on a phone a 44-pixel bar over every window of a rack of three is
   a sixth of the screen, while a menu row still wants a finger's height.")

(defvar *wm-title-buttons* :touch
  "A close box and a settings button at the right of the title bar?  T, NIL, or :TOUCH: only where title bars are
   drawn larger than 1x, for a finger.  Without them both are in the window's menu, as OPEN LOOK had it.")

(declaim (inline title-scale))
(defun title-scale () (or *wm-title-scale* *wm-scale*))

(defun title-buttons-p ()
  (if (eq *wm-title-buttons* :touch) (> (title-scale) 1) *wm-title-buttons*))

(declaim (inline %px))
(defun %px (n) "N design pixels at the current density, at least one." (max 1 (round (* n *wm-scale*))))

(declaim (inline wm-titleh wm-border))
(defun wm-titleh ()
  "The title bar's height: 0 when *WM-TITLE-SCALE* is 0 -- no title bars (the rack's units)."
  (if (eql *wm-title-scale* 0) 0 (max 1 (round (* +wm-titleh-1x+ (title-scale))))))
(defun wm-border ()
  "The frame's thickness: a line only when *WM-TITLE-SCALE* is 0 (the rack's units)."
  (if (eql *wm-title-scale* 0) (%px 1) (%px +wm-border-1x+)))
(defun wm-size (n) "A chrome text size N at the current density." (%px n))
(defun menu-itemh () (%px (if (glass:relief-p) 20 +menu-itemh-1x+)))
(defun menu-titleh () (%px (if (glass:relief-p) 33 +menu-titleh-1x+)))      ; room for the line scored under it

;;; ---- colours ---------------------------------------------------------------------------------
;;; The desk's look (look.lisp), which the applications draw in too: a frame and what is in it are one surface.  In the
;;; dark it has relief; the light one is OpenWindows on a screen of black and white, all of it lines.

(define-symbol-macro *wm-look* glass:*look*)
(define-symbol-macro *wm-looks* glass:*looks*)
(define-symbol-macro *wm-paper* (glass:look :paper))
(define-symbol-macro *wm-ink* (glass:look :ink))
(define-symbol-macro *wm-line* (glass:look :line))
(define-symbol-macro *wm-dim* (glass:look :dim))
(define-symbol-macro *wm-bg* (glass:look :workspace))

;;; ---- shapes ----------------------------------------------------------------------------------

(defun fb-capsule (fb x y w h &key (radius (floor h 2)) (line 1) (heavy line) (ink *wm-line*) (paper *wm-paper*))
  "An outline with round ends: LINE thick at the top and left, HEAVY at the bottom and right, PAPER inside."
  (glass:fb-round fb x y w h radius ink)
  (glass:fb-round fb (+ x line) (+ y line) (- w line heavy) (- h line heavy) (max 0 (- radius line)) paper))

(defun wm-submenu-arrow (fb x y color &optional (paper *wm-paper*))
  "The hollow arrow of an item with a menu of its own, 8 x 9 design pixels at (X,Y)."
  (let* ((w (%px 8)) (h (logior 1 (%px 9))) (half (floor h 2)) (line (%px 1)))
    (flet ((tri (x y w half color)
             (loop for i from (- half) to half
                   for n = (- w (floor (* (abs i) w) (1+ half)))
                   do (glass:fb-rect fb x (+ y half i) n 1 color))))
      (tri x y w half color)
      ;; and the same smaller, inside it
      (let ((ih (- half line line)))
        (when (plusp ih) (tri (+ x line) (+ y (- half ih)) (max 1 (- w (* 3 line))) ih paper))))))

;;; ---- the title bar ---------------------------------------------------------------------------

(defun wm-menu-button-box ()
  "The window menu button's (values X Y SIZE) inside a title bar, at the current density.  One
   definition, read by the renderer and the hit test, so the two cannot drift."
  (let ((s (title-scale)))
    (values (max 1 (round (* (if (glass:relief-p) 3 9) s))) (max 1 (round (* 2 s))) (max 4 (round (* (if (glass:relief-p) 15 16) s))))))

(defun wm-close-button-box (width)
  "The close box's (values X Y SIZE) inside a title bar WIDTH wide: the window button's square, mirrored
   to the right-hand end."
  (multiple-value-bind (pad py size) (wm-menu-button-box)
    (values (- width pad size) py size)))

(defun wm-props-button-box (width)
  "The settings button's (values X Y SIZE) inside a title bar WIDTH wide: the square left of the close box."
  (multiple-value-bind (pad py size) (wm-menu-button-box)
    (values (- width pad (* 2 size) (floor pad 2)) py size)))

(defun %button (tb bx by bs)
  "A square button's outline, as the window button's: a line, two at the right and the bottom, the corners off."
  (if (glass:relief-p)
      (glass:fb-plate tb bx by bs bs :l (%px 1))
      (fb-capsule tb bx by bs bs :radius (%px 2) :line (%px 1) :heavy (%px 2))))

(defun wm-render-titlebar (title width &key (close (title-buttons-p)) (props nil) pin focus)
  "A framebuffer of a title bar WIDTH px wide: the window menu's button at the left (PIN: the pushpin of a menu
   kept open), the bold title centred, (CLOSE) a close box at the right and (PROPS) a settings button beside it,
   three sliders.  FOCUS: it has the keyboard, and in a look with relief the bar is sunk.  A title too long for the room between them is cut.  The rules are WM-FRAME's."
  (let* ((*wm-scale* (title-scale))      ; the bar is drawn at the title bars' density
         (h (wm-titleh))
         (tb (glass:make-framebuffer (max 1 width) h *wm-paper*)))
    (when (and focus (glass:relief-p)) (glass:fb-pane tb 0 0 (max 1 width) (- h (%px 3)) :l (%px 1)))
    (multiple-value-bind (bx by bs) (wm-menu-button-box)
      (cond (pin (glass:olgl tb bx (+ by (%px 1)) 20 (%px 12) *wm-ink*))
            ((glass:relief-p)
             (%button tb bx by bs)
             (glass:fb-tri tb (+ bx (%px 3)) (+ by (%px 3)) (- bs (%px 6)) *wm-ink* :down (glass:look :plate) (%px 1)))
            (t (glass:olgl tb bx by 22 (%px 12) *wm-ink*))))
    (setf close (and close (not pin) (> width (* 4 h))))
    (when close
      (multiple-value-bind (bx by bs) (wm-close-button-box width)
        (%button tb bx by bs)
        ;; an X, inset a third of the box, a stroke as thick as the density
        (let* ((in (max 2 (floor bs 3))) (n (- bs (* 2 in))) (th (%px 1)))
          (dotimes (i n)
            (glass:fb-rect tb (+ bx in i) (+ by in i) th th *wm-ink*)
            (glass:fb-rect tb (+ bx in (- n 1 i)) (+ by in i) th th *wm-ink*)))))
    (setf props (and props (title-buttons-p) (> width (* 5 h))))
    (when props
      (multiple-value-bind (bx by bs) (wm-props-button-box width)
        (%button tb bx by bs)
        ;; three lines, a knob on each
        (let* ((in (max 2 (floor bs 4))) (n (- bs (* 2 in))) (th (%px 1)) (k (max 2 (* 2 th))))
          (loop for i from 0 below 3 for knob in '(2/3 1/4 1/2)
                for y = (+ by in (round (* i (- n th)) 2))
                do (glass:fb-rect tb (+ bx in) y n th *wm-ink*)
                   (glass:fb-rect tb (+ bx in (round (* knob (- n k)))) (- y th) k (* 3 th) *wm-ink*)))))
    (multiple-value-bind (bx by bs) (wm-menu-button-box)
      (let* ((size (wm-size 12)) (font (glass:default-font t))
             (gap (%px 6))
             (left (+ bx bs gap))
             (right (- width (cond (props (- width (wm-props-button-box width))) (close (- width (wm-close-button-box width))) (t bx)) gap))
             (title (wm-fit-title title size font (- right left)))
             (tw (glass:text-width title :size size :font font)))
        ;; its capitals centred on the button
        (glass:fb-text tb (max left (min (floor (- width tw) 2) (- right tw)))
                       (- (+ by (%px 12)) (glass:text-ascent font size)) title
                       :size size :color (if (or focus pin (not (glass:relief-p))) *wm-ink* *wm-dim*) :font font)))
    tb))

(defun wm-fit-title (title size font room)
  "TITLE, or its beginning and three dots when it is wider than ROOM."
  (if (<= (glass:text-width title :size size :font font) room)
      title
      (loop for n from (1- (length title)) downto 1
            for s = (concatenate 'string (string-right-trim " " (subseq title 0 n)) "...")
            when (<= (glass:text-width s :size size :font font) room) do (return s)
            finally (return ""))))

;;; ---- blits -----------------------------------------------------------------------------------

(defun blit-fb-scaled (src ox oy dst scale)
  "Copy SRC into DST at (OX,OY) magnified by SCALE, honouring DST's clip -- an app drawn in points
   onto a screen of more pixels to the point (WM-SET-DENSITY).  The McCLIM desktop's (backend/wm.lisp),
   for the same reason: glass's own FB-BLIT-SCALED fast path ignores the clip, and the rack clips
   every window to its slot.

   THE SAME SHAPE AS BLIT-FB AND FOR THE SAME REASON.  The first version of this went through
   FB-GET and FB-PUT per pixel, which is a bounds check, a multiply and — because FB-PUT
   touches the generation counter — a write to shared state, two and a half million times for
   one magnified window.  The desktop crawled.  Nothing about magnifying is expensive; doing
   it a pixel at a time through an interface built for drawing single pixels is.

   So: the column map is computed ONCE per blit rather than per pixel, and each destination
   row is built once and then REPLACEd for the rows that repeat it — at an integer scale that
   is one row of work for SCALE rows of output, and the copies are memcpy.  The generation is
   touched once at the end, which is what it means: this framebuffer changed.

   A non-:XRGB framebuffer on either side goes through GLASS:FB-BLIT-SCALED-CLIPPED, the same
   shape plane by plane."
  (unless (and (eq (glass:fb-format src) :xrgb) (eq (glass:fb-format dst) :xrgb))
    (return-from blit-fb-scaled (glass:fb-blit-scaled-clipped dst src ox oy scale)))
  (locally (declare (optimize (speed 3) (safety 0)))
  (let* ((sw (glass:fb-width src)) (sh (glass:fb-height src))
         (spx (glass:fb-pixels src)) (dpx (glass:fb-pixels dst))
         (dw (glass:fb-width dst)) (dh (glass:fb-height dst))
         (ow (max 1 (round (* sw scale)))) (oh (max 1 (round (* sh scale))))
         (clip (glass:fb-clip dst))
         (cx0 (if clip (the fixnum (first clip)) 0)) (cy0 (if clip (the fixnum (second clip)) 0))
         (cx1 (if clip (the fixnum (third clip)) dw)) (cy1 (if clip (the fixnum (fourth clip)) dh))
         (dx0 (max 0 ox cx0)) (dx1 (min dw (+ ox ow) cx1)))
    (declare (type (simple-array (unsigned-byte 32) (*)) spx dpx)
             (fixnum sw sh dw dh ox oy ow oh cx0 cy0 cx1 cy1 dx0 dx1))
    (when (< dx0 dx1)
      ;; WHICH SOURCE COLUMN EACH DESTINATION COLUMN COMES FROM, once.  This is the whole of
      ;; the arithmetic the per-pixel version repeated for every row.
      (let ((cols (make-array (- dx1 dx0) :element-type 'fixnum))
            (row  (make-array (- dx1 dx0) :element-type '(unsigned-byte 32)))
            (last-sy -1))
        (declare (type (simple-array fixnum (*)) cols)
                 (type (simple-array (unsigned-byte 32) (*)) row)
                 (fixnum last-sy))
        (dotimes (i (- dx1 dx0))
          (setf (aref cols i)
                (min (1- sw) (the fixnum (floor (* (- (+ dx0 i) ox) sw) ow)))))
        (dotimes (oy* oh)
          (declare (fixnum oy*))
          (let ((dy (+ oy oy*)))
            (declare (fixnum dy))
            (when (and (< -1 dy dh) (<= cy0 dy) (< dy cy1))
              (let ((sy (min (1- sh) (the fixnum (floor (* oy* sh) oh)))))
                (declare (fixnum sy))
                ;; Rebuild the row only when the SOURCE row changes; at an integer scale that
                ;; is once per SCALE output rows and the rest are memcpy.
                (unless (= sy last-sy)
                  (let ((srow (* sy sw)))
                    (declare (fixnum srow))
                    (dotimes (i (- dx1 dx0))
                      (setf (aref row i) (aref spx (+ srow (aref cols i))))))
                  (setf last-sy sy))
                (replace dpx row :start1 (+ (* dy dw) dx0) :end1 (+ (* dy dw) dx1)))))))
      (glass:fb-touch dst))))
  dst)


(defun blit-fb (src ox oy dst)
  "Copy framebuffer SRC into DST with its top-left at (OX,OY), honouring DST's clip.  Each visible
   row is one REPLACE.  A non-:XRGB framebuffer on either side goes through FB-BLIT-CLIPPED."
  (unless (and (eq (glass:fb-format src) :xrgb) (eq (glass:fb-format dst) :xrgb))
    (return-from blit-fb (glass:fb-blit-clipped dst src ox oy)))
  (locally (declare (optimize (speed 3) (safety 0)))
    (let* ((sw (glass:fb-width src)) (sh (glass:fb-height src))
           (spx (glass:fb-pixels src)) (dpx (glass:fb-pixels dst))
           (dw (glass:fb-width dst)) (dh (glass:fb-height dst))
           (clip (glass:fb-clip dst))
           (cx0 (if clip (the fixnum (first clip)) 0)) (cy0 (if clip (the fixnum (second clip)) 0))
           (cx1 (if clip (the fixnum (third clip)) dw)) (cy1 (if clip (the fixnum (fourth clip)) dh)))
      (declare (type (simple-array (unsigned-byte 32) (*)) spx dpx)
               (fixnum sw sh dw dh ox oy cx0 cy0 cx1 cy1))
      (let ((x0 (max 0 ox cx0)) (x1 (min dw (+ ox sw) cx1)) (y0 (max 0 oy cy0)) (y1 (min dh (+ oy sh) cy1)))
        (declare (fixnum x0 x1 y0 y1))
        (when (and (< x0 x1) (< y0 y1))
          (if (and (<= (- x1 x0) glass::+narrow+) (not (eq spx dpx)))
              (glass::%narrow-copy dpx dw x0 y0 spx sw (- x0 ox) (- y0 oy) (- x1 x0) (- y1 y0))
              (loop for dy fixnum from y0 below y1
                    do (let ((drow (* dy dw)) (srow (+ (* (- dy oy) sw) (- x0 ox))))
                         (declare (fixnum drow srow))
                         (replace dpx spx :start1 (+ drow x0) :end1 (+ drow x1) :start2 srow)))))))))

;;; ---- the frame ---------------------------------------------------------------------------------

(defun wm-corner-size () "A resize corner's (values ARM THICKNESS): how long its two arms are, and how wide."
  (values (%px 12) (%px 6)))

(defun wm-corners (fb x y w h)
  "The four resize corners of a frame whose box is X Y W H: a hollow L over each corner of the outline."
  (multiple-value-bind (n th) (wm-corner-size)
    (let ((l (%px 1)))
      (flet ((corner (right bottom)
               ;; the L in black, then in white a line's thickness inside itself
               (flet ((bar (ax ay bw bh c)          ; AX AY from the corner inward
                        (glass:fb-rect fb (if right (- (+ x w) ax bw) (+ x ax)) (if bottom (- (+ y h) ay bh) (+ y ay)) bw bh c)))
                 (bar 0 0 n th *wm-line*) (bar 0 0 th n *wm-line*)
                 (let ((face (if (glass:relief-p) (glass:look :plate) *wm-paper*)))
                   (bar l l (- n l l) (- th l l) face) (bar l l (- th l l) (- n l l) face))
                 (when (glass:relief-p)              ; the light on the edges that face it
                   (let ((x0 (if right (- (+ x w) n) x)) (y0 (if bottom (- (+ y h) th) y)))
                     (glass:fb-rect fb (+ x0 l) (+ y0 l) (- n l l) l (glass:look :hi)))
                   (let ((x0 (if right (- (+ x w) th) x)) (y0 (if bottom (- (+ y h) n) y)))
                     (glass:fb-rect fb (+ x0 l) (+ y0 l) l (- n l l) (glass:look :hi)))))))
        (corner nil nil) (corner t nil) (corner nil t) (corner t t)))))

(defun wm-frame (fb cx cy cw ch deco content-fn &key (rule t) (corners t) sunk)
  "Draw a decorated window: DECO title bar above the content at (CX,CY) size (CW,CH), the content
   via CONTENT-FN, and the frame round both.  RULE: the line under the title, T, or :FOCUS for the window with the
   keyboard; CORNERS: it can be resized; SUNK: the content is a pane sunk in the frame (a look with relief).  Without a title bar (the rack) the frame is a line."
  (let* ((b (wm-border)) (th (wm-titleh)) (ty (- cy th)) (wx (- cx b)) (wy (- ty b))
         (ww (+ cw (* 2 b))) (wh (+ th ch (* 2 b))))
    (when deco (blit-fb deco cx ty fb))
    (funcall content-fn)
    (if (zerop th)
        (glass:fb-frame fb wx wy ww wh *wm-line* b)
        (let ((line (%px 1)) (outline (%px 2)))
          (glass:fb-frame fb wx wy ww wh *wm-paper* b)
          (glass:fb-frame fb wx wy ww wh *wm-line* (if (glass:relief-p) line outline))
          (when (glass:relief-p)
            (glass:fb-relief fb (+ wx line) (+ wy line) (- ww line line) (- wh line line) :l line)
            (when sunk (glass:fb-relief fb (- cx line) (- cy line) (+ cw line line) (+ ch line line) :down t :l line))
            (setf rule nil))
          ;; the rule under the title, and for the keyboard's window a heavy one and its fellow above
          (when rule
            (let ((n (if (eq rule :focus) outline line))) (glass:fb-rect fb cx (- cy n) cw n (if (eq rule :focus) *wm-ink* *wm-line*))))
          (when (eq rule :focus)
            (let ((in (if corners (+ (wm-corner-size) line) b)))
              (glass:fb-rect fb (+ wx in) (- ty line) (max 0 (- ww (* 2 in))) outline *wm-ink*)))
          (when corners (wm-corners fb wx wy ww wh))))))

;;; ---- menus -----------------------------------------------------------------------------------
;;; Press the bare workspace for the root menu; the title bar's button for the window's.  It follows the pointer, a
;;; ring round the item under it; RELEASING on an item runs it.  An item whose action is (:submenu ITEM...) opens a
;;; child menu to its right on hover.  The PUSHPIN beside a menu's title keeps the menu open, as a window (WM-PIN-MENU).

(defstruct wm-menu
  (x 0) (y 0) (hover -1) (title "Workspace") items fb (child nil)
  (scale 1)          ; the density the FB was drawn at, so the hit test divides by the same rows
  (last-mask 0)      ; the buttons as of the previous event, for edges
  ;; Has the click that OPENED this menu been let go?  Until then a release where it was pressed
  ;; is that click's tail and does nothing: the button sits above the Window Menu, so a click on
  ;; it releases outside (which would dismiss), and a menu clamped near the screen's edge puts an
  ;; item under the pointer (which would choose it).  A tap opens a menu and leaves it open,
  ;; which a touch screen needs; press-drag-release -- the release somewhere else -- still works.
  (armed nil)
  (origin nil)       ; (x . y) of the press that opened it
  (pin nil))         ; has it a pushpin?

(defun wm-submenu-p (action) (and (consp action) (eq (car action) :submenu)))
(defun wm-item-action (item) (cdr item))
(defun wm-item-label (item)
  "What the menu says for ITEM: an application's name and three dots, for the window it opens."
  (let ((a (wm-item-action item)))
    (if (and (consp a) (eq (car a) :app)) (concatenate 'string (car item) "...") (car item))))
(defun wm-menu-chain (root) (loop for m = root then (wm-menu-child m) while m collect m))

(defun wm-items-width (items)
  "How wide a menu of ITEMS must be."
  (let ((w (%px 84)))
    (dolist (it items w)
      (setf w (max w (+ (%px (if (wm-submenu-p (wm-item-action it)) 48 28))
                        (glass:text-width (wm-item-label it) :size (wm-size 12) :font (glass:default-font))))))))

(defun wm-menu-width (menu)
  (max (wm-items-width (wm-menu-items menu))
       (+ (%px (if (wm-menu-pin menu) 62 28)) (glass:text-width (wm-menu-title menu) :size (wm-size 12) :font (glass:default-font t)))))

(defun wm-draw-items (fb items hover y w &optional (x 0))
  "ITEMS on FB from Y down, in a menu W wide whose left edge is at X: a ring round number HOVER."
  (let* ((ih (menu-itemh)) (size (wm-size 12)) (font (glass:default-font)) (itemx (+ x (%px 14)))
         (dy (- (+ (%px 13) (floor (- ih (%px 18)) 2)) (glass:text-ascent font size))))
    (if (null items)
        (glass:fb-text fb itemx (+ y dy) "(nothing)" :size size :color *wm-dim* :font font)
        (loop for it in items for i from 0 for yy = (+ y (* i ih))
              do (when (eql i hover)
                   (if (glass:relief-p)
                       (glass:fb-capsule fb (+ x (%px 6)) yy (- w (%px 12)) ih :down t :l (%px 1))
                       (fb-capsule fb (+ x (%px 6)) yy (- w (%px 12)) ih :line (%px 1))))
                 (glass:fb-text fb itemx (+ yy dy) (wm-item-label it) :size size :color *wm-ink* :font font)
                 (when (wm-submenu-p (wm-item-action it))
                   (wm-submenu-arrow fb (+ x (- w (%px 21))) (+ yy (floor (- ih (logior 1 (%px 9))) 2)) *wm-ink*
                                     (if (and (eql i hover) (glass:relief-p)) (glass:look :well) *wm-paper*)))))))

(defun wm-menu-render (menu)
  "(Re)build MENU's framebuffer with the current ring."
  (let* ((n (max 1 (length (wm-menu-items menu))))
         (w (wm-menu-width menu)) (th (menu-titleh)) (size (wm-size 12)) (font (glass:default-font t))
         (h (+ th (* n (menu-itemh)) (%px +menu-foot-1x+)))
         (left (%px (if (wm-menu-pin menu) 42 10)))
         (fb (glass:make-framebuffer w h *wm-paper*)))
    (setf (wm-menu-scale menu) *wm-scale*)
    (glass:fb-frame fb 0 0 w h *wm-line* (%px (if (glass:relief-p) 1 2)))
    (when (glass:relief-p)
      (glass:fb-relief fb (%px 1) (%px 1) (- w (%px 2)) (- h (%px 2)) :l (%px 1))
      (glass:fb-groove fb (%px 8) (- th (%px 7)) (- w (%px 16)) (%px 1)))
    ;; the pushpin, lying beside its hole; and the title in the middle of what is left
    (when (wm-menu-pin menu) (glass:olgl fb (%px 11) (%px 9) 19 size *wm-ink*))
    (glass:fb-text fb (+ left (max 0 (floor (- w left (%px 10) (glass:text-width (wm-menu-title menu) :size size :font font)) 2)))
                   (- (%px 20) (glass:text-ascent font size)) (wm-menu-title menu) :size size :color *wm-ink* :font font)
    (wm-draw-items fb (wm-menu-items menu) (wm-menu-hover menu) th w)
    (setf (wm-menu-fb menu) fb)))

(defun wm-menu-index (menu x y)
  "For screen (X,Y): an item index, :PIN on the pushpin, :TITLE elsewhere over the menu, or :OUTSIDE -- measured at
   the density MENU was rendered at."
  (let* ((*wm-scale* (wm-menu-scale menu))
         (mx (wm-menu-x menu)) (my (wm-menu-y menu)) (fb (wm-menu-fb menu)))
    (if (and (<= mx x (+ mx (glass:fb-width fb) -1)) (<= my y (+ my (glass:fb-height fb) -1)))
        (let ((yl (- y my)))
          (if (< yl (menu-titleh))
              (if (and (wm-menu-pin menu) (<= (%px 6) (- x mx) (%px 40))) :pin :title)
              (let ((i (floor (- yl (menu-titleh)) (menu-itemh))))
                (if (< i (length (wm-menu-items menu))) i :title))))
        :outside)))

(defun wm-menu-box (menu)
  (list (wm-menu-x menu) (wm-menu-y menu)
        (glass:fb-width (wm-menu-fb menu)) (glass:fb-height (wm-menu-fb menu))))

(defun wm-place-menu (menu sw sh x y &optional (mask 0))
  "Render MENU and put it near (X,Y), kept inside a SW x SH screen.  MASK is the buttons as the
   menu opens: without it the first held motion looks like a fresh press (see backend/wm.lisp's
   %SEED-MENU-MASK)."
  (wm-menu-render menu)
  (setf (wm-menu-x menu) (max 0 (min x (- sw (glass:fb-width (wm-menu-fb menu)))))
        (wm-menu-y menu) (max 0 (min y (- sh (glass:fb-height (wm-menu-fb menu)))))
        (wm-menu-last-mask menu) mask
        (wm-menu-origin menu) (cons x y))
  menu)

;;; ---- shadows ---------------------------------------------------------------------------------
;;; In a look with relief a window, and a menu, darkens a strip of what it lies on, below it and to its right.  The
;;; strip is outside its box: what it is drawn on is repainted a little larger where a box comes or goes (CAST-BOX).

(defun shadow-size () "The shadow's (values RIGHT BELOW), or 0 and 0." (if (glass:relief-p) (values (%px 4) (%px 5)) (values 0 0)))

(defun cast-box (box)
  "BOX and the shadow of what fills it."
  (if (and box (glass:relief-p))
      (multiple-value-bind (r b) (shadow-size)
        (destructuring-bind (x y w h) box (list x y (+ w r) (+ h b))))
      box))

(defun wm-shadow (fb x y w h &optional (dark 56))
  "The shadow of a W x H box at (X,Y) on what FB shows, DARK of 256."
  (when (glass:relief-p)
    (multiple-value-bind (r b) (shadow-size)
      (glass:fb-tint fb (+ x w) (+ y b) r (- h b) glass:+black+ dark)
      (glass:fb-tint fb (+ x r) (+ y h) w b glass:+black+ dark))))
