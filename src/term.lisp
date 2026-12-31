;;;; term.lisp — a terminal emulator on glass: a real PTY + shell, an ANSI/VT
;;;; parser, and a character grid rendered with scribe into a glass framebuffer,
;;;; served over VNC.  No xterm, no X — glass owns the pixels, scribe the glyphs,
;;;; and a pseudo-terminal runs the shell.
;;;;
;;;; System :glass/term (depends on glass + glass/text + scribe).  The PTY / shell
;;;; and the winsize ioctl are the platform seam (sb-ext:run-program, one alien
;;;; ioctl); everything above — grid, parser, rendering, input — is portable CL.

(defpackage #:glass-term
  (:use #:cl)
  (:export #:run #:make-terminal #:terminal #:terminal-fb #:on-key #:on-mouse #:start-pump
           #:terminal-take-dirty #:kill-terminal #:resize-terminal #:resize-terminal-px
           ;; a terminal owned by one thread, polled rather than pumped (a window manager's app)
           #:terminal-poll #:terminal-exited #:terminal-write #:terminal-text #:render #:term-fonts
           #:terminal-cols #:terminal-rows #:terminal-cell-w #:terminal-cell-h
           #:terminal-app
           ;; tabbed terminal (multiple shells, a tab bar)
           #:make-tabbed-terminal #:tabterm-fb #:tabterm-on-key #:tabterm-on-mouse #:tabterm-new
           #:tabterm-take-dirty #:tabterm-kill))
(in-package #:glass-term)

;;; ---- palette (Tango 16-colour) ---------------------------------------------

(defparameter *palette*
  (let ((v (make-array 256)))
    (loop for i from 0 for rgb in       ; 0-15: the 16 ANSI colours (Tango)
          '((0 0 0) (204 0 0) (78 154 6) (196 160 0) (52 101 164) (117 80 123)
            (6 152 154) (211 215 207) (85 87 83) (239 41 41) (138 226 52) (252 233 79)
            (114 159 207) (173 127 168) (52 226 226) (238 238 236))
          do (setf (aref v i) (glass:rgb (first rgb) (second rgb) (third rgb))))
    (flet ((lvl (x) (if (zerop x) 0 (+ 55 (* x 40)))))         ; 16-231: 6x6x6 cube
      (loop for i from 16 below 232 for n = (- i 16) do
        (setf (aref v i) (glass:rgb (lvl (floor n 36)) (lvl (mod (floor n 6) 6)) (lvl (mod n 6))))))
    (loop for i from 232 below 256 for l = (+ 8 (* (- i 232) 10)) do   ; 232-255: greys
      (setf (aref v i) (glass:rgb l l l)))
    v))
(defun pal (i) (aref *palette* (logand i 255)))
(defun q6 (x) (cond ((< x 48) 0) ((< x 115) 1) ((< x 155) 2) ((< x 195) 3) ((< x 235) 4) (t 5)))
;;; ---- colour tokens ---------------------------------------------------------
;;; A "colour token" is what the SGR state carries: a palette INDEX (0-255) for
;;; ANSI/256 colours, or a truecolor RGB with bit 24 set as the tag.  Tokens are
;;; resolved to a real 24-bit RGB (0xRRGGBB) at write time (see put-char), so the
;;; cell grid stores full 16.7M-colour fg/bg — no more nearest-cube quantisation.
;;; What nobody chose is the desk's, dark or light: ink on a page.  A cell keeps THAT it is, not what colour
;;; that was -- a 25th bit, looked up by SHOWN when the cell is drawn -- so a change of look reaches old text.
(defconstant +def-fg+ 256)                              ; default fg: the desk's ink
(defconstant +def-bg+ 257)                              ; default bg: its page
(declaim (inline rgb-token resolve-fg resolve-bg shown))
(defun shown (c)
  "The RGB a cell's colour is drawn in."
  (cond ((not (logbitp 24 c)) c) ((logbitp 0 c) (glass:look :well)) (t (glass:look :ink))))
(defun rgb-token (rgb) (logior #x1000000 (logand rgb #xffffff)))   ; truecolor SGR -> token
(defun resolve-fg (token bold)
  "Token -> RGB.  Palette indices get bold-brightening (0-7 -> 8-15); RGB is verbatim."
  (cond ((logbitp 24 token) (logand token #xffffff))
        ((> token 255) (logior #x1000000 (logand token 1)))
        (t (pal (if (and bold (< token 8)) (+ token 8) token)))))
(defun resolve-bg (token)
  (resolve-fg token nil))

;;; ---- cell storage: two parallel specialised arrays -------------------------
;;; A cell is split across two arrays indexed alike (row-major x + y*cols):
;;;   chars  : (unsigned-byte 32)  char(21) | bold@21 | wide@22 | spacer@23
;;;   colors : (unsigned-byte 64)  fg(25)<<25 | bg(25)      (each a 24-bit 0xRRGGBB, or the desk's: SHOWN)
;;; Two typed arrays (~4+8 = 12 bytes/cell) buy true 24-bit fg AND bg per cell,
;;; which won't co-fit one 62-bit fixnum (21+25+25+flags = 74 bits).
(declaim (inline mkchar ch-code ch-bold-p ch-wide-p ch-spacer-p mkcolor color-fg color-bg))
(defun mkchar (ch bold &key wide spacer)
  (logior (logand ch #x1fffff) (ash (if bold 1 0) 21) (ash (if wide 1 0) 22) (ash (if spacer 1 0) 23)))
(defun ch-code (c) (logand c #x1fffff))
(defun ch-bold-p (c) (logbitp 21 c))
(defun ch-wide-p (c) (logbitp 22 c))            ; glyph spans this + the next cell
(defun ch-spacer-p (c) (logbitp 23 c))          ; right half of a wide char (draw nothing)
(defun mkcolor (fg bg) (logior (ash (logand fg #x1ffffff) 25) (logand bg #x1ffffff)))
(defun color-fg (c) (ldb (byte 25 25) c))
(defun color-bg (c) (ldb (byte 25 0) c))
(defparameter *blank-char* (mkchar (char-code #\Space) nil))
(defparameter *blank-color* (mkcolor (resolve-fg +def-fg+ nil) (resolve-bg +def-bg+)))

;;; ---- character width (wcwidth-lite: 0 combining, 2 CJK/emoji, else 1) -------

(defun zero-width-p (cp)
  (or (<= #x0300 cp #x036F) (<= #x1AB0 cp #x1AFF) (<= #x1DC0 cp #x1DFF)
      (<= #x20D0 cp #x20FF) (<= #xFE20 cp #xFE2F) (<= #x200B cp #x200F) (<= #xFE00 cp #xFE0F) (= cp #xFEFF)))
(defun emoji-wide-p (cp)
  "The older symbols Unicode has as emoji, and so as wide, without being asked (Emoji_Presentation below 1F000)."
  (and (<= #x231A cp #x2B55)
       (or (<= cp #x231B) (<= #x23E9 cp #x23EC) (= cp #x23F0) (= cp #x23F3) (<= #x25FD cp #x25FE) (<= #x2614 cp #x2615)
           (<= #x2648 cp #x2653) (= cp #x267F) (= cp #x2693) (= cp #x26A1) (<= #x26AA cp #x26AB) (<= #x26BD cp #x26BE)
           (<= #x26C4 cp #x26C5) (= cp #x26CE) (= cp #x26D4) (= cp #x26EA) (<= #x26F2 cp #x26F3) (= cp #x26F5) (= cp #x26FA)
           (= cp #x26FD) (= cp #x2705) (<= #x270A cp #x270B) (= cp #x2728) (= cp #x274C) (= cp #x274E) (<= #x2753 cp #x2755)
           (= cp #x2757) (<= #x2795 cp #x2797) (= cp #x27B0) (= cp #x27BF) (<= #x2B1B cp #x2B1C) (= cp #x2B50) (= cp #x2B55))))
(defun wide-p (cp)
  (or (<= #x1100 cp #x115F) (<= #x2E80 cp #x303E) (<= #x3041 cp #x33FF)
      (<= #x3400 cp #x4DBF) (<= #x4E00 cp #x9FFF) (<= #xA000 cp #xA4CF)
      (<= #xAC00 cp #xD7A3) (<= #xF900 cp #xFAFF) (<= #xFE30 cp #xFE4F)
      (<= #xFF00 cp #xFF60) (<= #xFFE0 cp #xFFE6)
      (<= #x1F300 cp #x1FAFF) (<= #x1F000 cp #x1F0FF) (<= #x20000 cp #x3FFFD) (emoji-wide-p cp)))
(defun char-width (cp)
  (cond ((< cp 32) 0) ((zero-width-p cp) 0) ((wide-p cp) 2) (t 1)))

;;; ---- terminal ---------------------------------------------------------------

(defparameter *scrollback-lines* 2000
  "Rows of scrollback a new terminal keeps.")

;; What a program sends is not to be trusted: a repeat count of a thousand million is ten characters.  So a
;; picture is at most *SIXEL-MOST* pixels each way, its text and the pictures kept have limits too, and what is
;; beyond them is passed over without work for each pixel of it.
(defparameter *sixel-most* 2048 "The most pixels of a sixel picture, across and down.")
(defparameter *sixel-most-text* 8000000 "The most characters of one.")
(defparameter *sixel-most-kept* 8000000 "The most pixels of the pictures a terminal keeps; the oldest go.")

(defstruct (terminal (:constructor %make-terminal))
  cols rows chars colors                ; grid: two parallel (u32 chars / u64 colors) arrays
  (cx 0) (cy 0)                         ; cursor
  (fg +def-fg+) (bg +def-bg+) (bold nil) (reverse nil)   ; current SGR
  (top 0) (bot 0)                       ; scroll region (inclusive rows)
  (saved-cx 0) (saved-cy 0)
  (pstate :ground) (params nil) (pcur nil) (ppriv nil)   ; ANSI parser state
  pty proc                              ; the shell
  fb font nerd-font emoji-font ppem cell-w cell-h ascent   ; rendering (mono primary + Nerd symbols + optional colour-emoji)
  (glyphs (make-hash-table))            ; char-code -> rendered glyph (:mono/:color ...)
  (ctrl nil)                            ; keyboard: control held?
  (u8-need 0) (u8-cp 0)                 ; UTF-8 decoder state (bytes remaining, accumulator)
  (title nil)                           ; what the program calls its window (OSC 0 and 2), or NIL
  (osc nil)                             ; OSC payload while collecting
  (dcs nil)                             ; DCS payload buffer (sixel), while collecting
  (graphics nil)                        ; placed sixel images: list of (px py . framebuffer)
  (cursor-vis t)                        ; DECTCEM (?25): draw the cursor block?
  (alt nil)                             ; saved main screen while on the alternate buffer
  (dec-saved nil)                       ; DECSC cursor+attrs save
  (mouse-mode nil) (mouse-sgr nil)      ; mouse tracking: nil/:normal/:button/:any, SGR (1006)?
  (mouse-buttons 0) (mouse-col 0) (mouse-row 0)   ; last mouse state (for diffing)
  (app-cursor nil)                      ; DECCKM (?1): arrows as ESC O x, as terminfo's smkx asks
  (autowrap t)                          ; DECAWM (?7): off, the last column is overwritten
  (g0-graphics nil)                     ; G0 is DEC special graphics (ESC ( 0): box drawing
  (last-char 32)                        ; the last graphic character, for REP (CSI b)
  (drawn-chars nil) (drawn-colors nil)  ; the grid as last drawn: RENDER redraws only what differs
  (drawn-cx -1) (drawn-cy -1) (drawn-vis nil)
  (gen 0) (drawn-gen -1)                ; FEED-CHAR counts in GEN; RENDER skips its scan if unchanged
  (alt-key nil)                         ; keyboard: Alt / Meta held (sends ESC first)?
  (exited nil)                          ; the pty reached EOF: the shell is gone
  ;; scrollback: rows that scrolled off the top of the main screen, as (CHARS . COLORS) of their
  ;; width then, in a ring of HIST-MAX; VIEW is how many rows back the window shows (0 = live)
  (hist nil) (hist-start 0) (hist-count 0) (hist-max *scrollback-lines*)
  (view 0)
  (shift-key nil)                       ; keyboard: Shift held (Shift+PgUp/PgDn scroll back)?
  (super-key nil)                       ; keyboard: Command, or the Windows key, held?
  (paste-marks nil)                     ; the program wants to know what is pasted (?2004)
  (sel nil) (sel-from nil) (sel-at 0)   ; what is selected: (FROM . TO), cells of the window counted from 0, TO not in
                                        ; it; the cell a drag began at; when the button went down
  (dirty t))                            ; fb changed since the compositor last consumed it?

(declaim (inline tidx tchar tcolor))
(defun tidx (tm x y) (+ (* y (terminal-cols tm)) x))
(defun tchar (tm x y) (aref (terminal-chars tm) (tidx tm x y)))
(defun (setf tchar) (v tm x y) (setf (aref (terminal-chars tm) (tidx tm x y)) v))
(defun tcolor (tm x y) (aref (terminal-colors tm) (tidx tm x y)))
(defun (setf tcolor) (v tm x y) (setf (aref (terminal-colors tm) (tidx tm x y)) v))
(defun copy-cell (tm dx dy sx sy)               ; copy one cell (both arrays)
  (setf (tchar tm dx dy) (tchar tm sx sy) (tcolor tm dx dy) (tcolor tm sx sy)))
(defun blank-color (tm)
  "What is erased has the background chosen last, as xterm's: programs colour the rest of a line so."
  (let ((bg (terminal-bg tm))) (if (eql bg +def-bg+) *blank-color* (mkcolor (resolve-fg +def-fg+ nil) (resolve-bg bg)))))
(defun blank-at (tm x y) (setf (tchar tm x y) *blank-char* (tcolor tm x y) (blank-color tm)))

(defun make-grid (cols rows)                    ; -> (values chars colors), blank
  (values (make-array (* cols rows) :element-type '(unsigned-byte 32) :initial-element *blank-char*)
          (make-array (* cols rows) :element-type '(unsigned-byte 64) :initial-element *blank-color*)))

;; bulk moves operate on BOTH arrays in lockstep (linear indices into the grid)
(defun grid-move (tm d1 e1 s2)
  (replace (terminal-chars tm) (terminal-chars tm) :start1 d1 :end1 e1 :start2 s2)
  (replace (terminal-colors tm) (terminal-colors tm) :start1 d1 :end1 e1 :start2 s2))
(defun grid-blank (tm start end)
  (fill (terminal-chars tm) *blank-char* :start start :end end)
  (fill (terminal-colors tm) (blank-color tm) :start start :end end))

;;; ---- ANSI / VT parser -------------------------------------------------------

(defun eff-colors (tm)
  "Current (fg . bg) as resolved 24-bit RGB, after reverse-video and bold-brighten."
  (let ((fg (resolve-fg (terminal-fg tm) (terminal-bold tm)))
        (bg (resolve-bg (terminal-bg tm))))
    (if (terminal-reverse tm) (cons bg fg) (cons fg bg))))

(defparameter *dec-graphics*
  ;; DEC special graphics for #x60..#x7E (ESC ( 0): what curses draws boxes with (acsc)
  #(#x25C6 #x2592 #x2409 #x240C #x240D #x240A #x00B0 #x00B1 #x2424 #x240B #x2518 #x2510
    #x250C #x2514 #x253C #x23BA #x23BB #x2500 #x23BC #x23BD #x251C #x2524 #x2534 #x252C
    #x2502 #x2264 #x2265 #x03C0 #x2260 #x00A3 #x00B7))

(defun as-emoji (tm)
  "U+FE0F: the symbol just put is meant as an emoji, which is wide."
  (let ((x (1- (terminal-cx tm))) (y (terminal-cy tm)))
    (when (and (>= x 0) (< (1+ x) (terminal-cols tm)))
      (let ((c (tchar tm x y)))
        (when (and (<= #x203C (ch-code c) #x3299) (not (ch-wide-p c)) (not (ch-spacer-p c)))
          (setf (tchar tm x y) (mkchar (ch-code c) (ch-bold-p c) :wide t)
                (tchar tm (1+ x) y) (mkchar 0 (ch-bold-p c) :spacer t)
                (tcolor tm (1+ x) y) (tcolor tm x y)
                (terminal-cx tm) (if (terminal-autowrap tm) (+ x 2) (min (+ x 2) (1- (terminal-cols tm))))))))))
(defun put-char (tm ch)
  (when (and (terminal-g0-graphics tm) (<= #x60 ch #x7E))
    (setf ch (aref *dec-graphics* (- ch #x60))))
  (setf (terminal-last-char tm) ch)
  (let ((w (char-width ch)))
    (when (= ch #xFE0F) (as-emoji tm))
    (when (zerop w) (return-from put-char))          ; combining/zero-width: v1 drops it
    (when (> (+ (terminal-cx tm) w) (terminal-cols tm))   ; wrap if it won't fit
      (if (terminal-autowrap tm)
          (progn (setf (terminal-cx tm) 0) (line-feed tm))
          (setf (terminal-cx tm) (max 0 (- (terminal-cols tm) w)))))   ; no wrap: overwrite the end
    (destructuring-bind (fg . bg) (eff-colors tm)
      (let ((col (mkcolor fg bg)) (cx (terminal-cx tm)) (cy (terminal-cy tm)))
        (setf (tchar tm cx cy) (mkchar ch (terminal-bold tm) :wide (= w 2))
              (tcolor tm cx cy) col)
        (when (= w 2)
          (setf (tchar tm (1+ cx) cy) (mkchar 0 (terminal-bold tm) :spacer t)
                (tcolor tm (1+ cx) cy) col))))
    (setf (terminal-cx tm) (if (terminal-autowrap tm)
                               (+ (terminal-cx tm) w)
                               (min (+ (terminal-cx tm) w) (1- (terminal-cols tm)))))))

(defun hist-push (tm y)
  "Save row Y of the grid as the newest scrollback row."
  (let* ((cols (terminal-cols tm)) (max (terminal-hist-max tm)) (a (* y cols)) (b (+ a cols)))
    (when (plusp max)
      (unless (terminal-hist tm) (setf (terminal-hist tm) (make-array max :initial-element nil)))
      (let ((row (cons (subseq (terminal-chars tm) a b) (subseq (terminal-colors tm) a b)))
            (h (terminal-hist tm)))
        (if (< (terminal-hist-count tm) max)
            (progn (setf (svref h (mod (+ (terminal-hist-start tm) (terminal-hist-count tm)) max)) row)
                   (incf (terminal-hist-count tm)))
            (progn (setf (svref h (terminal-hist-start tm)) row)
                   (setf (terminal-hist-start tm) (mod (1+ (terminal-hist-start tm)) max))))))))

(defun hist-row (tm k)
  "The scrollback row K back from the newest (1 = the row that scrolled off last), or NIL."
  (let ((n (terminal-hist-count tm)))
    (and (<= 1 k n)
         (svref (terminal-hist tm)
                (mod (+ (terminal-hist-start tm) (- n k)) (terminal-hist-max tm))))))

(defun scroll-up (tm)
  ;; the main screen's top row, scrolling off a region that starts at the top, is kept
  (when (and (zerop (terminal-top tm)) (null (terminal-alt tm)))
    (hist-push tm 0))
  (let ((cols (terminal-cols tm)))
    (loop for y from (terminal-top tm) below (terminal-bot tm) do
      (grid-move tm (* y cols) (* (1+ y) cols) (* (1+ y) cols)))
    (grid-blank tm (* (terminal-bot tm) cols) (* (1+ (terminal-bot tm)) cols)))
  ;; sixel images scroll with the text
  (dolist (g (terminal-graphics tm)) (decf (cadr g) (terminal-cell-h tm)))
  (setf (terminal-graphics tm)
        (remove-if (lambda (g) (< (+ (cadr g) (glass:fb-height (cddr g))) 0)) (terminal-graphics tm))))

(defun line-feed (tm)
  (if (>= (terminal-cy tm) (terminal-bot tm)) (scroll-up tm) (incf (terminal-cy tm))))

(defun clampc (tm) (setf (terminal-cx tm) (max 0 (min (1- (terminal-cols tm)) (terminal-cx tm)))
                         (terminal-cy tm) (max 0 (min (1- (terminal-rows tm)) (terminal-cy tm)))))

(defun forget-graphics (tm row)
  "The pictures that begin at ROW or below are erased."
  (when (terminal-graphics tm)
    (setf (terminal-graphics tm) (remove-if (lambda (g) (>= (cadr g) (* row (terminal-cell-h tm)))) (terminal-graphics tm))
          (terminal-drawn-chars tm) nil)))
(defun erase (tm from-x from-y to-x to-y)
  (loop for y from from-y to to-y do
    (loop for x from (if (= y from-y) from-x 0) to (if (= y to-y) to-x (1- (terminal-cols tm)))
          do (blank-at tm x y))))

(defun scroll-down (tm)
  "Scroll the region down one line (blank line inserted at the top)."
  (let ((cols (terminal-cols tm)))
    (loop for y from (terminal-bot tm) above (terminal-top tm) do
      (grid-move tm (* y cols) (* (1+ y) cols) (* (1- y) cols)))
    (grid-blank tm (* (terminal-top tm) cols) (* (1+ (terminal-top tm)) cols))))

(defun ins-lines (tm n)                 ; IL: insert N blank lines at the cursor row
  (let ((cols (terminal-cols tm)) (cy (terminal-cy tm)) (bot (terminal-bot tm)))
    (loop for y from bot downto (+ cy n) do
      (grid-move tm (* y cols) (* (1+ y) cols) (* (- y n) cols)))
    (loop for y from cy below (min (+ cy n) (1+ bot)) do
      (grid-blank tm (* y cols) (* (1+ y) cols)))))

(defun del-lines (tm n)                 ; DL: delete N lines at the cursor row
  (let ((cols (terminal-cols tm)) (cy (terminal-cy tm)) (bot (terminal-bot tm)))
    (loop for y from cy to (- bot n) do
      (grid-move tm (* y cols) (* (1+ y) cols) (* (+ y n) cols)))
    (loop for y from (max cy (1+ (- bot n))) to bot do
      (grid-blank tm (* y cols) (* (1+ y) cols)))))

(defun ins-chars (tm n)                 ; ICH: shift the line right by N at the cursor
  (let ((y (terminal-cy tm)) (cols (terminal-cols tm)) (cx (terminal-cx tm)))
    (loop for x from (1- cols) downto (+ cx n) do (copy-cell tm x y (- x n) y))
    (loop for x from cx below (min (+ cx n) cols) do (blank-at tm x y))))

(defun ech (tm n)                       ; ECH: erase N chars from the cursor (no shift)
  (let ((y (terminal-cy tm)) (cx (terminal-cx tm)) (cols (terminal-cols tm)))
    (loop for x from cx below (min (+ cx n) cols) do (blank-at tm x y))))

(defun set-alt (tm on)
  "Switch to / from the alternate screen buffer (?1049/?47/?1047)."
  (cond
    ((and on (not (terminal-alt tm)))
     (multiple-value-bind (gch gco) (make-grid (terminal-cols tm) (terminal-rows tm))
       (setf (terminal-alt tm) (list (terminal-chars tm) (terminal-colors tm) (terminal-cx tm) (terminal-cy tm)
                                     (terminal-fg tm) (terminal-bg tm) (terminal-bold tm))
             (terminal-chars tm) gch (terminal-colors tm) gco
             (terminal-cx tm) 0 (terminal-cy tm) 0)))
    ((and (not on) (terminal-alt tm))
     (destructuring-bind (chars colors cx cy fg bg bold) (terminal-alt tm)
       (setf (terminal-chars tm) chars (terminal-colors tm) colors (terminal-cx tm) cx (terminal-cy tm) cy
             (terminal-fg tm) fg (terminal-bg tm) bg (terminal-bold tm) bold
             (terminal-alt tm) nil)))))

(defun private-mode (tm set-p)
  "DEC private mode set/reset (CSI ? Pn h / l)."
  (dolist (n (or (terminal-params tm) '(0)))
    (case n
      (1 (setf (terminal-app-cursor tm) set-p))           ; DECCKM application cursor keys
      (7 (setf (terminal-autowrap tm) set-p))             ; DECAWM auto-wrap
      (25 (setf (terminal-cursor-vis tm) set-p))          ; DECTCEM cursor visibility
      ((47 1047 1049) (forget-graphics tm -1000) (set-alt tm set-p))                 ; alternate screen
      (1000 (setf (terminal-mouse-mode tm) (and set-p :normal)))  ; mouse: press/release
      (1002 (setf (terminal-mouse-mode tm) (and set-p :button)))  ; + motion while pressed
      (1003 (setf (terminal-mouse-mode tm) (and set-p :any)))     ; + all motion
      (1006 (setf (terminal-mouse-sgr tm) set-p))        ; SGR extended encoding
      (2004 (setf (terminal-paste-marks tm) set-p)))))    ; bracketed paste

(defun decsc (tm)
  (setf (terminal-dec-saved tm) (list (terminal-cx tm) (terminal-cy tm)
                                      (terminal-fg tm) (terminal-bg tm) (terminal-bold tm))))
(defun decrc (tm)
  (when (terminal-dec-saved tm)
    (destructuring-bind (cx cy fg bg bold) (terminal-dec-saved tm)
      (setf (terminal-cx tm) cx (terminal-cy tm) cy (terminal-fg tm) fg
            (terminal-bg tm) bg (terminal-bold tm) bold))))

(defun p (tm n default) (or (nth n (terminal-params tm)) default))

(defun sgr-ext (ps i)
  "Parse an extended colour after 38/48 at PS[I]: 5;n (256-index) or 2;r;g;b (true
   24-bit).  Returns (values colour-token params-consumed) — truecolour is kept
   verbatim as an RGB token, no nearest-cube quantisation."
  (let ((kind (nth i ps)))
    (cond ((eql kind 5) (values (or (nth (1+ i) ps) 0) 2))
          ((eql kind 2) (values (rgb-token (glass:rgb (or (nth (1+ i) ps) 0) (or (nth (+ i 2) ps) 0) (or (nth (+ i 3) ps) 0))) 4))
          (t (values +def-fg+ 1)))))

(defun sgr (tm)
  (let* ((ps (or (terminal-params tm) '(0))) (i 0) (len (length ps)))
    (loop while (< i len) do
      (let ((n (nth i ps)))
        (cond ((= n 0) (setf (terminal-fg tm) +def-fg+ (terminal-bg tm) +def-bg+
                             (terminal-bold tm) nil (terminal-reverse tm) nil))
              ((= n 1) (setf (terminal-bold tm) t))
              ((= n 7) (setf (terminal-reverse tm) t))
              ((or (= n 22) (= n 21)) (setf (terminal-bold tm) nil))
              ((= n 27) (setf (terminal-reverse tm) nil))
              ((<= 30 n 37) (setf (terminal-fg tm) (- n 30)))
              ((= n 38) (multiple-value-bind (col adv) (sgr-ext ps (1+ i)) (setf (terminal-fg tm) col) (incf i adv)))
              ((= n 39) (setf (terminal-fg tm) +def-fg+))
              ((<= 40 n 47) (setf (terminal-bg tm) (- n 40)))
              ((= n 48) (multiple-value-bind (col adv) (sgr-ext ps (1+ i)) (setf (terminal-bg tm) col) (incf i adv)))
              ((= n 49) (setf (terminal-bg tm) +def-bg+))
              ((<= 90 n 97) (setf (terminal-fg tm) (+ 8 (- n 90))))
              ((<= 100 n 107) (setf (terminal-bg tm) (+ 8 (- n 100)))))
        (incf i)))))

(defun csi-dispatch (tm final)
  (case final
    (#\m (sgr tm))
    ((#\H #\f) (setf (terminal-cy tm) (1- (p tm 0 1)) (terminal-cx tm) (1- (p tm 1 1))) (clampc tm))
    (#\A (decf (terminal-cy tm) (p tm 0 1)) (clampc tm))
    (#\B (incf (terminal-cy tm) (p tm 0 1)) (clampc tm))
    (#\C (incf (terminal-cx tm) (p tm 0 1)) (clampc tm))
    (#\D (decf (terminal-cx tm) (p tm 0 1)) (clampc tm))
    (#\G (setf (terminal-cx tm) (1- (p tm 0 1))) (clampc tm))
    (#\d (setf (terminal-cy tm) (1- (p tm 0 1))) (clampc tm))
    (#\J (unless (eql 1 (p tm 0 0)) (forget-graphics tm (if (and (zerop (p tm 0 0)) (plusp (terminal-cy tm))) (terminal-cy tm) -1000)))
         (case (p tm 0 0)
           (0 (erase tm (terminal-cx tm) (terminal-cy tm) (1- (terminal-cols tm)) (1- (terminal-rows tm))))
           (1 (erase tm 0 0 (terminal-cx tm) (terminal-cy tm)))
           (t (erase tm 0 0 (1- (terminal-cols tm)) (1- (terminal-rows tm))))))
    (#\K (case (p tm 0 0)
           (0 (erase tm (terminal-cx tm) (terminal-cy tm) (1- (terminal-cols tm)) (terminal-cy tm)))
           (1 (erase tm 0 (terminal-cy tm) (terminal-cx tm) (terminal-cy tm)))
           (t (erase tm 0 (terminal-cy tm) (1- (terminal-cols tm)) (terminal-cy tm)))))
    (#\r (setf (terminal-top tm) (1- (p tm 0 1)) (terminal-bot tm) (1- (p tm 1 (terminal-rows tm)))))
    (#\s (setf (terminal-saved-cx tm) (terminal-cx tm) (terminal-saved-cy tm) (terminal-cy tm)))
    (#\u (setf (terminal-cx tm) (terminal-saved-cx tm) (terminal-cy tm) (terminal-saved-cy tm)))
    (#\P (let ((n (p tm 0 1)) (y (terminal-cy tm)))   ; DCH delete chars: shift line left
           (loop for x from (terminal-cx tm) below (- (terminal-cols tm) n)
                 do (copy-cell tm x y (+ x n) y))
           (loop for x from (max 0 (- (terminal-cols tm) n)) below (terminal-cols tm)
                 do (blank-at tm x y))))
    (#\@ (ins-chars tm (p tm 0 1)))                    ; ICH
    (#\X (ech tm (p tm 0 1)))                          ; ECH
    (#\L (ins-lines tm (p tm 0 1)))                    ; IL
    (#\M (del-lines tm (p tm 0 1)))                    ; DL
    (#\S (dotimes (k (p tm 0 1)) (scroll-up tm)))      ; SU
    (#\T (dotimes (k (p tm 0 1)) (scroll-down tm)))    ; SD
    (#\E (setf (terminal-cx tm) 0) (incf (terminal-cy tm) (p tm 0 1)) (clampc tm))   ; CNL
    (#\F (setf (terminal-cx tm) 0) (decf (terminal-cy tm) (p tm 0 1)) (clampc tm))   ; CPL
    (#\b (dotimes (k (min (p tm 0 1) (* (terminal-cols tm) (terminal-rows tm))))   ; REP
           (put-char tm (terminal-last-char tm))))
    (#\c (when (and (null (terminal-ppriv tm)) (zerop (p tm 0 0)))   ; DA: a VT220 that draws sixels (4), in colour (22)
           (term-send tm (format nil "~c[?62;4;22c" (code-char 27)))))
    (#\n (case (p tm 0 0)                              ; DSR: status, and where the cursor is
           (5 (term-send tm (format nil "~c[0n" (code-char 27))))
           (6 (term-send tm (format nil "~c[~d;~dR" (code-char 27)
                                    (1+ (terminal-cy tm)) (1+ (terminal-cx tm)))))))
    (t nil)))                                          ; ignore the rest

(defun feed-char (tm c)
  ;; every change to the grid comes through here (or a resize, which redraws all): RENDER
  ;; compares cells only when this has moved
  (setf (terminal-gen tm) (logand (1+ (terminal-gen tm)) most-positive-fixnum)
        (terminal-view tm) 0)                       ; new output: back to the live screen
  (let ((code (char-code c)))
    (ecase (terminal-pstate tm)
      (:ground
       (cond
         ((= code 27) (setf (terminal-pstate tm) :esc))
         ((= code 13) (setf (terminal-cx tm) 0))
         ((= code 10) (line-feed tm))
         ((= code 8) (setf (terminal-cx tm) (max 0 (1- (terminal-cx tm)))))
         ((= code 9) (setf (terminal-cx tm) (min (1- (terminal-cols tm)) (* 8 (1+ (floor (terminal-cx tm) 8))))))
         ((= code 7))                                  ; bell
         ((>= code 32) (put-char tm code))))
      (:esc
       (case c
         (#\[ (setf (terminal-pstate tm) :csi (terminal-params tm) nil (terminal-pcur tm) nil (terminal-ppriv tm) nil))
         (#\] (setf (terminal-pstate tm) :osc (terminal-osc tm) nil))   ; OSC: the title is kept, the rest swallowed
         (#\P (setf (terminal-pstate tm) :dcs           ; DCS (sixel graphics): collect to ST
                    (terminal-dcs tm) (make-array 64 :element-type 'character :adjustable t :fill-pointer 0)))
         (#\( (setf (terminal-pstate tm) :charset0))      ; G0: 0 = DEC graphics, else ASCII
         (#\) (setf (terminal-pstate tm) :charset))       ; G1: not used by xterm's terminfo
         (#\7 (decsc tm) (setf (terminal-pstate tm) :ground))          ; DECSC save cursor
         (#\8 (decrc tm) (setf (terminal-pstate tm) :ground))          ; DECRC restore cursor
         (#\D (line-feed tm) (setf (terminal-pstate tm) :ground))      ; IND index
         (#\E (setf (terminal-cx tm) 0) (line-feed tm) (setf (terminal-pstate tm) :ground))  ; NEL
         (#\M (if (<= (terminal-cy tm) (terminal-top tm)) (scroll-down tm) (decf (terminal-cy tm)))  ; RI
              (setf (terminal-pstate tm) :ground))
         (t (setf (terminal-pstate tm) :ground))))
      (:charset (setf (terminal-pstate tm) :ground))
      (:charset0 (setf (terminal-g0-graphics tm) (char= c #\0) (terminal-pstate tm) :ground))
      (:osc (cond ((= code 7) (process-osc tm) (setf (terminal-pstate tm) :ground))
                  ((= code 27) (process-osc tm) (setf (terminal-pstate tm) :osc-esc))      ; ST is ESC \
                  ((< (length (terminal-osc tm)) 256) (push c (terminal-osc tm)))))
      (:osc-esc (setf (terminal-pstate tm) :ground)
                (unless (char= c #\\) (setf (terminal-pstate tm) :esc) (feed-char tm c)))
      (:dcs (if (= code 27) (setf (terminal-pstate tm) :dcs-esc)   ; maybe ST (ESC \)
                (when (< (length (terminal-dcs tm)) *sixel-most-text*) (vector-push-extend c (terminal-dcs tm)))))
      (:dcs-esc (cond ((char= c #\\) (process-dcs tm) (setf (terminal-pstate tm) :ground))
                      (t (vector-push-extend (code-char 27) (terminal-dcs tm))
                         (vector-push-extend c (terminal-dcs tm)) (setf (terminal-pstate tm) :dcs))))
      (:csi
       (cond
         ((char= c #\?) (setf (terminal-ppriv tm) t))
         ((char= c #\>) (setf (terminal-ppriv tm) :gt))
         ((digit-char-p c) (setf (terminal-pcur tm) (+ (* (or (terminal-pcur tm) 0) 10) (digit-char-p c))))
         ((char= c #\;) (setf (terminal-params tm) (append (terminal-params tm) (list (or (terminal-pcur tm) 0)))
                              (terminal-pcur tm) nil))
         ((<= 64 code 126)
          (when (terminal-pcur tm) (setf (terminal-params tm) (append (terminal-params tm) (list (terminal-pcur tm)))))
          (cond ((and (eq (terminal-ppriv tm) t) (member c '(#\h #\l))) (private-mode tm (char= c #\h)))
                ((and (eq (terminal-ppriv tm) :gt) (char= c #\c))          ; secondary DA
                 (term-send tm (format nil "~c[>0;10;1c" (code-char 27))))
                ((not (terminal-ppriv tm)) (csi-dispatch tm c)))
          (setf (terminal-pstate tm) :ground)))))))

;;; ---- sixel graphics (DCS <params> q <data> ST) -----------------------------

(defun sixel-hls (h l s)
  "Sixel's other way to name a colour: hue in degrees, blue at 0; lightness and saturation of 100."
  (let* ((h (mod (+ h 240) 360)) (l (/ (min l 100) 100.0)) (s (/ (min s 100) 100.0)) (c (* s (- 1 (abs (- (* 2 l) 1)))))
         (x (* c (- 1 (abs (- (mod (/ h 60.0) 2) 1))))) (m (- l (/ c 2))))
    (destructuring-bind (r g b) (case (floor h 60) (0 (list c x 0)) (1 (list x c 0)) (2 (list 0 c x)) (3 (list 0 x c)) (4 (list x 0 c)) (t (list c 0 x)))
      (glass:rgb (round (* 255 (+ r m))) (round (* 255 (+ g m))) (round (* 255 (+ b m)))))))

(defun sixel-walk (data start most colour run)
  "Go through sixel DATA from START.  COLOUR is called with each colour chosen, (number) or (number space a b c);
   RUN with (x width band bits), X + WIDTH no more than MOST.  A second walk makes the same calls."
  (let ((x 0) (band 0) (i start) (n (length data)))
    (labels ((num ()
               (let ((v 0) (any nil))
                 (loop for d = (and (< i n) (digit-char-p (char data i)))
                       while d do (setf v (min 1000000 (+ (* v 10) d)) any t) (incf i))
                 (and any v)))
             (nums ()
               (loop collect (or (num) 0) while (and (< i n) (char= (char data i) #\;)) do (incf i)))
             (run (c times)
               (when (and (<= #x3f c #x7e) (< x most) (< (* 6 band) most))
                 (let ((w (min times (- most x))))
                   (when (and (plusp w) (/= c #x3f)) (funcall run x w band (- c #x3f)))
                   (incf x w)))))
      (loop while (< i n)
            do (let ((c (char data i)))
                 (incf i)
                 (case c
                   (#\# (apply colour (nums)))
                   (#\! (let ((times (or (num) 1))) (when (< i n) (run (char-code (char data i)) times) (incf i))))
                   (#\$ (setf x 0))
                   (#\- (setf x 0) (incf band))
                   (#\" (nums))                         ; how large it says it will be; it is as large as it is
                   (t (run (char-code c) 1))))))))

(defun sixel-decode (data start &optional (background glass:+black+))
  "Decode sixel DATA from index START (just after the 'q') into a glass fb; what it leaves out is BACKGROUND."
  (let ((w 0) (h 0) (most *sixel-most*))
    (sixel-walk data start most (lambda (&rest colour) (declare (ignore colour)))
                (lambda (x n band bits) (setf w (max w (+ x n)) h (max h (+ (* 6 band) (integer-length bits))))))
    (setf h (min h most))
    (when (and (plusp w) (plusp h))
      (let ((fb (glass:make-framebuffer w h background)) (pal (make-array 256 :initial-element (glass:rgb 0 0 0))) (cur 0))
        (sixel-walk data start most
                    (lambda (k &optional (space nil) (a 0) (b 0) (c 0) &rest more)
                      (declare (ignore more))
                      (setf cur (logand k 255))
                      (when space
                        (setf (aref pal cur)
                              (if (= space 1) (sixel-hls a b c)
                                  (flet ((part (v) (round (* (min v 100) 255) 100))) (glass:rgb (part a) (part b) (part c)))))))
                    (lambda (x n band bits)
                      (dotimes (b 6)
                        (when (and (logbitp b bits) (< (+ (* 6 band) b) h))
                          (if (= n 1) (glass:fb-put fb x (+ (* 6 band) b) (aref pal cur)) (glass:fb-rect fb x (+ (* 6 band) b) n 1 (aref pal cur)))))))
        fb))))

;; OSC 0 and 2 name the window.  The name is the program's word, so a window that shows it says
;; whose window it is as well.
(defun process-osc (tm)
  (let* ((s (coerce (reverse (shiftf (terminal-osc tm) nil)) 'string)) (at (position #\; s)))
    (when (and at (member (subseq s 0 at) '("0" "2") :test #'string=))
      (setf (terminal-title tm)
            (let ((name (string-trim " " (remove-if (lambda (c) (or (< (char-code c) 32) (<= 127 (char-code c) 159))) (subseq s (1+ at))))))
              (and (plusp (length name)) name))))))

(defun process-dcs (tm)
  "The collected DCS: if it is a sixel (has a 'q'), decode it and place the image
   at the cursor, then move the cursor below it."
  (let* ((data (terminal-dcs tm)) (q (and data (position #\q data))))
    (setf (terminal-dcs tm) nil)
    (when q
      (let ((img (sixel-decode data (1+ q) (glass:look :well))))
        (when img
          (push (list* (* (terminal-cx tm) (terminal-cell-w tm))
                       (* (terminal-cy tm) (terminal-cell-h tm)) img)
                (terminal-graphics tm))
          (let ((kept 0))                          ; the newest first
            (setf (terminal-graphics tm)
                  (loop for g in (terminal-graphics tm)
                        do (incf kept (* (glass:fb-width (cddr g)) (glass:fb-height (cddr g))))
                        when (or (<= kept *sixel-most-kept*) (eq (cddr g) img)) collect g)))
          (setf (terminal-cx tm) 0)
          (dotimes (k (ceiling (glass:fb-height img) (terminal-cell-h tm)))
            (line-feed tm)))))))

(defun feed-cp (tm cp)
  (when (and (plusp cp) (<= cp #x10FFFF)) (feed-char tm (code-char cp))))

(defun feed-byte (tm b)
  "Decode a UTF-8 byte stream into codepoints, feeding each to the VT parser."
  (cond
    ((plusp (terminal-u8-need tm))
     (if (<= #x80 b #xBF)
         (progn (setf (terminal-u8-cp tm) (logior (ash (terminal-u8-cp tm) 6) (logand b #x3F)))
                (when (zerop (decf (terminal-u8-need tm))) (feed-cp tm (terminal-u8-cp tm))))
         (progn (setf (terminal-u8-need tm) 0) (feed-byte tm b))))   ; malformed: restart
    ((< b #x80) (feed-cp tm b))
    ((<= #xC0 b #xDF) (setf (terminal-u8-cp tm) (logand b #x1F) (terminal-u8-need tm) 1))
    ((<= #xE0 b #xEF) (setf (terminal-u8-cp tm) (logand b #x0F) (terminal-u8-need tm) 2))
    ((<= #xF0 b #xF7) (setf (terminal-u8-cp tm) (logand b #x07) (terminal-u8-need tm) 3))))

;;; ---- rendering (glyph-cached scribe) ---------------------------------------

(declaim (inline over))
(defun over (dst8 fg8 a ia)
  (scribe:linear->srgb (+ (* ia (scribe:srgb->linear dst8)) (* a (scribe:srgb->linear fg8)))))

(defun %cov12 (cov)
  "Coverage (doubles, 0..1) as fixnum 4096ths: what BLIT-MONO blends with."
  (and cov (map 'vector (lambda (c) (min 4096 (max 0 (round (* c 4096))))) cov)))

(defun blit-mono (fb cov gw gh ox oy fg)
  "Blend coverage COV (gw x gh, in 4096ths: %COV12) in colour FG at (OX,OY), gamma-correct in
   integers, as glass's FB-TEXT does: in double floats every intermediate is a heap object on
   modus, and a cell cost milliseconds on a Pi Zero.  An :I420 FB blends through GLASS:FB-BLEND."
  (when (eq (glass:fb-format fb) :i420)
    (let ((fw (glass:fb-width fb)) (fh (glass:fb-height fb)))
      (dotimes (yy gh)
        (let ((yv (+ oy yy)))
          (when (< -1 yv fh)
            (dotimes (xx gw)
              (let ((a (aref cov (+ (* yy gw) xx))) (xv (+ ox xx)))
                (when (and (> a 0) (< -1 xv fw))
                  (glass:fb-blend fb xv yv fg a))))))))
    (return-from blit-mono fb))
  (let ((dpx (glass:fb-pixels fb)) (fw (glass:fb-width fb)) (fh (glass:fb-height fb))
        (lr (aref glass::*srgb->lin12* (ldb (byte 8 16) fg)))
        (lg (aref glass::*srgb->lin12* (ldb (byte 8 8) fg)))
        (lb (aref glass::*srgb->lin12* (ldb (byte 8 0) fg)))
        (solid (logand fg #xffffff)))
    (declare (type (simple-array (unsigned-byte 32) (*)) dpx))   ; a window's pixels: see FB-TEXT
    (dotimes (yy gh)
      (let ((yv (+ oy yy)))
        (when (< -1 yv fh)
          (let ((row (* yv fw)))
            (dotimes (xx gw)
              (let ((a (aref cov (+ (* yy gw) xx))) (xv (+ ox xx)))
                (when (and (> a 0) (< -1 xv fw))
                  (let ((i (+ row xv)))
                    (if (>= a 4096)
                        (setf (aref dpx i) solid)
                        (let ((d (aref dpx i)) (ia (- 4096 a)))
                          (setf (aref dpx i)
                                (logior (ash (glass::%over12 (ldb (byte 8 16) d) lr a ia) 16)
                                        (ash (glass::%over12 (ldb (byte 8 8) d) lg a ia) 8)
                                        (glass::%over12 (ldb (byte 8 0) d) lb a ia)))))))))))))))

(defun blit-color (fb rgb alpha gw gh ox oy)
  "Composite a premultiplied-RGB + ALPHA colour glyph (gw x gh) at (OX,OY): the
   straight-over of premultiplied colour on the existing pixel.  In :I420 the same composite is
   worked out from the pixel FB-GET reads and put with FB-BLEND at full coverage."
  (when (eq (glass:fb-format fb) :i420)
    (dotimes (yy gh)
      (dotimes (xx gw)
        (let* ((i (+ (* yy gw) xx)) (a (aref alpha i)) (xv (+ ox xx)) (yv (+ oy yy)))
          (when (plusp a)
            (let* ((d (glass:fb-get fb xv yv)) (ia (- 255 a)))
              (flet ((ch (pm dc) (min 255 (+ pm (floor (* dc ia) 255)))))
                (glass:fb-blend fb xv yv
                                (logior (ash (ch (aref rgb (* 3 i))       (ldb (byte 8 16) d)) 16)
                                        (ash (ch (aref rgb (+ (* 3 i) 1)) (ldb (byte 8 8) d)) 8)
                                        (ch (aref rgb (+ (* 3 i) 2))      (ldb (byte 8 0) d)))
                                4096)))))))   ; already the composite: its luma, a quarter of its chroma
    (return-from blit-color fb))
  (let ((dpx (glass:fb-pixels fb)) (fw (glass:fb-width fb)) (fh (glass:fb-height fb)))
    (declare (type (simple-array (unsigned-byte 32) (*)) dpx))
    (dotimes (yy gh)
      (let ((yv (+ oy yy)))
        (when (< -1 yv fh)
          (let ((row (* yv fw)))
            (dotimes (xx gw)
              (let* ((i (+ (* yy gw) xx)) (a (aref alpha i)) (xv (+ ox xx)))
                (when (and (plusp a) (< -1 xv fw))
                  (let* ((di (+ row xv)) (d (aref dpx di)) (ia (- 255 a)))
                    (flet ((ch (pm dc) (min 255 (+ pm (floor (* dc ia) 255)))))
                      (setf (aref dpx di)
                            (logior (ash (ch (aref rgb (* 3 i))       (ldb (byte 8 16) d)) 16)
                                    (ash (ch (aref rgb (+ (* 3 i) 1)) (ldb (byte 8 8) d)) 8)
                                    (ch (aref rgb (+ (* 3 i) 2))      (ldb (byte 8 0) d)))))))))))))))

(defparameter *hinting* t
  "Grid-fit terminal glyphs via scribe's TrueType hinting (crisp stems + baseline
   at small ppem — terminals are exactly its sweet spot).  NIL = geometric outlines
   with analytic AA (softer).")

(defvar *spare-font* nil
  "A monospace face as wide as the terminal's, asked for a character that one has none of before scribe's fallback
   faces are: for an image without those.")

(defun %font-covers-p (font code)
  "FONT has a real glyph for CODE.  scribe's FONT-COVERS-P says the same but lives beside its
   fallback-font matching, which an image without the bundled fallback faces need not carry."
  (and font (let ((g (ignore-errors (scribe:font-glyph-index font code)))) (and g (plusp g)))))

;;; LINES AND BLOCKS ARE DRAWN, not taken from a font: a cell's worth exactly, so that they meet.  A
;;; font's are of its own line height, and in a cell of another they leave gaps or run over.
(defparameter *box-arms*
  '((#x2500 1 1 0 0) (#x2501 2 2 0 0) (#x2502 0 0 1 1) (#x2503 0 0 2 2) (#x250c 0 1 0 1) (#x250f 0 2 0 2)
    (#x2510 1 0 0 1) (#x2513 2 0 0 2) (#x2514 0 1 1 0) (#x2517 0 2 2 0) (#x2518 1 0 1 0) (#x251b 2 0 2 0)
    (#x251c 0 1 1 1) (#x2523 0 2 2 2) (#x2524 1 0 1 1) (#x252b 2 0 2 2) (#x252c 1 1 0 1) (#x2533 2 2 0 2)
    (#x2534 1 1 1 0) (#x253b 2 2 2 0) (#x253c 1 1 1 1) (#x254b 2 2 2 2) (#x256d 0 1 0 1) (#x256e 1 0 0 1)
    (#x256f 1 0 1 0) (#x2570 0 1 1 0) (#x2574 1 0 0 0) (#x2575 0 0 1 0) (#x2576 0 1 0 0) (#x2577 0 0 0 1)
    (#x23bf 0 1 1 0))                                  ; and the corner Claude Code hangs a tool's answer on
  "The arms of a line character, left right up down: 0 none, 1 light, 2 heavy.")
(defparameter *box-dashes*
  '((#x254c :h 2 1) (#x254d :h 2 2) (#x2504 :h 3 1) (#x2505 :h 3 2) (#x2508 :h 4 1) (#x2509 :h 4 2)
    (#x254e :v 2 1) (#x254f :v 2 2) (#x2506 :v 3 1) (#x2507 :v 3 2) (#x250a :v 4 1) (#x250b :v 4 2))
  "Which way, into how many pieces, how heavy.")
(defparameter *quadrants* #(4 8 1 13 9 7 11 2 6 14) "U+2596 on: 1 the upper left, 2 the upper right, 4 and 8 below them.")

(defun cell-glyph (code cw ch)
  "The :SYM glyph of a line, block or braille character, CW x CH, or NIL for any other."
  (let ((cov nil) (line (max 1 (round ch 16))))
    (labels ((fill-in (x0 y0 x1 y1 &optional (v 4096))
               (unless cov (setf cov (make-array (* cw ch) :initial-element 0)))
               (loop for y from (max 0 y0) below (min ch y1)
                     do (loop for x from (max 0 x0) below (min cw x1) do (setf (aref cov (+ x (* y cw))) v))))
             (part (n of size) (round (* n size) of)))
      (cond
        ((<= #x2800 code #x28ff)                           ; braille: two columns of four dots, which programs draw graphs with
         (let ((d (max 1 (min (floor cw 4) (floor ch 8)))))
           (unless cov (setf cov (make-array (* cw ch) :initial-element 0)))
           (loop for (bit col row) in '((1 0 0) (2 0 1) (4 0 2) (8 1 0) (16 1 1) (32 1 2) (64 0 3) (128 1 3))
                 when (logtest bit code)
                   do (let ((x (floor (- (* (+ 1 (* 2 col)) cw) (* 2 d)) 4)) (y (floor (- (* (+ 1 (* 2 row)) ch) (* 4 d)) 8))) (fill-in x y (+ x d) (+ y d))))))
        ((<= #x2581 code #x2588) (fill-in 0 (- ch (part (- code #x2580) 8 ch)) cw ch))
        ((<= #x2589 code #x258f) (fill-in 0 0 (max 1 (part (- #x2590 code) 8 cw)) ch))
        ((<= #x2591 code #x2593) (fill-in 0 0 cw ch (* 1024 (- code #x2590))))
        ((<= #x2596 code #x259f)
         (let ((q (aref *quadrants* (- code #x2596))) (mx (part 1 2 cw)) (my (part 1 2 ch)))
           (when (logtest q 1) (fill-in 0 0 mx my)) (when (logtest q 2) (fill-in mx 0 cw my))
           (when (logtest q 4) (fill-in 0 my mx ch)) (when (logtest q 8) (fill-in mx my cw ch))))
        (t (case code
             (#x2580 (fill-in 0 0 cw (part 1 2 ch)))
             (#x2590 (fill-in (part 1 2 cw) 0 cw ch))
             (#x2594 (fill-in 0 0 cw (max 1 (part 1 8 ch))))
             (#x2595 (fill-in (- cw (max 1 (part 1 8 cw))) 0 cw ch))
             (t (let ((arms (cdr (assoc code *box-arms*))) (dash (cdr (assoc code *box-dashes*))))
                  (flet ((from (size w) (floor (- size (* w line)) 2)))
                    (when arms
                      (destructuring-bind (left right up down) arms
                        (let* ((wh (max left right)) (wv (max up down)) (x (from cw (max 1 wv))) (y (from ch (max 1 wh)))
                               (x1 (+ x (* line (max 1 wv)))) (y1 (+ y (* line (max 1 wh)))))
                          (when (plusp left) (fill-in 0 y x1 y1)) (when (plusp right) (fill-in x y cw y1))
                          (when (plusp up) (fill-in x 0 x1 y1)) (when (plusp down) (fill-in x y x1 ch))
                          ;; a round corner: the pixels where the two arms meet are left out
                          (when (<= #x256d code #x2570) (fill-in x y x1 y1 1400)))))
                    (when dash
                      (destructuring-bind (way n w) dash
                        (dotimes (i n)
                          (flet ((a (size) (part i n size)) (b (size) (max (+ 1 (part i n size)) (- (part (+ i 1) n size) (max 1 (floor size (* 3 n)))))))
                            (if (eq way :h)
                                (fill-in (a cw) (from ch w) (b cw) (+ (from ch w) (* w line)))
                                (fill-in (from cw w) (a ch) (+ (from cw w) (* w line)) (b ch))))))))))))))
    (and cov (list :sym cov cw ch 0 0))))

(defparameter *stand-ins*
  '((#x276f . #x203a) (#x276e . #x2039) (#x2714 . #x221a) (#x2713 . #x221a) (#x2717 . #xd7) (#x2718 . #xd7) (#x2715 . #xd7) (#x2716 . #xd7)
    (#x23fa . #x25cf) (#x2b24 . #x25cf) (#x2722 . 42) (#x2733 . 42) (#x2736 . 42) (#x273b . 42) (#x273d . 42) (#x2731 . 42)
    (#x25b6 . #x25ba) (#x23f5 . #x25ba) (#x25c0 . #x25c4) (#x23f4 . #x25c4) (#x23f8 . #x2551) (#x25b3 . #x25b2) (#x25b4 . #x25b2) (#x25b5 . #x25b2) (#x25bd . #x25bc) (#x25be . #x25bc) (#x25bf . #x25bc)
    (#x25b7 . #x25ba) (#x25b8 . #x25ba) (#x25b9 . #x25ba) (#x25c1 . #x25c4) (#x25c2 . #x25c4) (#x25c3 . #x25c4) (#x21b5 . #x2190) (#x23ce . #x2190)
    (#x2610 . #x25a1) (#x25fb . #x25a1) (#x2611 . #x25a0) (#x2612 . #x25a0) (#x25fc . #x25a0) (#x2298 . #xf8) (#x26a0 . 33) (#x2139 . 105))
  "What a character no font at hand has is drawn as: a mark that means the same.")

(defun render-glyph (tm code)
  "Render CODE: colour (COLR emoji) -> (:color rgb alpha w h left top adv), else
   monochrome coverage -> (:mono cov w h left top adv), picking the primary mono
   font, a colour-emoji font, or a scribe script fallback as appropriate."
  (let ((scribe::*hinting* *hinting*)                ; grid-fit outline (mono) glyphs
        (primary (terminal-font tm)) (ppem (terminal-ppem tm))
        (ef (terminal-emoji-font tm)) (nerd (terminal-nerd-font tm)))
    (cond
      ((and (or (<= #x2500 code #x259f) (<= #x2800 code #x28ff) (= code #x23bf)) (cell-glyph code (terminal-cell-w tm) (terminal-cell-h tm))))
      ((%font-covers-p primary code)
       (%mono-entry (multiple-value-list
                     (scribe:rasterize-glyph primary (scribe:font-glyph-index primary code) ppem))))
      ((%font-covers-p *spare-font* code)
       (%mono-entry (multiple-value-list
                     (scribe:rasterize-glyph *spare-font* (scribe:font-glyph-index *spare-font* code) ppem))))
      ((and nerd (%font-covers-p nerd code))     ; Nerd Font symbols: powerline, dev icons, etc.
       (nerd-glyph nerd code ppem (terminal-cell-w tm) (terminal-cell-h tm)))
      ((and ef (let ((g (scribe:font-glyph-index ef code))) (and g (plusp g) (scribe:color-glyph-p ef g))))
       (list* :color (multiple-value-list
                      (scribe:rasterize-color-glyph ef (scribe:font-glyph-index ef code) ppem))))
      (t (let* ((f (or (ignore-errors (scribe:fallback-font-for-codepoint code)) primary))
                (g (scribe:font-glyph-index f code)))
           (when (and (or (null g) (zerop g)) (assoc code *stand-ins*))
             (return-from render-glyph (render-glyph tm (cdr (assoc code *stand-ins*)))))
           (if (and g (plusp g) (scribe:color-glyph-p f g))   ; scribe's emoji fallback is now COLR
               (list* :color (multiple-value-list (scribe:rasterize-color-glyph f g ppem)))
               (%mono-entry (multiple-value-list (scribe:rasterize-glyph f g ppem)))))))))

(defun %mono-entry (raster)
  "(:MONO cov w h left top adv ...) from RASTERIZE-GLYPH's values, coverage in 4096ths."
  (list* :mono (%cov12 (first raster)) (rest raster)))

(defun nerd-glyph (nerd code ppem cw ch)
  "Rasterise a Nerd symbol scaled to FIT the cell and return a :SYM glyph whose
   offsets CENTRE it — Nerd symbols are icons (powerline, dev/UI glyphs), not
   baseline text, and their font is sized to a full-em cell that's wider than a
   narrow mono cell, so drawn at the text ppem they'd overflow and get clipped."
  (let ((g (scribe:font-glyph-index nerd code)))
    (multiple-value-bind (cov gw gh) (scribe:rasterize-glyph nerd g (max 6 (min ppem cw)))
      (when (or (> gw cw) (> gh ch))                    ; ink overhangs the cell -> shrink to fit
        (let ((np2 (max 4 (floor (* (min ppem cw) (min (/ cw (max 1 gw)) (/ ch (max 1 gh))))))))
          (multiple-value-setq (cov gw gh) (scribe:rasterize-glyph nerd g np2))))
      (list :sym (%cov12 cov) gw gh (floor (- cw gw) 2) (floor (- ch gh) 2)))))

(defun glyph (tm code)
  (or (gethash code (terminal-glyphs tm))
      (setf (gethash code (terminal-glyphs tm)) (render-glyph tm code))))

(defun draw-cell (tm x y &optional chars colors)
  "Draw cell X,Y from CHARS / COLORS (the grid, or RENDER's view of the scrollback)."
  (let* ((i (tidx tm x y))
         (c (if chars (aref chars i) (tchar tm x y))) (col (if colors (aref colors i) (tcolor tm x y))))
    (when (ch-spacer-p c) (return-from draw-cell))   ; right half of a wide char
  (let* ((fb (terminal-fb tm))
         (cw (terminal-cell-w tm)) (ch (terminal-cell-h tm))
         (span (if (ch-wide-p c) 2 1))
         (px0 (* x cw)) (py0 (* y ch))
         (cursor (and (terminal-cursor-vis tm) (zerop (terminal-view tm))
                      (= x (terminal-cx tm)) (= y (terminal-cy tm))))
         (fg (shown (if cursor (color-bg col) (color-fg col))))
         (bg (shown (if cursor (color-fg col) (color-bg col)))))   ; cursor = inverse block
    (glass:fb-rect fb px0 py0 (* cw span) ch bg)
    (let ((code (ch-code c)))
      (when (> code 32)
        (let ((g (glyph tm code)) (asc (terminal-ascent tm)))
          (ecase (car g)
            (:mono (destructuring-bind (cov gw gh left top &rest ign) (cdr g)
                     (declare (ignore ign))
                     (when cov (blit-mono fb cov gw gh (+ px0 left) (+ py0 asc top) fg))))
            (:sym (destructuring-bind (cov gw gh ox oy) (cdr g)   ; Nerd symbol, centred in the cell
                    (when cov (blit-mono fb cov gw gh (+ px0 ox) (+ py0 oy) fg))))
            (:color (destructuring-bind (rgb alpha gw gh left top &rest ign) (cdr g)
                      (declare (ignore ign))
                      (when rgb (blit-color fb rgb alpha gw gh (+ px0 left) (+ py0 asc top))))))))))))

(defun blit-image (src ox oy dst)
  "Composite glass fb SRC into DST at (OX,OY)."
  (unless (and (eq (glass:fb-format src) :xrgb) (eq (glass:fb-format dst) :xrgb))
    (return-from blit-image (glass:fb-blit-clipped dst src ox oy)))
  (let* ((sw (glass:fb-width src)) (sh (glass:fb-height src)) (sp (glass:fb-pixels src))
         (dp (glass:fb-pixels dst)) (dw (glass:fb-width dst)) (dh (glass:fb-height dst)))
    (declare (type (simple-array (unsigned-byte 32) (*)) sp dp))
    (dotimes (yy sh)
      (let ((dy (+ oy yy)))
        (when (< -1 dy dh)
          (let ((drow (* dy dw)) (srow (* yy sw)))
            (dotimes (xx sw)
              (let ((dx (+ ox xx)))
                (when (< -1 dx dw) (setf (aref dp (+ drow dx)) (aref sp (+ srow xx))))))))))))

(defun view-grid (tm)
  "(values CHARS COLORS) as the window shows them VIEW rows back: the newest VIEW scrollback rows
   above the grid's first ROWS - VIEW.  A row saved at another width is cut or blank-padded."
  (let* ((cols (terminal-cols tm)) (rows (terminal-rows tm)) (v (terminal-view tm)))
    (multiple-value-bind (ch co) (make-grid cols rows)
      (dotimes (y rows)
        (if (< y v)
            (let ((row (hist-row tm (- v y))))
              (when row
                (let ((n (min cols (length (car row)))))
                  (replace ch (car row) :start1 (* y cols) :end2 n)
                  (replace co (cdr row) :start1 (* y cols) :end2 n))))
            (let ((src (* (- y v) cols)))
              (replace ch (terminal-chars tm) :start1 (* y cols) :start2 src :end2 (+ src cols))
              (replace co (terminal-colors tm) :start1 (* y cols) :start2 src :end2 (+ src cols)))))
      (values ch co))))

(defun scroll-view (tm delta)
  "Move the window DELTA rows further back (negative: forward), within the scrollback."
  (let ((v (max 0 (min (terminal-hist-count tm) (+ (terminal-view tm) delta)))))
    (unless (= v (terminal-view tm))
      (setf (terminal-view tm) v (terminal-sel tm) nil
            (terminal-gen tm) (logand (1+ (terminal-gen tm)) most-positive-fixnum)))))

(defun render (tm)
  "Draw what changed since the last RENDER: cells whose character or colours differ from the
   copy kept of what was drawn, and the cells the cursor left and entered.  When anything did,
   everything if there are sixel images (they lie over cells) or nothing has been drawn yet."
  (glass:with-fb-locked ((terminal-fb tm))
    (let* ((cols (terminal-cols tm)) (rows (terminal-rows tm)) (n (* cols rows))
           (viewing (plusp (terminal-view tm)))
           (chars (terminal-chars tm)) (colors (terminal-colors tm))
           (dc (terminal-drawn-chars tm)) (dco (terminal-drawn-colors tm))
           (full (or (null dc) (/= (length dc) n) (terminal-graphics tm)))
           (vis (terminal-cursor-vis tm)) (cx (terminal-cx tm)) (cy (terminal-cy tm))
           (ocx (terminal-drawn-cx tm)) (ocy (terminal-drawn-cy tm)) (ovis (terminal-drawn-vis tm))
           ;; the cursor's cells are redrawn when the cursor MOVED or changed visibility, not on
           ;; every call: that made an idle terminal dirty every frame, and its compositor copy
           ;; the whole window again
           (moved (or (/= cx ocx) (/= cy ocy) (not (eq vis ovis))))
           (any nil))
      ;; nothing fed and the cursor still: nothing can differ, so do not compare every cell
      (when (and dc (= (length dc) n) (not moved) (= (terminal-gen tm) (terminal-drawn-gen tm)))   ; pictures or not
        (return-from render nil))
      (when viewing
        (multiple-value-setq (chars colors) (view-grid tm)))
      (when (terminal-sel tm)                            ; what is selected, the other way round
        (setf colors (copy-seq colors))
        (loop for i from (max 0 (car (terminal-sel tm))) below (min n (cdr (terminal-sel tm)))
              do (setf (aref colors i) (mkcolor (color-bg (aref colors i)) (color-fg (aref colors i))))))
      (when (or (null dc) (/= (length dc) n))
        (setf dc (make-array n :element-type '(unsigned-byte 32))
              dco (make-array n :element-type '(unsigned-byte 64))
              (terminal-drawn-chars tm) dc (terminal-drawn-colors tm) dco))
      (dotimes (y rows)
        (dotimes (x cols)
          (let ((i (+ (* y cols) x)))
            (when (or full
                      (/= (aref chars i) (aref dc i)) (/= (aref colors i) (aref dco i))
                      (and moved (= x cx) (= y cy) (or vis ovis))
                      (and moved (= x ocx) (= y ocy) ovis))
              (draw-cell tm x y chars colors)
              (setf (aref dc i) (aref chars i) (aref dco i) (aref colors i) any t)))))
      (setf (terminal-drawn-cx tm) cx (terminal-drawn-cy tm) cy (terminal-drawn-vis tm) vis
            (terminal-drawn-gen tm) (terminal-gen tm))
      (unless viewing                                    ; sixel images on top, oldest first
        (dolist (g (reverse (terminal-graphics tm)))     ; (screen-placed: not in the scrollback)
          (blit-image (cddr g) (car g) (cadr g) (terminal-fb tm))))
      (when any (setf (terminal-dirty tm) t)))))

(defun terminal-take-dirty (tm)
  "T if the terminal's fb changed since the last call (and clear the flag) — lets
   a compositor skip re-drawing an idle terminal."
  (prog1 (terminal-dirty tm) (setf (terminal-dirty tm) nil)))

;;; ---- keyboard -> PTY --------------------------------------------------------

(defparameter *keymap*
  `((#xff0d . ,(string (code-char 13))) (#xff08 . ,(string (code-char 127)))
    (#xff09 . ,(string (code-char 9)))  (#xff1b . ,(string (code-char 27)))
    (#xffff . ,(format nil "~c[3~~" (code-char 27)))
    (#xff52 . ,(format nil "~c[A" (code-char 27))) (#xff54 . ,(format nil "~c[B" (code-char 27)))
    (#xff53 . ,(format nil "~c[C" (code-char 27))) (#xff51 . ,(format nil "~c[D" (code-char 27)))
    (#xff50 . ,(format nil "~c[H" (code-char 27))) (#xff57 . ,(format nil "~c[F" (code-char 27)))
    (#xff55 . ,(format nil "~c[5~~" (code-char 27))) (#xff56 . ,(format nil "~c[6~~" (code-char 27)))))

(defparameter *function-keys*
  ;; F1..F12 (keysyms #xffbe..#xffc9), as xterm sends them
  (let ((e (string (code-char 27))))
    (vector (concatenate 'string e "OP") (concatenate 'string e "OQ") (concatenate 'string e "OR")
            (concatenate 'string e "OS") (concatenate 'string e "[15~") (concatenate 'string e "[17~")
            (concatenate 'string e "[18~") (concatenate 'string e "[19~") (concatenate 'string e "[20~")
            (concatenate 'string e "[21~") (concatenate 'string e "[23~") (concatenate 'string e "[24~"))))

(defun %app-key (tm keysym)
  "In application cursor mode (DECCKM) the arrows, Home and End are ESC O x."
  (and (terminal-app-cursor tm)
       (let ((final (case keysym (#xff52 #\A) (#xff54 #\B) (#xff53 #\C) (#xff51 #\D)
                                 (#xff50 #\H) (#xff57 #\F))))
         (and final (format nil "~cO~c" (code-char 27) final)))))

(defun on-key (tm down keysym)
  "An RFB key event: DOWN, the X11 KEYSYM.  Control and Alt/Meta are tracked from their own
   events (RFB sends modifiers as keys); Control makes @, A-Z, [, \\, ], ^, _ and Space their C0
   codes, Alt sends ESC before the key (what xterm's metaSendsEscape does, and what bash and
   Emacs read as Meta)."
  (cond
    ((member keysym '(#xffe3 #xffe4)) (setf (terminal-ctrl tm) down))   ; Control L/R
    ((member keysym '(#xffe9 #xffea #xffe7 #xffe8)) (setf (terminal-alt-key tm) down))  ; Alt, Meta
    ((member keysym '(#xffe1 #xffe2)) (setf (terminal-shift-key tm) down))           ; Shift L/R
    ((member keysym '(#xffeb #xffec)) (setf (terminal-super-key tm) down))           ; Command, or the Windows key
    ((not down) nil)
    ;; Shift+PgUp / PgDn page the scrollback (the main screen only); the keys go no further
    ((and (terminal-shift-key tm) (member keysym '(#xff55 #xff56)) (null (terminal-alt tm)))
     (scroll-view tm (* (if (= keysym #xff55) 1 -1) (max 1 (1- (terminal-rows tm))))))
    ;; Command-C and -V, or Control-Shift-C and -V: the session's clipboard.  With Command held no key is the program's
    ((and (or (terminal-super-key tm) (and (terminal-ctrl tm) (terminal-shift-key tm))) (member keysym '(#x43 #x63 3)))
     (copy-selection tm))
    ((and (or (terminal-super-key tm) (and (terminal-ctrl tm) (terminal-shift-key tm))) (member keysym '(#x56 #x76 22)))
     (paste-clipboard tm))
    ((terminal-super-key tm) nil)
    (t (select-cells tm nil)
       (scroll-view tm (- (terminal-view tm)))          ; typing: back to the live screen
       (let ((bytes (cond
                      ((%app-key tm keysym))
                      ((<= #xffbe keysym #xffc9) (aref *function-keys* (- keysym #xffbe)))
                      ((= keysym #xff63) (format nil "~c[2~~" (code-char 27)))      ; Insert
                      ((= keysym #xff8d) (string (code-char 13)))                  ; KP_Enter
                      ((cdr (assoc keysym *keymap*)))
                      ((and (terminal-ctrl tm) (= keysym #x20)) (string (code-char 0)))   ; C-Space
                      ((or (<= #x20 keysym #x7e) (<= #xa0 keysym #xff))
                       (if (and (terminal-ctrl tm) (<= #x40 (logand keysym #xdf) #x5f))
                           (string (code-char (logand keysym #x1f)))     ; Ctrl-A..Z
                           (string (code-char keysym))))
                      ((<= #x1000100 keysym #x110ffff)                   ; a Unicode keysym
                       (string (code-char (- keysym #x1000000))))
                      (t nil))))
         (when bytes
           (term-send tm (if (terminal-alt-key tm)
                             (concatenate 'string (string (code-char 27)) bytes)
                             bytes)))))))

(defun %utf8-octet-string (string)
  "STRING with every character past ASCII replaced by its UTF-8 bytes, each as a Latin-1
   character: what a pty stream opened :LATIN-1 (raw bytes, decoded by FEED-BYTE) must be
   written, so a shell reading UTF-8 sees an e-acute as two bytes and not as one invalid one."
  (if (every (lambda (c) (< (char-code c) #x80)) string)
      string
      (with-output-to-string (o)
        (loop for c across string
              for code = (char-code c)
              do (flet ((b (x) (write-char (code-char x) o)))
                   (cond ((< code #x80) (b code))
                         ((< code #x800) (b (logior #xC0 (ash code -6))) (b (logior #x80 (logand code #x3F))))
                         ((< code #x10000) (b (logior #xE0 (ash code -12)))
                          (b (logior #x80 (logand (ash code -6) #x3F))) (b (logior #x80 (logand code #x3F))))
                         (t (b (logior #xF0 (ash code -18))) (b (logior #x80 (logand (ash code -12) #x3F)))
                            (b (logior #x80 (logand (ash code -6) #x3F))) (b (logior #x80 (logand code #x3F))))))))))

(defun term-send (tm string)
  "STRING to whatever is on the other end: TERMINAL-PTY is a character stream (written as UTF-8
   bytes: a pty is opened :LATIN-1, raw), or a function of one string (a terminal with no stream
   under it -- an SSH channel, a Lisp listener -- which gets the characters as they are)."
  (let ((p (terminal-pty tm)))
    (cond ((functionp p) (funcall p string))
          ((terminal-exited tm) nil)
          (t (handler-case (progn (write-string (%utf8-octet-string string) p) (force-output p))
               (stream-error () (setf (terminal-exited tm) t)))))))

;;; ---- selecting, copying, pasting ---------------------------------------------
;;;
;;; A drag selects, a double click a word, and the selection stays until the next press, key or
;;; scroll.  When the program itself takes the mouse, Shift or Command held makes it the
;;; terminal's.  Copying is asked for, not done by selecting: there is one clipboard, and what is
;;; on it was put there on purpose.  The clipboard is glass/clipboard's, where that is loaded.

(defun %clipboard (name &rest args)
  "The function NAME of glass/clipboard, of the session's clipboard and ARGS; NIL without it."
  (let ((f (find-symbol name :glass)) (session (find-symbol "SESSION-CLIPBOARD" :glass)))
    (and f session (fboundp f) (fboundp session) (apply f (funcall session) args))))

(defun select-cells (tm from &optional (to from))
  "The cells from FROM up to TO are selected; none if FROM is NIL."
  (let ((new (and from (< from to) (cons from to))))
    (unless (equal new (terminal-sel tm))
      (setf (terminal-sel tm) new
            (terminal-gen tm) (logand (1+ (terminal-gen tm)) most-positive-fixnum)))))

(defun %shown-chars (tm)
  (if (plusp (terminal-view tm)) (values (view-grid tm)) (terminal-chars tm)))

(defun selected-text (tm)
  "What is selected, or NIL.  A row whose last cell is written goes on in the next one, as a long
   address does; others end where their text does."
  (let ((sel (terminal-sel tm)))
    (when sel
      (let* ((cols (terminal-cols tm)) (chars (%shown-chars tm)) (end (min (cdr sel) (length chars))))
        (with-output-to-string (o)
          (loop for y from (floor (car sel) cols) to (floor (max 0 (1- end)) cols)
                do (let* ((a (max (car sel) (* y cols))) (b (min end (* (1+ y) cols)))
                          (text (with-output-to-string (r)
                                  (loop for i from a below b
                                        do (let ((c (aref chars i)))
                                             (unless (ch-spacer-p c)
                                               (write-char (if (< 31 (ch-code c) #x110000) (code-char (ch-code c)) #\Space) r))))))
                          (cut (string-right-trim " " text)))
                     (write-string (if (< b end) cut text) o)
                     (when (and (< b end) (< (length cut) (length text))) (terpri o)))))))))

(defun copy-selection (tm)
  "What is selected goes on the session's clipboard: T if there was something."
  (let ((text (selected-text tm)))
    (when (and text (string/= text "")) (%clipboard "CLIPBOARD-SET" text) t)))

(defun paste-text (tm text)
  "TEXT as if it were typed, but told apart from typing for a program that asked for that; and no
   character that would command the terminal or end the marks."
  (let* ((e (code-char 27))
         (clean (with-output-to-string (o)
                  (loop for (c next) on (coerce text 'list)
                        do (cond ((char= c #\Return) (unless (eql next #\Newline) (write-char #\Return o)))
                                 ((char= c #\Newline) (write-char #\Return o))
                                 ((or (char= c #\Tab) (not (or (< (char-code c) 32) (<= 127 (char-code c) 159)))) (write-char c o)))))))
    (scroll-view tm (- (terminal-view tm)))
    (term-send tm (if (terminal-paste-marks tm) (format nil "~c[200~~~a~c[201~~" e clean e) clean))))

(defun paste-clipboard (tm)
  (let ((text (%clipboard "CLIPBOARD-TEXT"))) (when (and text (string/= text "")) (paste-text tm text))))

(defun %word-at (tm i)
  "The first cell of the word that has the cell I, and the one after it."
  (let* ((chars (%shown-chars tm)) (n (length chars)))
    (flet ((in (k) (and (< -1 k n) (let ((c (aref chars k))) (or (ch-spacer-p c) (< 32 (ch-code c)))))))
      (if (in i)
          (values (loop for k downfrom i while (in (1- k)) finally (return k))
                  (loop for k from i while (in k) finally (return k)))
          (values i i)))))

(defun select-by-mouse (tm mask lx ly)
  "A pointer event that is the terminal's own."
  (let* ((cols (terminal-cols tm)) (cw (terminal-cell-w tm))
         (x (max 0 (min cols (floor lx cw)))) (y (max 0 (min (1- (terminal-rows tm)) (floor ly (terminal-cell-h tm)))))
         (at (+ (* y cols) (min x (1- cols)))) (now (get-internal-real-time)))
    (cond ((not (logtest mask 1)) (when (terminal-sel-from tm) (setf (terminal-sel-from tm) nil (terminal-sel-at tm) (cons at now))))
          ((terminal-sel-from tm)
           (let ((from (terminal-sel-from tm)))
             (cond ((eq from :word))
                   ((>= at from) (select-cells tm from (if (= at from) at (1+ at))))
                   (t (select-cells tm at (1+ from))))))
          ((and (consp (terminal-sel-at tm)) (= at (car (terminal-sel-at tm)))
                (< (- now (cdr (terminal-sel-at tm))) (floor internal-time-units-per-second 2)))
           (multiple-value-bind (a b) (%word-at tm at) (select-cells tm a b))
           (setf (terminal-sel-from tm) :word))
          (t (select-cells tm nil) (setf (terminal-sel-from tm) at)))))

(defun mouse-send (tm cb col row press-p)
  (term-send tm
             (if (terminal-mouse-sgr tm)
                 (format nil "~c[<~d;~d;~d~a" (code-char 27) cb col row (if press-p "M" "m"))
                 (let ((b (if press-p cb 3)))                 ; legacy X10: release is button 3
                   (coerce (list (code-char 27) #\[ #\M (code-char (min 255 (+ b 32)))
                                 (code-char (min 255 (+ col 32))) (code-char (min 255 (+ row 32))))
                           'string)))))

(defun on-mouse (tm mask lx ly)
  "Feed a pointer event (RFB button MASK; content-pixel LX,LY).  If the app has
   enabled mouse tracking, encode it (SGR or legacy) and write it to the shell."
  ;; the wheel scrolls the scrollback when the application is not tracking the mouse
  (when (and (null (terminal-mouse-mode tm)) (null (terminal-alt tm)))
    (when (logtest mask 8) (scroll-view tm 3))
    (when (logtest mask 16) (scroll-view tm -3)))
  (when (or (terminal-sel-from tm) (null (terminal-mouse-mode tm)) (terminal-shift-key tm) (terminal-super-key tm))
    (return-from on-mouse (select-by-mouse tm mask lx ly)))
  (when (terminal-mouse-mode tm)
    (let* ((col (max 1 (1+ (floor lx (terminal-cell-w tm)))))
           (row (max 1 (1+ (floor ly (terminal-cell-h tm)))))
           (real (logand mask 7)) (changed (logxor real (terminal-mouse-buttons tm))))
      (when (logtest mask 8)  (mouse-send tm 64 col row t))    ; wheel up
      (when (logtest mask 16) (mouse-send tm 65 col row t))    ; wheel down
      (cond
        ((plusp changed)                                       ; a button pressed / released
         (loop for (bit . code) in '((1 . 0) (2 . 1) (4 . 2))
               when (logtest changed bit)
               do (mouse-send tm code col row (logtest real bit))))
        ((and (or (eq (terminal-mouse-mode tm) :any)
                  (and (eq (terminal-mouse-mode tm) :button) (plusp real)))
              (or (/= col (terminal-mouse-col tm)) (/= row (terminal-mouse-row tm))))
         (mouse-send tm (+ 32 (cond ((logtest real 1) 0) ((logtest real 2) 1) ((logtest real 4) 2) (t 3)))
                     col row t)))                              ; motion (drag / any)
      (setf (terminal-mouse-buttons tm) real
            (terminal-mouse-col tm) col (terminal-mouse-row tm) row))))

;;; ---- PTY + run --------------------------------------------------------------

;; The pty's two ioctls (window size, echo) are term-pty.lisp's: they need SB-POSIX's termios
;; and SB-ALIEN, which a Lisp without a pty need not have.  It sets these; NIL does nothing.
(defvar *pty-set-winsize* nil "(FUNCTION STREAM ROWS COLS): tell the pty its size, or NIL.")
(defvar *pty-enable-echo* nil "(FUNCTION STREAM): turn the pty's echo on, or NIL.")

;; Colour emoji come from scribe's bundled COLR fallback (Twemoji) by default;
;; :emoji-font is an optional override (a path to another COLR font).
(defun load-emoji-font (&optional path)
  (and path (ignore-errors (glass:load-font path))))

(defun %term-font (name)
  "Load a bundled terminal font from glass's fonts/ (Iosevka Term Regular + Symbols Nerd
   Font; colour emoji comes from scribe's Twemoji fallback)."
  (glass:load-font (asdf:system-relative-pathname :glass/term (format nil "fonts/~a" name))))

(defvar *term-fonts* nil "(REGULAR . NERD): the bundled faces, once loaded on a thread that may cache.")

(defun term-fonts ()
  "The bundled faces as (REGULAR . NERD-OR-NIL), loaded once and cached -- as GLASS:DEFAULT-FONT
   does, except on a modus thread other than main, whose font could not be stored in the shared
   cache: it gets faces of its own, uncached.  A host whose terminals open on another thread
   calls this on main first (SERVE-WM does), so they share one copy."
  (or *term-fonts*
      (let ((f (cons (%term-font "IosevkaTerm-Regular.ttf")
                     (ignore-errors (%term-font "SymbolsNerdFontMono-Regular.ttf")))))
        (if #+modus (sb-thread:main-thread-p) #-modus t
            (setf *term-fonts* f)
            f))))

(defun %cell-metrics (font ppem)
  "(values cell-w cell-h ascent) of FONT at PPEM."
  (let* ((upem (scribe:font-units-per-em font))
         ;; ROUND the advance (not CEILING) — ceiling adds up to ~1px of slack per
         ;; cell, which read as "a little wide"; round tracks the design advance.
         (cell-w (max 1 (round (nth-value 5 (scribe:rasterize-glyph font (scribe:font-glyph-index font (char-code #\M)) ppem)))))
         (asc (round (* (scribe:font-ascent font) ppem) upem))
         (desc (round (* (- (scribe:font-descent font)) ppem) upem)))
    (values cell-w (+ asc desc 1) asc)))

(defun %shell-argv (shell)
  "(values PROGRAM ARGS) that run SHELL interactively as the session leader of its pty.

   setsid -c makes the pty the controlling terminal: real job control, no `cannot set process
   group' warning.  It is util-linux, so it is absent on macOS and the BSDs; there the shell is
   run directly and loses only the job-control niceties.  (A missing setsid used to be a hard
   error, which took the whole desktop down with it.)

   `stty echo' FIRST, in the child, before the shell starts.  SBCL's :PTY comes up -echo, and
   turning echo on from here (ENABLE-ECHO) races the shell: readline decides at start-up whether
   it echoes, from the termios it finds, and a shell that looked first never echoed a key --
   reproducibly whenever the first key was typed before bash was ready."
  (let ((setsid (find-if #'probe-file '("/usr/bin/setsid" "/bin/setsid")))
        (sh (list "/bin/sh" "-c" "stty echo 2>/dev/null; exec \"$0\" --norc -i" shell)))
    (if setsid
        (values setsid (list* "-c" sh))
        (values (first sh) (rest sh)))))

(defun make-terminal (&key (cols 80) (rows 24) (ppem 16) (shell "/bin/bash") emoji-font
                           pty font (nerd-font nil nerd-given) fb)
  "A terminal.  With PTY, talk to THAT bidirectional character stream instead of
   spawning SHELL on a pseudo-terminal.

   The stream is the whole seam: ON-KEY writes to it and TERMINAL-POLL reads from it, so
   anything that can be read and written a character at a time can sit on the
   other end.  PTY may also be a function of one string (see TERM-SEND): then nothing is
   read, and the far end puts its output on the screen with TERMINAL-WRITE -- glass/repl's
   listener does.

   FONT (a scribe font) replaces the bundled Iosevka Term, and NERD-FONT the symbol font
   (NIL for none): for an image with no glass/fonts/ directory beside it.  FB, if given, is the
   framebuffer to draw into (resized to the grid) instead of a new one: a window's own."
  (let* ((bundled (and (null font) (term-fonts)))
         (nerd (if nerd-given nerd-font (cdr bundled)))
         (font (or font (car bundled))))
    (multiple-value-bind (cell-w cell-h asc) (%cell-metrics font ppem)
      (let* ((proc (unless pty
                     (multiple-value-bind (program args) (%shell-argv shell)
                       (sb-ext:run-program program args
                                           :pty t :wait nil
                                           :external-format :latin-1   ; raw bytes; FEED-BYTE decodes
                                           :environment (list "TERM=xterm-256color" "PS1=\\w $ "
                                                              "PATH=/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
                                                              (format nil "COLUMNS=~d" cols) (format nil "LINES=~d" rows)
                                                              (format nil "HOME=~a" (or (sb-ext:posix-getenv "HOME") "/root")))))))
             (pty (or pty (sb-ext:process-pty proc)))
             (fb (if fb
                     (progn (glass:fb-resize fb (* cols cell-w) (* rows cell-h) (glass:look :well)) fb)
                     (glass:make-framebuffer (* cols cell-w) (* rows cell-h) (glass:look :well)))))
        (multiple-value-bind (gch gco) (make-grid cols rows)
          (let ((tm (%make-terminal :cols cols :rows rows :chars gch :colors gco
                                    :bot (1- rows) :pty pty :proc proc :font font :nerd-font nerd :ppem ppem
                                    :emoji-font (load-emoji-font emoji-font)
                                    :cell-w cell-w :cell-h cell-h :ascent asc :fb fb)))
            ;; Both of these are ioctls on a file descriptor, so they apply to a real
            ;; pty and to nothing else.  A stream-backed terminal has no fd, no winsize
            ;; and no termios -- and needs none: its other end is in this image.
            (when proc
              (when *pty-set-winsize* (funcall *pty-set-winsize* pty rows cols))
              (when *pty-enable-echo* (funcall *pty-enable-echo* pty)))   ; SBCL's pty comes up -echo
            tm))))))

(defun kill-terminal (tm)
  "Close the terminal: SIGHUP the shell's whole process group (so children die
   too) and close the pty; a pump then sees EOF and stops.  Then collect the
   shell's exit -- waiting a moment for it, and SIGKILLing the group if it
   ignored the hangup -- so a Lisp with no SIGCHLD handler (modus) keeps no
   zombie per closed window."
  (let ((proc (terminal-proc tm)))
    (setf (terminal-exited tm) t)
    (when proc
      (ignore-errors (sb-ext:process-kill proc 1 :process-group)))  ; SIGHUP the group
    (ignore-errors (close (terminal-pty tm)))
    (when proc
      (ignore-errors
       (unless (loop repeat 50 do (if (sb-ext:process-alive-p proc) (sleep 1/100) (return t)))
         (sb-ext:process-kill proc 9 :process-group))
       (sb-ext:process-wait proc)))))

(defun resize-terminal (tm cols rows)
  "Resize the terminal to COLS x ROWS cells, PRESERVING the visible content
   (top-left aligned, clipped to the smaller size); resize the fb and TIOCSWINSZ
   (which SIGWINCHes the shell so it re-queries the size and redraws its line)."
  (setf cols (max 1 cols) rows (max 1 rows))
  (glass:with-fb-locked ((terminal-fb tm))
    (let ((old-ch (terminal-chars tm)) (old-co (terminal-colors tm))
          (ocols (terminal-cols tm)) (orows (terminal-rows tm)))
     (multiple-value-bind (new-ch new-co) (make-grid cols rows)
      (dotimes (y (min rows orows))                          ; carry over existing cells
        (dotimes (x (min cols ocols))
          (let ((ni (+ (* y cols) x)) (oi (+ (* y ocols) x)))
            (setf (aref new-ch ni) (aref old-ch oi) (aref new-co ni) (aref old-co oi)))))
      (setf (terminal-chars tm) new-ch (terminal-colors tm) new-co
            (terminal-cols tm) cols (terminal-rows tm) rows
            (terminal-cx tm) (min (terminal-cx tm) (1- cols))
            (terminal-cy tm) (min (terminal-cy tm) (1- rows))
            (terminal-top tm) 0 (terminal-bot tm) (1- rows))))
    (glass:fb-resize (terminal-fb tm) (* cols (terminal-cell-w tm)) (* rows (terminal-cell-h tm))))
  (setf (terminal-drawn-chars tm) nil)                      ; everything moved: draw it all
  (render tm)                                                ; show the preserved content now
  (when (and *pty-set-winsize* (streamp (terminal-pty tm)))
    (funcall *pty-set-winsize* (terminal-pty tm) rows cols))
  (setf (terminal-dirty tm) t))

(defun resize-terminal-px (tm px-w px-h)
  "Resize to fit PX-W x PX-H pixels (snapped to the cell grid) — the entry a WM
   uses when the user drags a resize corner."
  (resize-terminal tm (max 1 (floor px-w (terminal-cell-w tm)))
                      (max 1 (floor px-h (terminal-cell-h tm)))))

(defun terminal-poll (tm &optional (budget 65536))
  "Read what the shell has written, without waiting: at most BUDGET bytes, fed to the parser,
   then RENDER.  T if anything arrived.  At end of file (the shell exited) the terminal says so
   on its last line and TERMINAL-EXITED becomes true; it is not read again.  This is the whole
   of the pty's input path: a window manager calls it from its app's DIRTY-P, on the thread
   that owns the terminal, so nothing else ever touches the grid."
  (let ((p (terminal-pty tm)) (got nil))
    (unless (or (terminal-exited tm) (not (streamp p)))
      (handler-case
          (loop repeat budget for c = (read-char-no-hang p nil :eof)
                do (cond ((null c) (return))
                         ((eq c :eof) (%note-exit tm) (setf got t) (return))
                         (t (feed-byte tm (char-code c)) (setf got t))))
        (stream-error () (%note-exit tm) (setf got t)))
      (when got (render tm)))
    got))

(defun %note-exit (tm)
  (unless (terminal-exited tm)
    (setf (terminal-exited tm) t)
    (when (terminal-proc tm) (ignore-errors (sb-ext:process-wait (terminal-proc tm))))
    (terminal-write tm (format nil "~&~%[process exited]"))))

(defun terminal-write (tm string)
  "Put STRING on the screen as if the far end had written it: control sequences are obeyed, and
   a bare newline also returns the carriage (there is no tty discipline here to do it).  Then
   RENDER."
  (loop for c across string
        do (when (char= c #\Newline) (feed-char tm #\Return))
           (feed-cp tm (char-code c)))
  (render tm))

(defun terminal-text (tm)
  "The screen as text: one string per row, trailing blanks trimmed."
  (loop for y below (terminal-rows tm)
        collect (string-right-trim
                 " " (coerce (loop for x below (terminal-cols tm)
                                   for c = (ch-code (tchar tm x y))
                                   collect (if (< 31 c #x110000) (code-char c) #\Space))
                             'string))))

(defun terminal-scrollback (tm &optional (most 400))
  "The last MOST rows as text, those scrolled off and then the screen's, as TERMINAL-TEXT has them."
  (let* ((screen (terminal-text tm))
         (n (min (terminal-hist-count tm) (max 0 (- most (length screen))))))
    (append (loop for k from n downto 1
                  collect (string-right-trim " " (map 'string (lambda (c) (let ((c (ch-code c))) (if (< 31 c #x110000) (code-char c) #\Space)))
                                                      (car (hist-row tm k)))))
            screen)))

(defun pump (tm)
  "Poll the shell's output until it exits: TERMINAL-POLL on a thread of its own."
  (loop until (terminal-exited tm)
        do (terminal-poll tm)
           (sleep 1/60)))

(defun start-pump (tm)
  "Spawn the shell-output pump thread; it renders into (terminal-fb TM).  Use
   when embedding a terminal (e.g. as a WM window) rather than the standalone RUN.
   (A host with one thread per app -- modus, where threads share nothing -- calls
   TERMINAL-POLL itself instead; see TERMINAL-APP.)"
  (sb-thread:make-thread (lambda () (ignore-errors (pump tm))) :name "glass-term-pump"))

;;; ---- a terminal as a window manager application ---------------------------

(defparameter *app-ppem* 14 "TERMINAL-APP's text size.")

(defun terminal-app (fb)
  "Terminal: bash on a pseudo-terminal, as a glass application (the contract glass.wm and
   glass.desk call: the window's content FB in, (values ON-KEY ON-POINTER DIRTY-P COPY-P CLOSE-FN
   RESIZE-FN TEXT-P) out).  The grid is drawn into FB itself, snapped to whole cells; the shell's
   output is read in DIRTY-P, on the caller's thread, so the terminal has no thread of its own --
   which is what lets it run where threads share nothing (modus).  Resizing re-cells the grid and
   tells the shell (TIOCSWINSZ, so it gets SIGWINCH); closing hangs the shell up."
  (multiple-value-bind (cw ch) (%cell-metrics (car (term-fonts)) *app-ppem*)
    (let ((tm (make-terminal :cols (max 2 (floor (glass:fb-width fb) cw))
                             :rows (max 1 (floor (glass:fb-height fb) ch))
                             :ppem *app-ppem* :fb fb)))
      (render tm)
      (values (lambda (down keysym) (on-key tm down keysym))
              (lambda (mask x y) (on-mouse tm mask x y))
              (lambda () (terminal-poll tm) (terminal-take-dirty tm))
              nil
              (lambda () (kill-terminal tm))
              (lambda (w h) (resize-terminal-px tm w h))
              t))))

;;; ---- tabbed terminal --------------------------------------------------------
;;; One window, several shells: a tab bar across the top, the active shell below.
;;; It is just a glass framebuffer + input handlers — the WM adds it as a surface
;;; window like any other.  A render thread composites the tab bar and the active
;;; terminal's framebuffer; clicking a tab switches, clicking "+" opens a new one.

(defstruct tabterm terminals (active 0) cols rows ppem cell-w cell-h (tab-h 22) fb (last-mask 0)
  (alive t) (dirty t) (forced t))       ; render-thread alive?  fb changed for the WM?  force a redraw?

(defun tabterm-active-term (tt) (nth (tabterm-active tt) (tabterm-terminals tt)))
(defun tabterm-tabw (tt)
  (min 130 (floor (glass:fb-width (tabterm-fb tt)) (1+ (length (tabterm-terminals tt))))))

(defun tabterm-new (tt)
  "Open a new shell tab and make it active."
  (let ((term (make-terminal :cols (tabterm-cols tt) :rows (tabterm-rows tt) :ppem (tabterm-ppem tt))))
    (start-pump term)
    (setf (tabterm-terminals tt) (append (tabterm-terminals tt) (list term))
          (tabterm-active tt) (1- (length (tabterm-terminals tt))))
    term))

(defun tabterm-render (tt)
  (let* ((fb (tabterm-fb tt)) (th (tabterm-tab-h tt)) (n (length (tabterm-terminals tt)))
         (tabw (tabterm-tabw tt)))
    (glass:with-fb-locked (fb)
      (glass:fb-rect fb 0 0 (glass:fb-width fb) th (glass:look :paper))
      (dotimes (i n)                                         ; the tabs, and the "+" that opens another
        (glass:fb-choice fb (1+ (* i tabw)) 1 (- tabw 1) (- th 2) (format nil "sh ~d" (1+ i)) (= i (tabterm-active tt))))
      (glass:fb-choice fb (1+ (* n tabw)) 1 (- tabw 1) (- th 2) "+" nil)
      (blit-image (terminal-fb (tabterm-active-term tt)) 0 th fb))))   ; active shell

(defun tabterm-tick (tt)
  "Re-render the tab window only when its active shell changed (or a switch forced
   it) — so an idle tabbed terminal costs nothing.  Runs on the render thread."
  (when (or (tabterm-forced tt) (terminal-take-dirty (tabterm-active-term tt)))
    (setf (tabterm-forced tt) nil)
    (tabterm-render tt)
    (setf (tabterm-dirty tt) t)))

(defun tabterm-take-dirty (tt)
  (prog1 (tabterm-dirty tt) (setf (tabterm-dirty tt) nil)))

(defun tabterm-kill (tt)
  "Close the tabbed terminal: stop the render thread and SIGHUP every shell."
  (setf (tabterm-alive tt) nil)
  (dolist (tm (tabterm-terminals tt)) (ignore-errors (kill-terminal tm))))

(defun tabterm-on-key (tt down keysym) (on-key (tabterm-active-term tt) down keysym))

(defun tabterm-on-mouse (tt mask lx ly)
  (let ((th (tabterm-tab-h tt))
        (press (and (logtest mask 1) (not (logtest (tabterm-last-mask tt) 1)))))
    (setf (tabterm-last-mask tt) mask)
    (if (< ly th)                                            ; on the tab bar
        (when press
          (let ((n (length (tabterm-terminals tt))) (idx (floor lx (tabterm-tabw tt))))
            (cond ((< idx n) (setf (tabterm-active tt) idx (tabterm-forced tt) t))
                  ((= idx n) (tabterm-new tt) (setf (tabterm-forced tt) t)))))
        (on-mouse (tabterm-active-term tt) mask lx (- ly th)))))  ; forward to the active shell

(defun make-tabbed-terminal (&key (cols 80) (rows 24) (ppem 14))
  "A tabbed terminal: a glass framebuffer showing a tab bar and one of several
   shells.  Use TABTERM-FB / TABTERM-ON-KEY / TABTERM-ON-MOUSE to embed it."
  (let* ((term (make-terminal :cols cols :rows rows :ppem ppem))
         (cw (terminal-cell-w term)) (ch (terminal-cell-h term)) (tab-h 22)
         (tt (make-tabterm :terminals (list term) :cols cols :rows rows :ppem ppem
                           :cell-w cw :cell-h ch :tab-h tab-h
                           :fb (glass:make-framebuffer (* cols cw) (+ tab-h (* rows ch)) (glass:look :paper)))))
    (start-pump term)
    (sb-thread:make-thread (lambda () (loop while (tabterm-alive tt)
                                            do (ignore-errors (tabterm-tick tt)) (sleep 1/30)))
                           :name "tabterm-render")
    tt))

(defun run (&key (port 5900) (cols 80) (rows 24) (ppem 16) (shell "/bin/bash") emoji-font)
  "Open SHELL in a pseudo-terminal and serve it as a terminal over VNC on PORT.
   Point any VNC client at localhost:PORT.  Blocks until the shell exits.
   EMOJI-FONT is an optional COLR colour-emoji font path (else a bundled one is tried)."
  (let ((tm (make-terminal :cols cols :rows rows :ppem ppem :shell shell :emoji-font emoji-font)))
    (render tm)
    (sb-thread:make-thread
     (lambda () (ignore-errors
                 (glass:serve (terminal-fb tm) port
                              :on-key (lambda (down k) (ignore-errors (on-key tm down k)))
                              :name "glass-term")))
     :name "glass-term-server")
    (pump tm)
    tm))
