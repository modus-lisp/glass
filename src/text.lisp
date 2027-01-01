;;;; text.lisp — first-class text on a glass framebuffer, via scribe.
;;;;
;;;; glass draws pixels; scribe turns font bytes + a string into anti-aliased,
;;;; gamma-correct coverage.  Here we marry them: FB-TEXT rasterizes each glyph
;;;; with scribe and composites its coverage straight into a glass framebuffer in
;;;; linear light (the way scribe does onto its own canvas), so glass gets real
;;;; typography without depending on McCLIM.  Pure CL, no FFI — the sovereign
;;;; text path for the WM chrome now, and for modus on bare metal later.
;;;;
;;;; This lives in the :glass/text system (adds a scribe dependency); the core
;;;; framebuffer + RFB server stay dependency-light.

(in-package #:glass)

(defun read-file-bytes (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s) v)))

(defun load-font (path)
  "A scribe font from the TrueType/OpenType file at PATH."
  (scribe:open-font (read-file-bytes path)))

;;; The UI faces: the Go fonts, from scribe's bundled ones -- drawn by Bigelow & Holmes, whose Lucida
;;; OpenWindows wrote its windows in, and with instructions that fit them to the pixels (*TEXT-HINTING*).
;;; Loaded lazily, cached.
(defvar *font-regular* nil)
(defvar *font-bold* nil)
(defvar *font-other* nil
  "The face a character the font in hand has none of is drawn from: Liberation Sans, with Hebrew, Vietnamese and more
   of the symbols, unless a host puts its own here.  :NONE when there is none to be had.")

(defvar *text-hinting* 40
  "The largest size, in pixels, at which FB-TEXT's glyphs are fitted to the pixel grid by their font's own
   instructions: stems and the tops of letters are then sharp lines, not two grey ones.  NIL: at none, T: at every.")

(defun %scribe-font (name)
  (asdf:system-relative-pathname :scribe (format nil "fonts/~a" name)))

(defun default-font (&optional bold)
  "The default UI font (Go), regular or BOLD.  Loaded once and cached -- except on
   a modus thread other than main, whose font could not be stored in the shared cache: it gets
   one of its own, uncached.  A host that draws text on another thread loads the faces on main
   first (SERVE-DESK does)."
  (flet ((cache (getter setter file)
           (or (funcall getter)
               (let ((f (load-font (%scribe-font file))))
                 (if #+modus (sb-thread:main-thread-p) #-modus t
                     (funcall setter f)
                     f)))))
    (if bold
        (cache (lambda () *font-bold*) (lambda (f) (setf *font-bold* f)) "Go-Bold.ttf")
        (cache (lambda () *font-regular*) (lambda (f) (setf *font-regular* f)) "Go-Regular.ttf"))))

(defvar *glyph-cache-owned* nil
  "True while *GLYPH-CACHE* is bound to a table the current thread made: a drawing thread binds
   both (see WITH-OWN-GLYPH-CACHE) and then fills its own cache, on modus as anywhere.")

(defun text-hinting ()
  "*TEXT-HINTING*, for SCRIBE:*HINTING* around text drawn by other means than FB-TEXT (gesso's), or NIL where it must not
   be: the hinter keeps what it works out, and on modus a thread that is not main may only where it has caches of its
   own (WITH-OWN-GLYPH-CACHE)."
  (and (or *glyph-cache-owned* #+modus (sb-thread:main-thread-p) #-modus t) *text-hinting*))

(defun other-font ()
  "*FONT-OTHER*, loaded at the first call, or NIL.  On a modus thread other than main it is the one main loaded or
   none: a face is too much to read for one character."
  (when (and (null *font-other*) #+modus (sb-thread:main-thread-p))
    (setf *font-other* (or (ignore-errors (load-font (%scribe-font "LiberationSans-Regular.ttf"))) :none)))
  (if (eq *font-other* :none) nil *font-other*))

;;; BITMAP FONTS.  A face drawn by hand for one size of pixel -- Sun's OPEN LOOK glyphs (openlook.lisp) -- where an
;;; outline would come out soft.  One is a font like scribe's to everything here: FB-TEXT and TEXT-WIDTH take either,
;;; and both fill the same glyph cache.
(defstruct (bitmap-font (:constructor make-bitmap-font (faces)))
  faces)       ; ((PIXELS ASCENT DESCENT GLYPHS) ...), GLYPHS a plist by character code (openlook.lisp says of what)

(defun %bitmap-face (font size)
  "(values FACE N): the face of FONT which, each of its pixels N wide, comes nearest to SIZE."
  (let ((best nil) (bn 1) (berr nil))
    (dolist (f (bitmap-font-faces font) (values best bn))
      (let* ((n (max 1 (round size (first f)))) (err (abs (- size (* n (first f))))))
        ;; as near and larger pixels, or no nearer: the face in hand
        (when (or (null best) (< err berr) (and (= err berr) (< n bn)))
          (setf best f bn n berr err))))))

(defun %bitmap-glyph (font code size)
  "CODE of FONT, a BITMAP-FONT, as %GLYPH-ENTRY-IN's entry; the default font's, of a character it has none of."
  (multiple-value-bind (face n) (%bitmap-face font size)
    (let ((str (getf (fourth face) code)))
      (if (null str)
          (let ((f (default-font)))
            (%glyph-entry f (scribe:font-glyph-index f code) size 0))
          (let ((fields '()) (start 0))
            (loop for end = (position #\Space str :start start)
                  do (push (subseq str start end) fields)
                     (if end (setf start (1+ end)) (return)))
            (setf fields (nreverse fields))
            (destructuring-bind (adv w h left bottom) (mapcar #'parse-integer (subseq fields 0 5))
              (let ((cov (make-array (* 2 n n w h) :element-type '(unsigned-byte 8) :initial-element 0)) (gw (* n w)))
                (loop for row in (nthcdr 5 fields) for gy from 0 below h
                      for bits = (parse-integer row :radix 16) for top = (1- (* 4 (length row)))
                      do (dotimes (gx w)
                           (when (logbitp (- top gx) bits)
                             (dotimes (j n)
                               (dotimes (i n)
                                 ;; full coverage, 4096, in two octets
                                 (setf (aref cov (* 2 (+ (* (+ (* gy n) j) gw) (* gx n) i))) 16))))))
                (list nil gw (* n h) (* n left) (- (* n (+ h bottom))) (* n adv) (and (plusp (* w h)) cov) (* 256 n adv)))))))))

(defun %other-gid (code)
  "CODE's glyph in OTHER-FONT as %GLYPH-ENTRY-IN takes it, a number below zero; 0, no glyph, when it has none."
  (let* ((f (other-font)) (g (or (and f (scribe:font-glyph-index f code)) 0)))
    (if (plusp g) (- g) 0)))

(declaim (inline %font-gid))
(defun %font-gid (font ch)
  (if (bitmap-font-p font)
      (char-code ch)
      (let ((g (scribe:font-glyph-index font (char-code ch))))
        (if (eql g 0) (%other-gid (char-code ch)) g))))

(defun text-ascent (font size)
  "How far FONT's baseline is below the top of a line FB-TEXT draws at SIZE, in pixels."
  (if (bitmap-font-p font)
      (multiple-value-bind (face n) (%bitmap-face font size) (* n (second face)))
      (round (* (scribe:font-ascent font) size) (scribe:font-units-per-em font))))

(defun text-width (string &key (size 13) (font (default-font)))
  "The advance width of STRING at SIZE px in FONT (for centring/layout).  Through the glyph
   cache, as FB-TEXT is: measuring rasterized every glyph afresh, which made laying out a line of
   text (word wrap measures every word) cost more than drawing it.  Summed in 256ths of a pixel,
   as FB-TEXT advances its pen, so no float is allocated per character."
  (let ((tbl (%glyph-table font size)) (w 0))
    (loop for ch across string do
      (incf w (or (nth 7 (%glyph-entry-in tbl font (%font-gid font ch) size 0))
                  (* 256 size))))
    (ceiling w 256)))

(declaim (inline %over))
(defun %over (dst8 lfg a ia)
  "Composite a FG channel, already in LINEAR light (LFG), over the 8-bit sRGB DST8 at coverage
   A (ia = 1-A).  Back to sRGB through scribe's 4096-entry table rather than LINEAR->SRGB's
   EXPT: three EXPTs a pixel were most of what a line of text cost on modus.  The table can
   land a level away from the exact curve; that is scribe's own compositing path too."
  (let ((l (+ (* ia (scribe:srgb->linear dst8)) (* a lfg))))
    (aref scribe:*linear->srgb* (min 4096 (max 0 (round (* l 4096d0)))))))

;;; THE GLYPH CACHE.  Rasterising a glyph from its outline is the expensive half of drawing
;;; text (0.7 ms a glyph on modus), and a UI draws the same few glyphs every frame.  Keyed by
;;; font, glyph, size and the pen's subpixel offset ROUNDED TO A QUARTER PIXEL -- an exact
;;; offset would make nearly every glyph a miss -- so a glyph may sit up to an eighth of a pixel
;;; from where the exact offset would put it.  On modus, whose threads share no memory, only the
;;; main thread fills it (a worker storing into the shared table is refused); other threads
;;; rasterise as before.
(defvar *glyph-cache* (make-hash-table :test 'eq #+sbcl :synchronized #+sbcl t)
  "FONT -> ((size . table) ...), each TABLE eql-keyed by (+ (* gid 4) quarter) -> entry.  Keyed
   without consing: the old (list font gid size q) EQUAL key was 64 bytes of garbage a glyph,
   most of what drawing a title allocated.")

(defun %glyph-table (font size)
  "The entry table for FONT at SIZE, made on first use."
  (let ((e (assoc size (gethash font *glyph-cache*))))
    (if e
        (cdr e)
        (let ((tbl (make-hash-table :test 'eql #+sbcl :synchronized #+sbcl t)))
          (when (or *glyph-cache-owned* #+modus (sb-thread:main-thread-p) #-modus t)
            (push (cons size tbl) (gethash font *glyph-cache*)))
          tbl))))

(defun glyph-cache-count ()
  "Entries in the glyph cache, over every font and size."
  (let ((n 0))
    (maphash (lambda (font sizes) (declare (ignore font))
               (dolist (e sizes) (incf n (hash-table-count (cdr e)))))
             *glyph-cache*)
    n))

(defun %glyph-entry-in (tbl font gid size quarter)
  "GID's entry in TBL (%GLYPH-TABLE FONT SIZE) at pen offset QUARTER/4 px (0..3):
   (nil w h left top advance coverage advance-256ths).  COVERAGE is per pixel in 4096ths as two
   packed bytes (high, low), NIL for a glyph with nothing to draw.  Packed bytes, not the
   rasterizer's double floats (nor a word per pixel): the cache is live heap, a copying collector
   copies all of it at every collection, and on modus the doubles made a prerendered desk's cache
   16 MB -- 60 ms more of every GC pause on a Pi Zero.  The first slot, once the double-float
   coverage, is kept NIL for the shape.  A GID below zero is that glyph of OTHER-FONT."
  (let ((key (+ (* gid 4) quarter)))
    (or (gethash key tbl)
        (when (bitmap-font-p font)          ; the same at every quarter: its pixels are the screen's
          (let ((r (%bitmap-glyph font gid size)))
            (when (or *glyph-cache-owned* #+modus (sb-thread:main-thread-p) #-modus t)
              (setf (gethash key tbl) r))
            r))
        (multiple-value-bind (cov w h left top adv)
            (let ((scribe:*hinting* (text-hinting)))
              (scribe:rasterize-glyph (if (minusp gid) (other-font) font) (abs gid) size :subpixel (* quarter 0.25d0)))
          (let ((r (list nil w h left top adv
                         (and cov
                              (let ((v (make-array (* 2 (length cov)) :element-type '(unsigned-byte 8))))
                                (dotimes (i (length cov) v)
                                  (let ((c (min 4096 (max 0 (round (* (aref cov i) 4096))))))
                                    (setf (aref v (* 2 i)) (ash c -8)
                                          (aref v (1+ (* 2 i))) (logand c 255))))))
                         (and adv (round (* adv 256))))))
            (when (or *glyph-cache-owned* #+modus (sb-thread:main-thread-p) #-modus t)
              (setf (gethash key tbl) r))
            r)))))

(defun %glyph-entry (font gid size quarter)
  "GID's cache entry at pen offset QUARTER/4 px (0..3); see %GLYPH-ENTRY-IN."
  (%glyph-entry-in (%glyph-table font size) font gid size quarter))

(defmacro with-own-glyph-cache (() &body body)
  "BODY with a glyph cache of this thread's own, and scribe's state too (SCRIBE:WITH-THREAD-STATE)
   -- for a thread that draws text all the time (a compositor) where shared caches are main's
   alone (modus)."
  `(let ((*glyph-cache* (make-hash-table :test 'eq)) (*glyph-cache-owned* t))
     (scribe:with-thread-state () ,@body)))

(defun %cached-glyph (font gid size sub)
  "(values nil w h left top advance) for GID at pen offset SUB (0 <= SUB < 1), rounded to a
   quarter pixel: the metrics (the coverage is FB-TEXT's, from %GLYPH-ENTRY)."
  (destructuring-bind (cov w h left top adv &rest more)
      (%glyph-entry font gid size (min 3 (round (* sub 4))))
    (declare (ignore more))
    (values cov w h left top adv)))

;;; INTEGER COMPOSITING.  FB-TEXT blended in double floats, and on modus every intermediate
;;; double is a heap object: a cached 16-px glyph cost ~4 ms to composite, and a title bar's two
;;; strings were most of a window-drag frame on a Pi Zero (55 ms; 15 fps).  Coverage and linear light
;;; are now in 4096ths -- *SRGB->LIN12* below, back through scribe's own
;;; 4096-entry *LINEAR->SRGB* -- so a pixel is a few fixnum multiplies.  Full coverage still
;;; writes the colour itself; a partial pixel can land a level from the double-float result.
(defvar *srgb->lin12*
  (let ((v (make-array 256)))
    (dotimes (i 256 v) (setf (aref v i) (round (* 4096 (scribe:srgb->linear i)))))))

(declaim (inline %over12))
(defun %over12 (dst8 lfg a ia)
  "FG (linear, 4096ths) over the sRGB byte DST8 at coverage A in 4096ths (IA = 4096 - A)."
  (aref scribe:*linear->srgb* (ash (+ (* ia (aref *srgb->lin12* dst8)) (* a lfg) 2048) -12)))

(defun fb-blend (fb x y color a)
  "COLOR over pixel (X,Y) of FB at coverage A in 4096ths (no-op out of bounds; ignores the
   clip box), in either format, as FB-TEXT blends: gamma-correct in :XRGB; in :I420 luma
   blended and the pixel's 2x2 chroma block nudged a quarter of A toward COLOR's chroma --
   or, at full coverage, given it, as FB-PUT does."
  (when (and (> a 0) (< -1 x (fb-width fb)) (< -1 y (fb-height fb)))
    (let ((idx (+ (* y (fb-width fb)) x)) (a (min a 4096)))
      (if (eq (fb-format fb) :i420)
          (let* ((yp (fb-y fb)) (up (fb-u fb)) (vp (fb-v fb))
                 (ci (+ (ash x -1) (* (ash y -1) (fb-chroma-width fb))))
                 ;; full coverage is FB-PUT's chroma; a partial pixel nudges it a quarter of A
                 (ia (- 4096 a)) (q (if (>= a 4096) 4096 (ash a -2))) (iq (- 4096 q)))
            (declare (type (simple-array (unsigned-byte 8) (*)) yp up vp))
            (setf (aref yp idx) (ash (+ (* (aref yp idx) ia) (* (%rgb-y color) a) 2048) -12)
                  (aref up ci) (ash (+ (* (aref up ci) iq) (* (%rgb-u color) q) 2048) -12)
                  (aref vp ci) (ash (+ (* (aref vp ci) iq) (* (%rgb-v color) q) 2048) -12)))
          (let ((px (fb-pixels fb)))
            (declare (type (simple-array (unsigned-byte 32) (*)) px))
            (setf (aref px idx)
                  (if (>= a 4096)
                      (logand color #xffffff)
                      (let ((d (aref px idx)) (ia (- 4096 a)))
                        (logior (ash (%over12 (ldb (byte 8 16) d) (aref *srgb->lin12* (ldb (byte 8 16) color)) a ia) 16)
                                (ash (%over12 (ldb (byte 8 8) d) (aref *srgb->lin12* (ldb (byte 8 8) color)) a ia) 8)
                                (%over12 (ldb (byte 8 0) d) (aref *srgb->lin12* (ldb (byte 8 0) color)) a ia)))))))))
  color)

(defun %glyph-xrgb (px fw icov w ox oy gx0 gy0 gx1 gy1 a12 fr fg fbb solid)
  "FB-TEXT's pixels in :XRGB: columns GX0 to GX1, rows GY0 to GY1 (exclusive, clipped) of a glyph W wide whose coverage
   is ICOV, its corner at (OX,OY) of PX, rows FW apart; A12 the run's opacity, FR FG FBB the colour in linear light,
   SOLID as it is stored.  Everything declared, the tables held: undeclared, a pixel took a PowerBook G4 a microsecond."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (type (simple-array (unsigned-byte 8) (*)) icov)
           (type fixnum fw w ox oy gx0 gy0 gx1 gy1 solid) (type (integer 0 4096) a12 fr fg fbb)
           (optimize (speed 3) (safety 0)))
  (let ((lin *srgb->lin12*) (back scribe:*linear->srgb*))
    (declare (type simple-vector lin) (type (simple-array (unsigned-byte 8) (*)) back))
    (macrolet ((over (dst8 lfg)
                 `(the fixnum (aref back (ash (the fixnum (+ (the fixnum (* ia (the fixnum (svref lin ,dst8))))
                                                             (the fixnum (* a ,lfg)) 2048))
                                              -12)))))
      (loop for gy fixnum from gy0 below gy1
            do (let ((ci (* 2 (+ (the fixnum (* gy w)) gx0))) (idx (+ (the fixnum (* (+ oy gy) fw)) ox gx0)))
                 (declare (type fixnum ci idx))
                 (loop for gx fixnum from gx0 below gx1
                       do (let ((c (logior (ash (aref icov ci) 8) (aref icov (the fixnum (1+ ci))))))
                            (declare (type (integer 0 4096) c))
                            (when (> c 0)
                              (let* ((a (if (= a12 4096) c (ash (the fixnum (* a12 c)) -12))) (ia (- 4096 a)))
                                (declare (type (integer 0 4096) a ia))
                                (setf (aref px idx)
                                      (if (= a 4096)
                                          solid           ; full coverage: the colour, no blend
                                          (let ((dst (aref px idx)))
                                            (declare (type (unsigned-byte 32) dst))
                                            (logior (ash (over (ldb (byte 8 16) dst) fr) 16)
                                                    (ash (over (ldb (byte 8 8) dst) fg) 8)
                                                    (over (ldb (byte 8 0) dst) fbb))))))))
                          (setf ci (+ ci 2) idx (+ idx 1))))))))

(defun fb-text (fb x y string &key (size 13) (color +black+) (font (default-font))
                                   (alpha 1d0))
  "Draw STRING onto FB with its top-left near (X,Y), at SIZE px, in COLOR
   (0xRRGGBB), anti-aliased + gamma-correct.  Returns the ending pen x.

   ALPHA (0..1) scales the whole run's opacity.  It costs nothing to have: the glyph
   coverage is already an alpha and already blended per pixel, so this multiplies the
   number that was there rather than adding a compositing path.  1.0 is what every
   caller had before and is bit-identical to it."
  (let* ((baseline (+ y (text-ascent font size)))
         (fr (aref *srgb->lin12* (ldb (byte 8 16) color)))
         (fg (aref *srgb->lin12* (ldb (byte 8 8) color)))
         (fbb (aref *srgb->lin12* (ldb (byte 8 0) color)))
         (a12 (min 4096 (max 0 (round (* alpha 4096)))))
         (solid (logand color #xffffff))
         (px (fb-pixels fb)) (fw (fb-width fb)) (fh (fb-height fb))
         ;; :I420: luma blended per pixel; each pixel nudges its 2x2 chroma block a quarter
         ;; of its coverage toward the text's chroma, so a block the glyph fills becomes the
         ;; text's colour and a block it grazes barely moves
         (i420 (eq (fb-format fb) :i420))
         (yp (fb-y fb)) (up (fb-u fb)) (vp (fb-v fb)) (cw (and i420 (fb-chroma-width fb)))
         (ty (and i420 (%rgb-y color))) (tu (and i420 (%rgb-u color))) (tv (and i420 (%rgb-v color)))
         ;; THE CLIP BOX, like FB-RECT: a compositor redrawing one damaged rectangle draws a title
         ;; that crosses its edge, and glyphs outside it must not land on what was not redrawn
         (clip (fb-clip fb))
         (cx0 (if clip (max 0 (first clip)) 0)) (cy0 (if clip (max 0 (second clip)) 0))
         (cx1 (if clip (min fw (third clip)) fw)) (cy1 (if clip (min fh (fourth clip)) fh))
         ;; THE PEN in 256ths of a pixel, a fixnum: it was a double float, boxed afresh per glyph
         ;; on modus.  A glyph is drawn at the nearest quarter pixel; three quarters and a half
         ;; and up is the next pixel at offset 0 (the same coverage, and an entry the cache has).
         (pen (* x 256))
         (tbl (%glyph-table font size)))
    (loop for ch across string do
      (let* ((gid (%font-gid font ch))
             (quarter (ash (+ (logand pen 255) 32) -6))
             (pen-x (+ (ash pen -8) (if (= quarter 4) 1 0))))
        (destructuring-bind (cov w h left top adv icov adv256)
            (%glyph-entry-in tbl font gid size (if (= quarter 4) 0 quarter))
          (declare (ignore cov adv))
          (when icov
            (let ((ox (+ pen-x left)) (oy (+ baseline top)))
              (if (not i420)
                  (%glyph-xrgb px fw icov w ox oy (max 0 (- cx0 ox)) (max 0 (- cy0 oy)) (min w (- cx1 ox)) (min h (- cy1 oy))
                               a12 fr fg fbb solid)
                  (dotimes (gy h)
                    (let ((fy (+ oy gy)))
                      (when (and (<= cy0 fy) (< fy cy1))
                        (let ((frow (* fy fw)) (crow (* gy w)))
                          (dotimes (gx w)
                            (let ((c (logior (ash (aref icov (* 2 (+ crow gx))) 8)
                                             (aref icov (1+ (* 2 (+ crow gx))))))
                                  (fx (+ ox gx)))
                              (when (and (> c 0) (<= cx0 fx) (< fx cx1))
                                (let* ((idx (+ frow fx))
                                       (a (if (= a12 4096) c (ash (* a12 c) -12)))
                                       (ia (- 4096 a))
                                       (ci (+ (ash fx -1) (* (ash fy -1) cw)))
                                       (q (ash a -2)) (iq (- 4096 q)))
                                  (setf (aref yp idx) (ash (+ (* (aref yp idx) ia) (* ty a) 2048) -12)
                                        (aref up ci) (ash (+ (* (aref up ci) iq) (* tu q) 2048) -12)
                                        (aref vp ci) (ash (+ (* (aref vp ci) iq) (* tv q) 2048) -12)))))))))))))
          (incf pen (or adv256 (* 256 size))))))
    (ash pen -8)))
