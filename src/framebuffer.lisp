;;;; framebuffer.lisp — an in-memory 32-bit framebuffer + drawing primitives.
;;;;
;;;; Pixels are 0x00RRGGBB (X8R8G8B8) in a flat row-major (unsigned-byte 32)
;;;; array — the same value the RFB pixel format advertises, so serving a rect is
;;;; just writing the pixels out little-endian.  All drawing is clipped to the
;;;; framebuffer bounds, so callers never have to bounds-check.
;;;;
;;;; AND THEY ARE sRGB, which until now was true and unwritten.  See
;;;; +PIXEL-COLOUR-SPACE+ below: the numbers meant something specific all along, and
;;;; the only cost of never saying so is that nothing can reason about it.

(in-package #:glass)

;;; ---- what a pixel MEANS -----------------------------------------------------
;;; Distinct from what a pixel IS, which the header above describes.  Every channel
;;; here is sRGB: 8 bits, non-linear, the IEC 61966-2-1 transfer curve, Rec.709
;;; primaries, D65 white.  That is what a browser assumes of an untagged image, what
;;; RFB clients assume of a framebuffer, and what these numbers have always been —
;;; the change is only that it is now stated.
;;;
;;; It is stated because a colour space you have not named cannot be converted FROM.
;;; A wider one (10-bit, Rec.2020, PQ) is four layers of work away — see
;;; docs/density-and-colour.md — and none of that work can even be described while
;;; the current space is an assumption living in nobody's head in particular.
;;;
;;; NOT a promise that anything is colour-managed.  Nothing converts, and nothing
;;; should start converting on the strength of this constant existing; it records
;;; what is true so that a future second answer has a first one to differ from.
;;;
;;; The distinction that matters most is already made elsewhere and deliberately:
;;; gesso composites coverage in LINEAR light (via scribe) while blitting images in
;;; device space, because those are genuinely different operations on these values.
;;; That is the hard half of colour management and it predates this note.

(defconstant +pixel-colour-space+ :srgb
  "The colour space of every pixel in a FRAMEBUFFER: sRGB, 8 bits per channel,
non-linear, Rec.709 primaries, D65 white.

Recorded rather than enforced.  Read it when code needs to state an assumption it is
already making — an encoder describing its output, an image decoder deciding whether
to convert — and do not read it as a claim that any conversion happens.")

(declaim (inline rgb))
(defun rgb (r g b)
  "An X8R8G8B8 pixel from 8-bit sRGB R, G, B.

The channels are sRGB-encoded, NOT linear light: 128 is the middle of the encoding and
about 21% of the light.  Anything averaging or interpolating these values — a blend, a
gradient, a downscale — is wrong in the dark unless it converts first, which is why
gesso does its coverage blending in linear space and says so.  See
+PIXEL-COLOUR-SPACE+.

Keep constructing pixels through here rather than packing the integer by hand: it is
the one place the representation is decided, and the only reason a future widening
would not have to visit every call site in the tree."
  (logior (ash (logand r #xff) 16) (ash (logand g #xff) 8) (logand b #xff)))

(defconstant +black+ #x000000)
(defconstant +white+ #xffffff)
(defconstant +red+   #xff0000)
(defconstant +green+ #x00ff00)
(defconstant +blue+  #x0000ff)

;;; The framebuffer's ONE platform seam: a lock guarding the RESIZE array-swap
;;; against a concurrent reader (the RFB server thread).  Real on SBCL; a no-op
;;; where sb-thread is absent (e.g. modus, which will supply its own concurrency
;;; model).  Everything else in this file — and in the text primitive — is pure
;;; Common Lisp with no FFI, so the drawing path drops onto any CL.
;;; SHARING ACROSS THREADS.  modus threads share no state: a thread's objects live in its own
;;; heap, and storing one into memory another thread owns is refused.  A value meant for other
;;; threads is SENT -- copied into shared memory -- by MODUS:SHARE, which costs nothing for an
;;; object that is already shared (or an immediate) and is the identity everywhere else.  Every
;;; store below of a value that other threads will read goes through %SHARE.  A closure cannot be
;;; copied: on modus a closure stays with the thread that made it.
(defun %share (x) #+modus (modus:share x) #-modus x)

(defun %shared-array (n &rest args)
  "MAKE-ARRAY, in memory every thread may hold: on modus a thread's own objects may not be stored
   into shared structure (a framebuffer the senders read), and MODUS:SHARE will not copy a typed
   pixel array -- so a buffer made by one thread for others is allocated shared to begin with."
  #+modus (apply #'modus:make-shared-array n args)
  #-modus (apply #'make-array n args))

#+sb-thread (defun %fb-make-lock (&optional (name "framebuffer"))
              (sb-thread:make-mutex :name name))
#-sb-thread (defun %fb-make-lock (&optional name) (declare (ignore name)) nil)

;; Short critical section around the (damage copy frameno) frame triple — NOT the pixel
;; FB-LOCK, which the sender holds for a whole (long) encode.  Guards FB-MARK-FRAME's
;; compose against the sender's FB-TAKE-FRAME (read + reset).
#+sb-thread (defmacro %with-frame-lock ((fb) &body body)
              `(sb-thread:with-mutex ((fb-frame-lock ,fb)) ,@body))
#-sb-thread (defmacro %with-frame-lock ((fb) &body body)
              (declare (ignore fb)) `(progn ,@body))

;;; ---- the pixel FORMAT -------------------------------------------------------
;;; What a pixel IS, as the header says, is X8R8G8B8 -- for a framebuffer whose FORMAT is
;;; :XRGB, the default and every framebuffer there was before this.  A framebuffer can
;;; instead be :I420: planar Y'CbCr 4:2:0 (BT.601, limited range), three byte planes, Y at
;;; full resolution and Cb/Cr at half in each direction -- the format a VP8 decoder hands
;;; out and a VP8 encoder takes, and one a display controller can scan out as it stands
;;; (the Pi's HVS does).  A machine whose screen and whose video are both Y'CbCr then never
;;; converts at all: a decoded picture is copied into the framebuffer plane by plane, and
;;; the screen reads the framebuffer.
;;;
;;; Drawing is the same API in either format: colours are still X8R8G8B8 integers, and
;;; each primitive converts once.  What 4:2:0 costs is chroma resolution -- one Cb/Cr
;;; sample per 2x2 block -- so a 1-pixel coloured line or coloured text has soft colour
;;; edges (its brightness stays exact).  Measured on the Zero's HVS at 11-16 px: legible,
;;; and white text is untouched.  FB-GET converts back, so readers that want X8R8G8B8 (an
;;; RFB encoder, a screenshot) keep working; FB-PIXELS is :XRGB-only.
(defvar *default-fb-format* :xrgb
  "The FORMAT MAKE-FRAMEBUFFER gives a framebuffer when none is named: :XRGB or :I420.
   A platform whose screen is Y'CbCr binds it once, and everything -- the desk, its
   windows -- is made in that format.")

(declaim (inline %rgb-y %rgb-u %rgb-v))
(defun %rgb-y (c)
  (let ((r (ldb (byte 8 16) c)) (g (ldb (byte 8 8) c)) (b (ldb (byte 8 0) c)))
    (+ 16 (ash (+ (* 66 r) (* 129 g) (* 25 b) 128) -8))))
(defun %rgb-u (c)
  (let ((r (ldb (byte 8 16) c)) (g (ldb (byte 8 8) c)) (b (ldb (byte 8 0) c)))
    (+ 128 (ash (+ (* -38 r) (* -74 g) (* 112 b) 128) -8))))
(defun %rgb-v (c)
  (let ((r (ldb (byte 8 16) c)) (g (ldb (byte 8 8) c)) (b (ldb (byte 8 0) c)))
    (+ 128 (ash (+ (* 112 r) (* -94 g) (* -18 b) 128) -8))))

(defun %ycc-rgb (y u v)
  "X8R8G8B8 from BT.601 limited-range Y'CbCr."
  (let* ((c (- y 16)) (d (- u 128)) (e (- v 128))
         (r (ash (+ (* 298 c) (* 409 e) 128) -8))
         (g (ash (+ (* 298 c) (* -100 d) (* -208 e) 128) -8))
         (b (ash (+ (* 298 c) (* 516 d) 128) -8)))
    (logior (ash (max 0 (min 255 r)) 16) (ash (max 0 (min 255 g)) 8) (max 0 (min 255 b)))))

(defun %u8-plane (n v) (%shared-array n :element-type '(unsigned-byte 8) :initial-element v))

(defstruct (framebuffer (:conc-name fb-) (:constructor %make-framebuffer))
  (width  0 :type fixnum)
  (height 0 :type fixnum)
  (pixels #() :type (simple-array (unsigned-byte 32) (*)))   ; :XRGB only
  (format :xrgb)                                             ; :XRGB or :I420
  (y nil) (u nil) (v nil)            ; :I420 planes: W x H, and ceil(W/2) x ceil(H/2) twice
  ;; Guards the (width height pixels) triple against a RESIZE racing a reader.
  ;; Per-pixel content races are benign (a stale read is re-sent next update);
  ;; only the array swap needs protecting, so readers grab this only to snapshot.
  (%lock nil)                                ; FB-LOCK: made on first use (see there)
  ;; Content version: a writer bumps it via FB-TOUCH so a reader (the RFB sender)
  ;; can cheaply tell "nothing changed since I last looked" and skip a full diff.
  (generation 0)
  ;; Clip rectangle (x0 y0 x1 y1, exclusive) confining drawing to a region, or NIL
  ;; for none — lets the compositor redraw only a damaged rectangle (WITH-FB-CLIP).
  (clip nil)
  ;; Frame counter + last damage box: bumped once per COMPOSITE (FB-MARK-FRAME),
  ;; so the RFB sender can diff only the region that just changed, not the whole
  ;; screen — the "we're the compositor, we already know what changed" shortcut.
  ;; (Named FRAMENO, not FRAME: FB-FRAME is already the rectangle-outline drawer.)
  (frameno 0)
  (damage nil)                          ; accumulated (x0 y0 x1 y1), or :FULL, since last take
  (copy nil)                            ; composed move: (src-x src-y dst-x dst-y w h) -> CopyRect
  (copy-exact nil)                      ; T while every mark since the last take was an EXACT move
  (mark-time 0 :type fixnum)            ; when the oldest unsent change was marked (backlog clock)
  ;; NAMED APART, because a deadlock report is only as useful as the names in it.  Every
  ;; framebuffer has TWO of these and both used to be called "framebuffer", so a cycle
  ;; between them read as "framebuffer waited for framebuffer" — true, unhelpful, and
  ;; ambiguous about whether the two were different framebuffers or the two locks of one.
  (%frame-lock nil)                     ; FB-FRAME-LOCK: guards the (damage copy frameno) triple
  ;; :I420 only: an X8R8G8B8 copy, kept up to date a region at a time by FB-XRGB-VIEW, for a
  ;; reader that speaks X8R8G8B8 only (the RFB encoder)
  (%xrgb-view nil)
  ;; (X Y W H KEY): where a hardware video plane shows through this framebuffer -- painted KEY
  ;; there, the colour the plane is keyed to -- or NIL.  See *VIDEO-PLANE-HOOK*.
  (video nil))

;;; THE TWO LOCKS ARE MADE ON FIRST USE.  A framebuffer used to make both when it was made, and on
;;; bare Modus a mutex is a 64-byte cell from a fixed arena that is never given back: every menu,
;;; temporary buffer, closed window and resize leaked two, and the T420 desk ran out after ~4
;;; hours (511 cells) -- each frame then failed in the Station Clock's draw.  Most framebuffers are
;;; never locked: only one a sender reads or a compositor marks is.  One lock serialises the making,
;;; so two threads racing to lock a fresh framebuffer get the same mutex.
#+sb-thread (defvar *fb-lock-making* (%fb-make-lock "fb-lock-making"))
(defun %fb-make-lock-now (fb frame-p)
  #-sb-thread (declare (ignore fb frame-p))
  #+sb-thread
  (sb-thread:with-mutex (*fb-lock-making*)
    (if frame-p
        (or (fb-%frame-lock fb) (setf (fb-%frame-lock fb) (%share (%fb-make-lock "fb-frame"))))
        (or (fb-%lock fb) (setf (fb-%lock fb) (%share (%fb-make-lock "fb-pixels"))))))
  #-sb-thread nil)
(declaim (inline fb-lock fb-frame-lock))
(defun fb-lock (fb)
  "FB's pixel lock (WITH-FB-LOCKED), made the first time it is asked for."
  (or (fb-%lock fb) (%fb-make-lock-now fb nil)))
(defun fb-frame-lock (fb)
  "FB's frame-triple lock (FB-MARK-FRAME / FB-TAKE-FRAME), made the first time it is asked for."
  (or (fb-%frame-lock fb) (%fb-make-lock-now fb t)))

(defun fb-touch (fb)
  "Mark FB's contents as changed (bumps its generation).  Writers call this after
   drawing so the RFB sender knows to re-scan; an untouched fb is diff-free."
  (setf (fb-generation fb) (logand (1+ (fb-generation fb)) most-positive-fixnum)))

(defun %fb-damage-union (a b)
  "Union two damage marks: :FULL dominates, NIL is identity, else the bounding box."
  (cond ((or (eq a :full) (eq b :full)) :full)
        ((null a) b)
        ((null b) a)
        (t (destructuring-bind (ax0 ay0 ax1 ay1) a
             (destructuring-bind (bx0 by0 bx1 by1) b
               (list (min ax0 bx0) (min ay0 by0) (max ax1 bx1) (max ay1 by1)))))))

(defun %fb-copy-compose (old new)
  "Fold two successive move copies (sx sy dx dy w h) into ONE, or NIL if nothing survives.
   Both are translations, so the pixels a single CopyRect can still carry are exactly those
   NEW moved AND OLD had already put there: intersect OLD's destination with NEW's source,
   then map that patch back to OLD's source and forward to NEW's destination.  This is
   'CopyRect farther' — the hint spans however many frames the sender fell behind.

   A dragged window (OLD's dst == NEW's src, same size) survives whole, which is the case
   this started as; a SCROLL, where each frame moves the same full-width block by a
   different amount, keeps the sub-block common to both (total offset, shorter block) —
   the previous exact-chain test rejected that and threw the hint away.  A non-move
   composite (NEW NIL) keeps OLD (nothing moved; the extra damage rides the diff).

   Dropping to NIL is always SAFE, never wrong: a copy is only ever a shortcut past pixels
   the diff would otherwise re-encode, and the sender applies the same move to the client's
   snapshot before diffing, so whatever the copy does not carry is simply sent."
  (cond
    ((null new) old)
    ((null old) new)
    (t (destructuring-bind (osx osy odx ody ow oh) old
         (destructuring-bind (nsx nsy ndx ndy nw nh) new
           (let* ((x0 (max odx nsx)) (y0 (max ody nsy))                  ; overlap, in OLD's
                  (x1 (min (+ odx ow) (+ nsx nw)))                       ; destination space
                  (y1 (min (+ ody oh) (+ nsy nh)))
                  (w (- x1 x0)) (h (- y1 y0)))
             (when (and (plusp w) (plusp h))
               (list (+ osx (- x0 odx)) (+ osy (- y0 ody))               ; back to OLD's source
                     (+ ndx (- x0 nsx)) (+ ndy (- y0 nsy))               ; on to NEW's destination
                     w h))))))))

(defun fb-mark-frame (fb damage &optional copy exact)
  "Record that a composite changed region DAMAGE ((x0 y0 x1 y1) or :FULL) and, if it was a
   window MOVE, COPY = (src-x src-y dst-x dst-y w h) so the sender can CopyRect the moved
   pixels.  ACCUMULATES onto whatever the sender has not taken yet: damage is unioned and
   successive same-window moves are composed (%FB-COPY-COMPOSE), so a sender several frames
   behind still gets ONE snapshot->current CopyRect instead of re-encoding.  Advances the
   frame counter."
  (%with-frame-lock (fb)
    ;; EXACT (a host's question, not a sender's): the mark is a move and nothing else -- DAMAGE is
    ;; the moved box and the strips it uncovered, the destination holds exactly the source's
    ;; pixels.  It stays true only while every mark since the last take was one, so a host that
    ;; replays COPY on its own screen and copies only DAMAGE less COPY's destination is exact; a
    ;; sender, which applies COPY and diffs all of DAMAGE, need not ask.
    (setf (fb-copy-exact fb) (and copy exact (or (null (fb-damage fb)) (fb-copy-exact fb)) t))
    (when (null (fb-damage fb))           ; first change since the sender's last take: start the
      (setf (fb-mark-time fb) (get-internal-real-time)))  ; backlog clock for this batch
    ;; Shared: the compositor that marks is often not the sender that takes (%SHARE).
    (setf (fb-damage fb) (%share (%fb-damage-union (fb-damage fb) damage))
          (fb-copy fb)   (%share (%fb-copy-compose (fb-copy fb) copy))
          (fb-frameno fb) (logand (1+ (fb-frameno fb)) most-positive-fixnum))))

(defun fb-take-frame (fb)
  "Atomically read the accumulated (FRAMENO DAMAGE COPY MARK-TIME EXACT) and clear DAMAGE/COPY,
   so the next composite starts a fresh accumulation from where the client now is.  MARK-TIME is
   when the oldest change in this batch was marked, so the sender can measure its backlog (now -
   MARK-TIME = how long the change waited).  EXACT is true when every change in the batch was a
   move marked exact (FB-MARK-FRAME): replaying COPY and showing DAMAGE less COPY's destination
   reproduces the framebuffer.  The sender calls this once per update it sends."
  (%with-frame-lock (fb)
    (multiple-value-prog1 (values (fb-frameno fb) (fb-damage fb) (fb-copy fb) (fb-mark-time fb)
                                  (and (fb-copy fb) (fb-copy-exact fb)))
      (setf (fb-damage fb) nil (fb-copy fb) nil))))

(defun fb-take-copy (fb)
  "Atomically read and clear FB's accumulated COPY hint, leaving DAMAGE alone.

   For a framebuffer that no RFB sender serves directly — a window-manager SURFACE,
   which somebody paints into and a compositor then blits onto the screen — this is
   how the compositor asks the one question it needs: \"how did your content
   translate since I last looked?\".  The answer is in the surface's own coordinates
   and, like FB-TAKE-FRAME, is CONSUMED, so a hint is never replayed against pixels
   it no longer describes.  The damage mark is left for whoever owns it."
  (%with-frame-lock (fb) (prog1 (fb-copy fb) (setf (fb-copy fb) nil))))

(defun %clip-intersect (clip x0 y0 x1 y1)
  "Intersect the (possibly NIL) CLIP box with (x0 y0 x1 y1)."
  (if clip
      (list (max (first clip) x0) (max (second clip) y0)
            (min (third clip) x1) (min (fourth clip) y1))
      (list x0 y0 x1 y1)))

(defmacro with-fb-clip ((fb x y w h) &body body)
  "Confine drawing in BODY to the rectangle (X,Y,W,H) intersected with any current
   clip.  fb-fill/fb-rect/blit-fb honour it; used for damage-limited compositing."
  (let ((g (gensym)) (old (gensym)))
    `(let* ((,g ,fb) (,old (fb-clip ,g)))
       ;; Shared: the thread that clips is often not the one that made FB (%SHARE).
       (setf (fb-clip ,g) (%share (%clip-intersect ,old ,x ,y (+ ,x ,w) (+ ,y ,h))))
       (unwind-protect (progn ,@body) (setf (fb-clip ,g) ,old)))))

#+sb-thread (defmacro with-fb-locked ((fb) &body body)
              ;; recursive: fb-resize (which locks) may be called inside a held
              ;; with-fb-locked (e.g. a terminal re-grids under its render lock).
              `(sb-thread:with-recursive-lock ((fb-lock ,fb)) ,@body))

#+sb-thread
(defmacro with-fb-locked-or ((fb &key (seconds 0.05)) give-up &body body)
  "BODY under FB's lock, or GIVE-UP if it cannot be had within SECONDS.

   FOR A CALLER THAT MUST NOT BLOCK.  The compositor holds one framebuffer's lock while
   it reaches for another's, and a thread that walks those two in the other order is a
   deadlock — one that froze an entire desktop, because the thread that blocks here is
   the one drawing the screen.

   This does not fix an inversion; it makes the compositor decline to participate in
   one.  The worst case becomes a surface that is one frame stale instead of a session
   that never paints again, and staleness is self-correcting: the next composite tries
   again."
  (let ((g (gensym "FB")))
    `(let ((,g ,fb))
       ;; WITH-FB-LOCKED is recursive and callers rely on that, so a thread may well
       ;; already hold this one.  GRAB-MUTEX is not recursive: asking for a mutex we own
       ;; would block on ourselves, which is the exact failure this macro exists to
       ;; avoid, arrived at from the other side.
       (if (sb-thread:holding-mutex-p (fb-lock ,g))
           (progn ,@body)
           (if (sb-thread:grab-mutex (fb-lock ,g) :timeout ,seconds)
               (unwind-protect (progn ,@body) (sb-thread:release-mutex (fb-lock ,g)))
               ,give-up)))))

#-sb-thread (defmacro with-fb-locked-or ((fb &key seconds) give-up &body body)
              (declare (ignore fb seconds give-up)) `(progn ,@body))
#-sb-thread (defmacro with-fb-locked ((fb) &body body)
              (declare (ignore fb)) `(progn ,@body))

(defun fb-chroma-width (fb) (ceiling (fb-width fb) 2))
(defun fb-chroma-height (fb) (ceiling (fb-height fb) 2))

(defun %i420-planes (fb width height fill)
  (let ((cn (* (ceiling width 2) (ceiling height 2))))
    ;; Planes in shared memory (%U8-PLANE): FB-RESIZE runs this on whichever thread resizes
    ;; (the WM's compositor), and the senders read them.
    (setf (fb-y fb) (%u8-plane (* width height) (%rgb-y fill))
          (fb-u fb) (%u8-plane cn (%rgb-u fill))
          (fb-v fb) (%u8-plane cn (%rgb-v fill)))
    fb))

(defun make-framebuffer (width height &optional (fill +black+) (format *default-fb-format*))
  "A WIDTH x HEIGHT framebuffer, cleared to FILL, in FORMAT (:XRGB or :I420)."
  (if (eq format :i420)
      (%i420-planes (%make-framebuffer :width width :height height :format :i420
                                       :pixels (make-array 0 :element-type '(unsigned-byte 32)))
                    width height fill)
      (let ((px (make-array (* width height) :element-type '(unsigned-byte 32)
                                             :initial-element (logand fill #xffffff))))
        (%make-framebuffer :width width :height height :pixels px))))

(defun fb-resize (fb width height &optional (fill +black+))
  "Resize FB in place to WIDTH x HEIGHT (contents reset to FILL).  Atomic against
   readers that snapshot under WITH-FB-LOCKED.  No-op if the size is unchanged."
  (with-fb-locked (fb)
    (unless (and (= width (fb-width fb)) (= height (fb-height fb)))
      (if (eq (fb-format fb) :i420)
          (%i420-planes fb width height fill)
          ;; shared: the resizing thread (the WM's compositor) is not the one the senders are
          (setf (fb-pixels fb) (%shared-array (* width height) :element-type '(unsigned-byte 32)
                                                              :initial-element (logand fill #xffffff))))
      (setf (fb-width fb) width
            (fb-height fb) height
            (fb-video fb) nil)
      (fb-touch fb)))
  fb)

(declaim (inline %in-bounds fb-put fb-get))
(defun %in-bounds (fb x y)
  (and (>= x 0) (>= y 0) (< x (fb-width fb)) (< y (fb-height fb))))

(defun fb-put (fb x y color)
  "Set pixel (X,Y) to COLOR (no-op if out of bounds).  In :I420 the pixel's luma is
   exact and its 2x2 chroma block takes COLOR's chroma."
  (when (%in-bounds fb x y)
    (if (eq (fb-format fb) :i420)
        (let ((ci (+ (ash x -1) (* (ash y -1) (fb-chroma-width fb)))))
          (setf (aref (fb-y fb) (+ (* y (fb-width fb)) x)) (%rgb-y color)
                (aref (fb-u fb) ci) (%rgb-u color)
                (aref (fb-v fb) ci) (%rgb-v color)))
        (setf (aref (fb-pixels fb) (+ (* y (fb-width fb)) x)) (logand color #xffffff)))
    (fb-touch fb))
  color)

(defun fb-get (fb x y)
  "Pixel (X,Y) as X8R8G8B8, or 0 if out of bounds."
  (cond ((not (%in-bounds fb x y)) 0)
        ((eq (fb-format fb) :i420)
         (let ((ci (+ (ash x -1) (* (ash y -1) (fb-chroma-width fb)))))
           (%ycc-rgb (aref (fb-y fb) (+ (* y (fb-width fb)) x))
                     (aref (fb-u fb) ci) (aref (fb-v fb) ci))))
        (t (aref (fb-pixels fb) (+ (* y (fb-width fb)) x)))))

(defun fb-fill (fb color)
  "Clear the framebuffer to COLOR (only the clip region, if a clip is set)."
  (let ((clip (fb-clip fb)))
    (if clip
        (fb-rect fb (first clip) (second clip) (- (third clip) (first clip)) (- (fourth clip) (second clip)) color)
        (progn (if (eq (fb-format fb) :i420)
                   (progn (fill (fb-y fb) (%rgb-y color))
                          (fill (fb-u fb) (%rgb-u color))
                          (fill (fb-v fb) (%rgb-v color)))
                   (fill (fb-pixels fb) (logand color #xffffff)))
               (fb-touch fb))))
  color)

;;; A NARROW RUN BY HAND: on Modus FILL and REPLACE check their arguments for longer than a few pixels take to store
;;; (2-4 us a call on a PowerBook G4, 50 ns a pixel), and the edges of a window are tall and a pixel or two wide.
(defconstant +narrow+ 24 "Rows of at most so many pixels are stored by a loop, not by FILL or REPLACE.")

(defun %narrow-rect (p stride x0 y0 x1 y1 v)
  "Columns X0 to X1, rows Y0 to Y1 (exclusive, already clipped) of the 32-bit pixels P, rows STRIDE apart: all V."
  (declare (type (simple-array (unsigned-byte 32) (*)) p) (type fixnum stride x0 y0 x1 y1 v)
           (optimize (speed 3) (safety 0)))
  (let ((a (+ (* y0 stride) x0)) (n (- x1 x0)))
    (declare (type fixnum a n))
    (loop for yy fixnum from y0 below y1
          do (loop for i fixnum from a below (+ a n) do (setf (aref p i) v))
             (setf a (+ a stride)))))

(defun %narrow-plane (p stride x0 y0 x1 y1 v)
  "%NARROW-RECT for a plane of bytes."
  (declare (type (simple-array (unsigned-byte 8) (*)) p) (type fixnum stride x0 y0 x1 y1 v)
           (optimize (speed 3) (safety 0)))
  (let ((a (+ (* y0 stride) x0)) (n (- x1 x0)))
    (declare (type fixnum a n))
    (loop for yy fixnum from y0 below y1
          do (loop for i fixnum from a below (+ a n) do (setf (aref p i) v))
             (setf a (+ a stride)))))

(defun %narrow-copy (dp dstride dx dy sp sstride sx sy w h)
  "W x H of the 32-bit pixels SP at (SX,SY) to DP at (DX,DY), two arrays, both boxes inside them."
  (declare (type (simple-array (unsigned-byte 32) (*)) dp sp) (type fixnum dstride dx dy sstride sx sy w h)
           (optimize (speed 3) (safety 0)))
  (let ((d (+ (* dy dstride) dx)) (s (+ (* sy sstride) sx)))
    (declare (type fixnum d s))
    (dotimes (k h)
      (dotimes (i w) (setf (aref dp (the fixnum (+ d i))) (aref sp (the fixnum (+ s i)))))
      (setf d (+ d dstride) s (+ s sstride)))))

(defun fb-rect (fb x y w h color)
  "Filled rectangle at (X,Y), W x H, in COLOR (clipped to the fb and any clip box).

   One FILL per row, not a pixel loop: this is also the CLIPPED path of FB-FILL, so a
   compositor clearing a damage box before redrawing it lands here, and the pixel loop
   made that ~35x dearer than the unclipped whole-array FILL it stands in for —
   measured 3.71 ms against 0.11 ms to cover a 900x620 box.  A narrow one is stored by hand (+NARROW+)."
  (let* ((fw (fb-width fb)) (fh (fb-height fb)) (clip (fb-clip fb))
         (x0 (max 0 x (if clip (first clip) 0)))  (y0 (max 0 y (if clip (second clip) 0)))
         (x1 (min fw (+ x w) (if clip (third clip) fw))) (y1 (min fh (+ y h) (if clip (fourth clip) fh)))
         (px (fb-pixels fb)) (c (logand color #xffffff)))
    (when (< x0 x1)
      (if (eq (fb-format fb) :i420)
          ;; luma exactly; chroma over every 2x2 block the rectangle touches
          (let ((yp (fb-y fb)) (up (fb-u fb)) (vp (fb-v fb)) (cw (fb-chroma-width fb))
                (yc (%rgb-y c)) (uc (%rgb-u c)) (vc (%rgb-v c))
                (cx0 (ash x0 -1)) (cx1 (ash (1+ x1) -1)))
            (if (<= (- x1 x0) +narrow+)
                (let ((cy0 (ash y0 -1)) (cy1 (ash (1+ y1) -1)))
                  (when (< y0 y1)
                    (%narrow-plane yp fw x0 y0 x1 y1 yc)
                    (%narrow-plane up cw cx0 cy0 cx1 cy1 uc)
                    (%narrow-plane vp cw cx0 cy0 cx1 cy1 vc)))
                (progn
                  (loop for yy from y0 below y1
                        for row = (* yy fw)
                        do (fill yp yc :start (+ row x0) :end (+ row x1)))
                  (loop for cy from (ash y0 -1) below (ash (1+ y1) -1)
                        for row = (* cy cw)
                        do (fill up uc :start (+ row cx0) :end (+ row cx1))
                           (fill vp vc :start (+ row cx0) :end (+ row cx1))))))
          (if (<= (- x1 x0) +narrow+)
              (%narrow-rect px fw x0 y0 x1 y1 c)
              (loop for yy from y0 below y1
                    for row = (* yy fw)
                    do (fill px c :start (+ row x0) :end (+ row x1)))))))
  (fb-touch fb)
  fb)

(defun %tint-rows (px stride x0 y0 x1 y1 color a keep)
  "FB-TINT's pixels, X8R8G8B8.  A channel at a time: red and blue in one product are 32 bits, a bignum a pixel where
   a fixnum has 30 (a window's shadow was most of each step of its drag on a PowerBook G4)."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (type fixnum stride x0 y0 x1 y1 color keep)
           (type (integer 0 256) a) (optimize (speed 3) (safety 0)))
  (let* ((ia (- 256 a)) (r (* (ldb (byte 8 16) color) a)) (g (* (ldb (byte 8 8) color) a)) (b (* (ldb (byte 8 0) color) a))
         (o (+ (* y0 stride) x0)) (n (- x1 x0)))
    (declare (type (integer 0 256) ia) (type (unsigned-byte 16) r g b) (type fixnum o n))
    (loop for yy fixnum from y0 below y1
          do (loop for i fixnum from o below (+ o n)
                   do (let ((p (logand (aref px i) #xffffff)))
                        (declare (type (unsigned-byte 24) p))
                        (unless (= p keep)
                          (setf (aref px i)
                                (logior (ash (ash (the fixnum (+ (the fixnum (* (ldb (byte 8 16) p) ia)) r)) -8) 16)
                                        (logand #xff00 (the fixnum (+ (the fixnum (* (ldb (byte 8 8) p) ia)) g)))
                                        (ash (the fixnum (+ (the fixnum (* (ldb (byte 8 0) p) ia)) b)) -8))))))
             (setf o (+ o stride)))))

(defun fb-tint (fb x y w h color a &optional keep)
  "COLOR over the rectangle (X,Y), W x H, of FB at opacity A in 256ths (clipped to the fb and any clip box), in either
   format: a screen dimmed, a selection's veil.  Blended in the pixels' own values, not in light, which is what a dim
   wants and three times as quick.  Pixels that are KEEP (X8R8G8B8, a video plane's key) stay."
  (declare (type fixnum x y w h color a))
  (let* ((fw (fb-width fb)) (fh (fb-height fb)) (clip (fb-clip fb))
         (x0 (max 0 x (if clip (first clip) 0)))  (y0 (max 0 y (if clip (second clip) 0)))
         (x1 (min fw (+ x w) (if clip (third clip) fw))) (y1 (min fh (+ y h) (if clip (fourth clip) fh)))
         (a (max 0 (min 256 a))) (ia (- 256 a)))
    (declare (type fixnum fw fh x0 y0 x1 y1 a ia))
    (when (and (< x0 x1) (< y0 y1))
      (if (eq (fb-format fb) :i420)
          (flet ((plane (p stride v x0 y0 x1 y1)
                   (declare (type (simple-array (unsigned-byte 8) (*)) p) (type fixnum stride v x0 y0 x1 y1))
                   (let ((add (* v a)))
                     (declare (type fixnum add))
                     (loop for yy fixnum from y0 below y1
                           do (loop for i fixnum from (+ (* yy stride) x0) below (+ (* yy stride) x1)
                                    do (setf (aref p i) (ash (+ (* (aref p i) ia) add) -8)))))))
            (let ((cw (fb-chroma-width fb)) (cx0 (ash x0 -1)) (cy0 (ash y0 -1)) (cx1 (ash (1+ x1) -1)) (cy1 (ash (1+ y1) -1)))
              (plane (fb-y fb) fw (%rgb-y color) x0 y0 x1 y1)
              (plane (fb-u fb) cw (%rgb-u color) cx0 cy0 cx1 cy1)
              (plane (fb-v fb) cw (%rgb-v color) cx0 cy0 cx1 cy1)))
          (%tint-rows (fb-pixels fb) fw x0 y0 x1 y1 (logand color #xffffff) a
                      (if keep (logand keep #xffffff) -1)))
      (fb-touch fb))
    fb))

(defun fb-move-rect (fb sx sy dx dy w h)
  "Translate the W x H block of FB's OWN pixels at (SX,SY) to (DX,DY) — in RAM, exactly
   what RFB's CopyRect does on the wire.  Ignores the clip box (the caller decides what
   may move, and a half-moved block is not a thing); a block that would read or write
   outside FB is refused whole rather than trimmed, so callers clip first.

   A compositor that knows a window merely SCROLLED can move the pixels the screen
   already holds instead of blitting the window again, and then redraw only the strip
   the move exposed.  Rows are copied in the order that keeps an overlapping move from
   eating its own source: downwards moves bottom-up, upwards moves top-down.  A purely
   HORIZONTAL move has one row as both source and destination, so it goes through a
   scratch row rather than trusting REPLACE's same-sequence overlap rule."
  (declare (optimize (speed 3) (safety 0))
           (fixnum sx sy dx dy w h))
  (when (eq (fb-format fb) :i420)
    (return-from fb-move-rect (%fb-move-rect-i420 fb sx sy dx dy w h)))
  (let* ((px (fb-pixels fb)) (fw (fb-width fb)) (fh (fb-height fb)))
    (declare (type (simple-array (unsigned-byte 32) (*)) px) (fixnum fw fh))
    (when (and (plusp w) (plusp h)
               (<= 0 sx) (<= 0 sy) (<= (+ sx w) fw) (<= (+ sy h) fh)
               (<= 0 dx) (<= 0 dy) (<= (+ dx w) fw) (<= (+ dy h) fh)
               (or (/= sx dx) (/= sy dy)))
      (flet ((row (k)                                  ; move row K of the block
               (declare (fixnum k))
               (let ((s (+ (* (+ sy k) fw) sx)) (d (+ (* (+ dy k) fw) dx)))
                 (declare (fixnum s d))
                 (replace px px :start1 d :end1 (+ d w) :start2 s :end2 (+ s w)))))
        (cond
          ((= sy dy)                                   ; same rows: stage through a scratch row
           (let ((tmp (make-array w :element-type '(unsigned-byte 32))))
             (dotimes (k h)
               (let ((s (+ (* (+ sy k) fw) sx)) (d (+ (* (+ dy k) fw) dx)))
                 (replace tmp px :start2 s :end2 (+ s w))
                 (replace px tmp :start1 d :end1 (+ d w))))))
          ((> dy sy) (loop for k fixnum from (1- h) downto 0 do (row k)))
          (t         (loop for k fixnum from 0 below h do (row k)))))
      (fb-touch fb)))
  fb)

(defun %move-plane (p stride sx sy dx dy w h)
  "FB-MOVE-RECT's row moves on one byte plane P of row length STRIDE (already checked)."
  (flet ((row (k)
           (let ((s (+ (* (+ sy k) stride) sx)) (d (+ (* (+ dy k) stride) dx)))
             (replace p p :start1 d :end1 (+ d w) :start2 s :end2 (+ s w)))))
    (cond
      ((= sy dy)
       (let ((tmp (make-array w :element-type '(unsigned-byte 8))))
         (dotimes (k h)
           (let ((s (+ (* (+ sy k) stride) sx)) (d (+ (* (+ dy k) stride) dx)))
             (replace tmp p :start2 s :end2 (+ s w))
             (replace p tmp :start1 d :end1 (+ d w))))))
      ((> dy sy) (loop for k from (1- h) downto 0 do (row k)))
      (t         (loop for k from 0 below h do (row k))))))

(defun %fb-move-rect-i420 (fb sx sy dx dy w h)
  "FB-MOVE-RECT for :I420: the luma block exactly, the chroma blocks covering it moved by
   the move halved -- exact for an even move, half a pixel of chroma off for an odd one."
  (let ((fw (fb-width fb)) (fh (fb-height fb)))
    (when (and (plusp w) (plusp h)
               (<= 0 sx) (<= 0 sy) (<= (+ sx w) fw) (<= (+ sy h) fh)
               (<= 0 dx) (<= 0 dy) (<= (+ dx w) fw) (<= (+ dy h) fh)
               (or (/= sx dx) (/= sy dy)))
      (%move-plane (fb-y fb) fw sx sy dx dy w h)
      (let* ((cw (fb-chroma-width fb)) (ch (fb-chroma-height fb))
             (csx (ash sx -1)) (csy (ash sy -1)) (cdx (ash dx -1)) (cdy (ash dy -1))
             (cww (min (- (ash (1+ (+ sx w)) -1) csx) (- cw csx) (- cw cdx)))
             (chh (min (- (ash (1+ (+ sy h)) -1) csy) (- ch csy) (- ch cdy))))
        (when (and (plusp cww) (plusp chh) (or (/= csx cdx) (/= csy cdy)))
          (%move-plane (fb-u fb) cw csx csy cdx cdy cww chh)
          (%move-plane (fb-v fb) cw csx csy cdx cdy cww chh)))
      (fb-touch fb)))
  fb)

(defun fb-blit-clipped (dst src dx dy)
  "SRC into DST at (DX,DY), clipped to DST and its clip box, a row at a time, in either
   format (both the same; two different ones a pixel at a time).  The desk's window blit.  In :I420 a window at an odd position
   has its chroma placed half a pixel off -- invisible at 4:2:0's chroma resolution."
  (let* ((sw (fb-width src)) (sh (fb-height src))
         (clip (fb-clip dst)) (tw (fb-width dst)) (th (fb-height dst))
         (x0 (max 0 dx (if clip (first clip) 0))) (x1 (min tw (+ dx sw) (if clip (third clip) tw)))
         (y0 (max 0 dy (if clip (second clip) 0))) (y1 (min th (+ dy sh) (if clip (fourth clip) th))))
    (when (and (< x0 x1) (< y0 y1))
      (cond
        ((and (eq (fb-format dst) :i420) (eq (fb-format src) :xrgb))
         (fb-xrgb-rect-i420 dst src dx dy x0 y0 x1 y1))
        ((and (eq (fb-format dst) :xrgb) (eq (fb-format src) :i420))
         ;; a Y'CbCr surface (video, a camera) on an X8R8G8B8 desk: each row converted into place
         (let ((dp (fb-pixels dst)))
           (loop for ty from y0 below y1
                 do (fb-i420-row-xrgb src (- ty dy) (- x0 dx) (- x1 x0) dp 1 (+ (* ty tw) x0)))))
        ((not (eq (fb-format dst) (fb-format src)))      ; mixed: converted a pixel at a time
         (loop for ty from y0 below y1
               do (loop for tx from x0 below x1
                        do (fb-put dst tx ty (fb-get src (- tx dx) (- ty dy))))))
        ((eq (fb-format dst) :i420)
          (let ((sp (fb-y src)) (dp (fb-y dst))
                (scw (fb-chroma-width src)) (dcw (fb-chroma-width dst))
                (sch (fb-chroma-height src)))
            (loop for ty from y0 below y1
                  do (replace dp sp :start1 (+ (* ty tw) x0) :end1 (+ (* ty tw) x1)
                                    :start2 (+ (* (- ty dy) sw) (- x0 dx))))
            (let ((cx0 (ash x0 -1)) (cx1 (ash (1+ x1) -1)) (cdx (ash dx -1)) (cdy (ash dy -1)))
              (loop for cy from (ash y0 -1) below (ash (1+ y1) -1)
                    for scy = (- cy cdy)
                    when (< -1 scy sch)
                      do (let ((a (max cx0 cdx)) (b (min cx1 (+ cdx scw))))
                           (when (< a b)
                             (replace (fb-u dst) (fb-u src) :start1 (+ (* cy dcw) a) :end1 (+ (* cy dcw) b)
                                                            :start2 (+ (* scy scw) (- a cdx)))
                             (replace (fb-v dst) (fb-v src) :start1 (+ (* cy dcw) a) :end1 (+ (* cy dcw) b)
                                                            :start2 (+ (* scy scw) (- a cdx)))))))))
        (t
          (let ((sp (fb-pixels src)) (dp (fb-pixels dst)))
            (loop for ty from y0 below y1
                  do (replace dp sp :start1 (+ (* ty tw) x0) :end1 (+ (* ty tw) x1)
                                    :start2 (+ (* (- ty dy) sw) (- x0 dx))))))))
    (fb-touch dst)
    dst))

(defun fb-blit-yuv (fb x y w h ys us vs sw sh ystride cstride)
  "A 4:2:0 picture -- planes YS, US, VS of an SW x SH image, rows YSTRIDE and CSTRIDE apart --
   scaled nearest-neighbour into the W x H rectangle at (X,Y) of :I420 framebuffer FB,
   clipped.  The video path: a decoded frame goes in plane by plane, never through RGB.  An
   :XRGB FB (a picture shown in an X8R8G8B8 window: a file browser's preview) is converted."
  (declare (type (simple-array (unsigned-byte 8) (*)) ys us vs)
           (type fixnum x y w h sw sh ystride cstride))
  (unless (eq (fb-format fb) :i420)
    (let* ((fw (fb-width fb)) (fh (fb-height fb)) (px (fb-pixels fb))
           (x0 (max 0 x)) (x1 (min fw (+ x w))) (y0 (max 0 y)) (y1 (min fh (+ y h))))
      (declare (type (simple-array (unsigned-byte 32) (*)) px) (type fixnum fw fh x0 x1 y0 y1))
      (loop for ty from y0 below y1
            do (let* ((sy (min (1- sh) (floor (* (- ty y) sh) h)))
                      (yrow (* sy ystride)) (crow (* (ash sy -1) cstride)))
                 (loop for tx from x0 below x1
                       do (let ((sx (min (1- sw) (floor (* (- tx x) sw) w))))
                            (setf (aref px (+ (* ty fw) tx))
                                  (%ycc-rgb (aref ys (+ yrow sx)) (aref us (+ crow (ash sx -1)))
                                            (aref vs (+ crow (ash sx -1))))))))))
    (fb-touch fb)
    (return-from fb-blit-yuv fb))
  (let* ((fw (fb-width fb)) (fh (fb-height fb)) (yp (fb-y fb)) (up (fb-u fb)) (vp (fb-v fb))
         (cw (fb-chroma-width fb))
         (x0 (max 0 x)) (x1 (min fw (+ x w))) (y0 (max 0 y)) (y1 (min fh (+ y h))))
    (declare (type (simple-array (unsigned-byte 8) (*)) yp up vp) (type fixnum fw fh cw x0 x1 y0 y1))
    (when (and (< x0 x1) (< y0 y1))
      ;; Column maps once per call, not a FLOOR per pixel: the chroma loop's per-pixel FLOOR was
      ;; a third of this function on the board.  At 1:1 across (the usual case: a frame shown at
      ;; its own width) a row is one REPLACE, which is a bulk copy.
      (let* ((n (- x1 x0)) (cx0 (ash x0 -1)) (cn (- (ash (1+ x1) -1) cx0))
             (one (and (= w sw) (evenp x)))   ; even X: chroma columns line up too
             (xm (unless one (make-array n :element-type 'fixnum)))
             (cxm (unless one (make-array cn :element-type 'fixnum))))
        (declare (type fixnum n cx0 cn))
        (unless one
          (dotimes (i n)
            (setf (aref xm i) (min (1- sw) (floor (* (- (+ x0 i) x) sw) w))))
          (dotimes (i cn)
            (setf (aref cxm i) (ash (max 0 (min (1- sw) (floor (* (- (* 2 (+ cx0 i)) x) sw) w))) -1))))
        ;; MAGNIFIED, a source row lands on several screen rows: the first is built, the rest
        ;; copy it (the video window at 2x: half the rows are a bulk copy)
        (let ((last -1) (built 0))
          (declare (type fixnum last built))
          (loop for ty of-type fixnum from y0 below y1
                do (let* ((sy (min (1- sh) (floor (* (- ty y) sh) h)))
                          (srow (* ystride sy))
                          (drow (* ty fw)))
                     (declare (type fixnum sy srow drow))
                     (cond (one
                            (replace yp ys :start1 (+ drow x0) :end1 (+ drow x1) :start2 (+ srow (- x0 x))))
                           ((= sy last)
                            (replace yp yp :start1 (+ drow x0) :end1 (+ drow x1) :start2 built))
                           (t
                            (locally (declare (optimize (speed 3) (safety 0)) (type (simple-array fixnum (*)) xm))
                              (dotimes (i n)
                                (setf (aref yp (+ drow x0 i)) (aref ys (+ srow (aref xm i))))))
                            (setq last sy built (+ drow x0)))))))
        (let ((last -1) (built 0))
          (declare (type fixnum last built))
          (loop for cy of-type fixnum from (ash y0 -1) below (ash (1+ y1) -1)
                do (let* ((sy (ash (max 0 (min (1- sh) (floor (* (- (* 2 cy) y) sh) h))) -1))
                          (srow (* cstride sy))
                          (drow (+ (* cy cw) cx0)))
                     (declare (type fixnum sy srow drow))
                     (cond (one
                            (let ((s0 (+ srow (- cx0 (ash x -1)))))
                              (replace up us :start1 drow :end1 (+ drow cn) :start2 s0)
                              (replace vp vs :start1 drow :end1 (+ drow cn) :start2 s0)))
                           ((= sy last)
                            (replace up up :start1 drow :end1 (+ drow cn) :start2 built)
                            (replace vp vp :start1 drow :end1 (+ drow cn) :start2 built))
                           (t
                            (locally (declare (optimize (speed 3) (safety 0)) (type (simple-array fixnum (*)) cxm))
                              (dotimes (i cn)
                                (let ((sx (+ srow (aref cxm i))))
                                  (setf (aref up (+ drow i)) (aref us sx)
                                        (aref vp (+ drow i)) (aref vs sx)))))
                            (setq last sy built drow))))))))
    (fb-touch fb)
    fb))

;;; ---- a Y'CbCr framebuffer on an X8R8G8B8 screen ------------------------------
;;; A desk made :I420 (decoded video, a camera and a video encoder all speak Y'CbCr) on a
;;; screen that scans out X8R8G8B8 only -- a PC's GOP framebuffer -- is converted once, where
;;; it is shown, and only what changed: a row at a time into a scratch row the platform copies
;;; to the screen.  The same BT.601 limited-range matrix as %YCC-RGB, exactly.

;;; ---- a hardware video plane ----------------------------------------------------------------------
;;; Where the display has a plane of its own for video (the T420's sprite: Y'CbCr, scaled by the
;;; hardware, keyed to a colour of the planes under it), a film need not pass through the desk's
;;; pixels at all.  The player offers each frame to *VIDEO-PLANE-HOOK*; when it takes it, the
;;; picture's place in the player's framebuffer is painted the plane's KEY (once, while it stays
;;; there: FB-VIDEO says where) and not repainted per frame, so no window is dirty for a new frame.
;;; Whoever copies that framebuffer into another carries FB-VIDEO along (offset), and the window
;;; manager, drawing a window whose framebuffer has one, tells *VIDEO-PLANE-PLACE-HOOK* where it
;;; landed on the screen.  Windows over it hide it by covering the key; nothing else is needed.

(defvar *video-plane-hook* nil
  "NIL, or (lambda (y u v fw fh ystride cstride w h)) offered each I420 frame (FW x FH, planes Y U V
   with those strides) to be shown W x H: the KEY colour (X8R8G8B8) to paint where it goes when
   the plane took it, else NIL and the player draws the frame itself.")

(defvar *video-plane-place-hook* nil
  "NIL, or (lambda (screen-fb x y w h clip key)) told where on SCREEN-FB a framebuffer's FB-VIDEO
   was drawn: the picture at X Y, W x H, of which CLIP (X Y W H) is the window's part, all in
   SCREEN-FB's pixels, and KEY as SCREEN-FB holds it there (FB-GET-KEYED).")

(defun fb-video-keyed-p (fb x y w h key)
  "Whether FB already shows the plane at X Y W H with KEY: FB-VIDEO says so, and the pixels there
   are still the key (a menu or a mat drawn over the place since would have changed them)."
  (let ((v (fb-video fb)))
    (and v (= (first v) x) (= (second v) y) (= (third v) w) (= (fourth v) h) (eql (fifth v) key)
         ;; a 17 x 17 grid over it, edges included: what covers a part of it worth seeing is seen.
         ;; Only over the part inside FB: a place running past FB's edge (a picture taller than
         ;; its window) has nothing there to read, and would never be found keyed -- the key
         ;; painted again, and the whole place damaged, every frame
         (let* ((k (fb-get-keyed fb key))
                (x0 (max x 0)) (y0 (max y 0))
                (cw (- (min (+ x w) (fb-width fb)) x0)) (ch (- (min (+ y h) (fb-height fb)) y0)))
           (or (<= cw 0) (<= ch 0)
               (loop for j from 0 to 16
                     always (let ((py (+ y0 (floor (* j (1- ch)) 16))))
                              (loop for i from 0 to 16
                                    always (eql (fb-get fb (+ x0 (floor (* i (1- cw)) 16)) py) k)))))))))

(defvar *keyed-i420* (cons nil nil) "(KEY . what an :I420 framebuffer reads back for it).")

(defun fb-get-keyed (fb key)
  "What FB-GET reads back where KEY was painted with FB-RECT (on whole 2 x 2 blocks): KEY itself in
   X8R8G8B8, its round trip through Y'CbCr in an :I420 framebuffer."
  (if (eq (fb-format fb) :i420)
      (let ((c *keyed-i420*))
        (if (eql (car c) key)
            (cdr c)
            (let ((k (fb-get (make-framebuffer 2 2 key :i420) 0 0)))
              (setq *keyed-i420* (cons key k))
              k)))
      key))

(defun fb-show-video (fb x y w h key)
  "Paint FB's X Y W H with KEY for the plane, unless it shows it there already; record it in
   FB-VIDEO.  True when pixels changed."
  (unless (fb-video-keyed-p fb x y w h key)
    (fb-rect fb x y w h key)
    (setf (fb-video fb) (list x y w h key))
    t))

(defvar *i420-row-xrgb-hook* nil
  "A platform's faster FB-I420-ROW-XRGB, or NIL: called with the same arguments, answering true
   when it did the row (an x64 desk's SSE2 routine).  Every :I420 surface shown on an X8R8G8B8
   desk or screen goes through FB-I420-ROW-XRGB, so this is the one place a platform speeds up.")

(defun fb-i420-row-xrgb (fb y x0 n out &optional (k 1) (start 0))
  "Pixels X0 .. X0+N-1 of row Y of :I420 framebuffer FB as X8R8G8B8 words into OUT from
   index START, each K times across (a screen K times the desk's density).  OUT, which must
   hold START + N*K words."
  (declare (type fixnum y x0 n k start) (type (simple-array (unsigned-byte 32) (*)) out))
  (let ((hook *i420-row-xrgb-hook*))
    (when (and hook (funcall hook fb y x0 n out k start))
      (return-from fb-i420-row-xrgb out)))
  (let* ((w (fb-width fb)) (yp (fb-y fb)) (up (fb-u fb)) (vp (fb-v fb))
         (crow (* (ash y -1) (fb-chroma-width fb))) (yrow (* y w)) (o start))
    (declare (type fixnum w crow yrow o) (type (simple-array (unsigned-byte 8) (*)) yp up vp))
    (dotimes (i n out)
      (let* ((x (+ x0 i)) (ci (+ crow (ash x -1)))
             (c (* 298 (- (aref yp (+ yrow x)) 16)))
             (d (- (aref up ci) 128)) (e (- (aref vp ci) 128))
             (r (ash (+ c (* 409 e) 128) -8))
             (g (ash (+ c (* -100 d) (* -208 e) 128) -8))
             (b (ash (+ c (* 516 d) 128) -8))
             (px (logior (ash (max 0 (min 255 r)) 16) (ash (max 0 (min 255 g)) 8) (max 0 (min 255 b)))))
        (declare (type fixnum x ci c d e r g b px))
        (dotimes (j k) (setf (aref out o) px) (incf o))))))

(defun fb-xrgb-view (fb &optional (region :full))
  "FB itself when it is :XRGB; for an :I420 FB, an :XRGB framebuffer of the same size holding
   its pixels, brought up to date inside REGION ((x0 y0 x1 y1), exclusive, or :FULL) -- what
   the RFB encoder diffs and encodes.  Made (and converted whole) on first use and at a new
   size; after that a writer's damage box is all that is converted."
  (if (eq (fb-format fb) :xrgb)
      fb
      (let* ((w (fb-width fb)) (h (fb-height fb)) (v (fb-%xrgb-view fb)))
        (unless (and v (= (fb-width v) w) (= (fb-height v) h))
          (setf v (make-framebuffer w h +black+ :xrgb) (fb-%xrgb-view fb) v region :full))
        (let ((x0 0) (y0 0) (x1 w) (y1 h))
          (when (consp region)
            (setf x0 (max 0 (first region)) y0 (max 0 (second region))
                  x1 (min w (third region)) y1 (min h (fourth region))))
          (when (< x0 x1)
            (loop for y from y0 below y1
                  do (fb-i420-row-xrgb fb y x0 (- x1 x0) (fb-pixels v) 1 (+ (* y w) x0)))))
        (fb-touch v)
        v)))

;;; ---- X8R8G8B8 into Y'CbCr ----------------------------------------------------

(defun fb-xrgb-rect-i420 (dst src dx dy x0 y0 x1 y1)
  "Pixels [X0,X1) x [Y0,Y1) of :I420 framebuffer DST from :XRGB framebuffer SRC placed at
   (DX,DY) in it (the caller clips: every pixel named must be in both).  Luma a pixel at a time;
   each chroma sample the rectangle touches from the mean of its block's pixels inside it.  How
   a program that draws X8R8G8B8 for itself -- a clock with its own anti-aliasing -- shows on a
   Y'CbCr desk, converting only what it changed."
  (declare (type fixnum dx dy x0 y0 x1 y1))
  (let* ((dw (fb-width dst)) (sw (fb-width src)) (cw (fb-chroma-width dst))
         (yp (fb-y dst)) (up (fb-u dst)) (vp (fb-v dst)) (sp (fb-pixels src)))
    (declare (type fixnum dw sw cw)
             (type (simple-array (unsigned-byte 8) (*)) yp up vp)
             (type (simple-array (unsigned-byte 32) (*)) sp))
    (when (and (< x0 x1) (< y0 y1))
      (loop for ty of-type fixnum from y0 below y1
            for srow of-type fixnum = (- (* (- ty dy) sw) dx)
            for drow of-type fixnum = (* ty dw)
            do (loop for tx of-type fixnum from x0 below x1
                     do (setf (aref yp (+ drow tx)) (%rgb-y (aref sp (+ srow tx))))))
      (loop for cy of-type fixnum from (ash y0 -1) below (ash (1+ y1) -1)
            do (loop for cx of-type fixnum from (ash x0 -1) below (ash (1+ x1) -1)
                     do (let ((r 0) (g 0) (b 0) (n 0))
                          (declare (type fixnum r g b n))
                          (loop for ty of-type fixnum from (max y0 (* 2 cy)) below (min y1 (+ 2 (* 2 cy)))
                                do (loop for tx of-type fixnum from (max x0 (* 2 cx)) below (min x1 (+ 2 (* 2 cx)))
                                         do (let ((c (aref sp (+ (* (- ty dy) sw) (- tx dx)))))
                                              (incf r (ldb (byte 8 16) c)) (incf g (ldb (byte 8 8) c))
                                              (incf b (ldb (byte 8 0) c)) (incf n))))
                          (let ((c (logior (ash (floor r n) 16) (ash (floor g n) 8) (floor b n))))
                            (setf (aref up (+ (* cy cw) cx)) (%rgb-u c)
                                  (aref vp (+ (* cy cw) cx)) (%rgb-v c)))))))
    (fb-touch dst)
    dst))

(defun fb-put-rgb8 (fb px pw ph &optional (dx 0) (dy 0))
  "A PW x PH canvas of row-major R,G,B bytes PX (scribe's and gesso's) into FB at (DX,DY),
   clipped to FB, in either format: packed into words in :XRGB; in :I420 luma a pixel at a
   time and each chroma sample the mean of its block's pixels from the canvas."
  (declare (type (simple-array (unsigned-byte 8) (*)) px) (type fixnum pw ph dx dy))
  (let* ((fw (fb-width fb)) (fh (fb-height fb))
         (x0 (max 0 dx)) (x1 (min fw (+ dx pw))) (y0 (max 0 dy)) (y1 (min fh (+ dy ph))))
    (declare (type fixnum fw fh x0 x1 y0 y1))
    (when (and (< x0 x1) (< y0 y1))
      (flet ((at (x y) (* 3 (+ (* (- y dy) pw) (- x dx)))))
        (declare (inline at))
        (if (eq (fb-format fb) :i420)
            (let ((yp (fb-y fb)) (up (fb-u fb)) (vp (fb-v fb)) (cw (fb-chroma-width fb)))
              (declare (type (simple-array (unsigned-byte 8) (*)) yp up vp) (type fixnum cw))
              (loop for y of-type fixnum from y0 below y1
                    do (loop for x of-type fixnum from x0 below x1
                             do (let ((o (at x y)))
                                  (setf (aref yp (+ (* y fw) x))
                                        (+ 16 (ash (+ (* 66 (aref px o)) (* 129 (aref px (+ o 1)))
                                                      (* 25 (aref px (+ o 2))) 128) -8))))))
              (loop for cy of-type fixnum from (ash y0 -1) below (ash (1+ y1) -1)
                    do (loop for cx of-type fixnum from (ash x0 -1) below (ash (1+ x1) -1)
                             do (let ((r 0) (g 0) (b 0) (n 0))
                                  (declare (type fixnum r g b n))
                                  (loop for y of-type fixnum from (max y0 (* 2 cy)) below (min y1 (+ 2 (* 2 cy)))
                                        do (loop for x of-type fixnum from (max x0 (* 2 cx)) below (min x1 (+ 2 (* 2 cx)))
                                                 do (let ((o (at x y)))
                                                      (incf r (aref px o)) (incf g (aref px (+ o 1)))
                                                      (incf b (aref px (+ o 2))) (incf n))))
                                  (let ((c (logior (ash (floor r n) 16) (ash (floor g n) 8) (floor b n))))
                                    (setf (aref up (+ (* cy cw) cx)) (%rgb-u c)
                                          (aref vp (+ (* cy cw) cx)) (%rgb-v c)))))))
            (let ((dp (fb-pixels fb)))
              (declare (type (simple-array (unsigned-byte 32) (*)) dp))
              (loop for y of-type fixnum from y0 below y1
                    do (loop for x of-type fixnum from x0 below x1
                             do (let ((o (at x y)))
                                  (setf (aref dp (+ (* y fw) x))
                                        (logior (ash (aref px o) 16) (ash (aref px (+ o 1)) 8)
                                                (aref px (+ o 2))))))))))))
  (fb-touch fb)
  fb)

;;; ---- magnifying in Y'CbCr ----------------------------------------------------

(defun fb-blit-scaled-clipped (dst src ox oy scale)
  "SRC into DST at (OX,OY) magnified by SCALE (a positive rational), nearest neighbour, clipped
   to DST and its clip box, in any pair of formats.  Destination pixel (OX+i, OY+j) is source
   pixel (floor i*SW/OW, floor j*SH/OH), OW x OH being the magnified size.

   :I420 into :I420 is plane by plane: luma by a column map built once and a row built once per
   source row (the rows that repeat it are copies); each chroma sample the clipped rectangle
   touches takes the chroma of the source pixel under its block's top-left luma pixel (clamped
   into the rectangle).  Mixed formats go a pixel at a time through FB-GET and FB-PUT."
  (let* ((sw (fb-width src)) (sh (fb-height src))
         (dw (fb-width dst)) (dh (fb-height dst))
         (ow (max 1 (round (* sw scale)))) (oh (max 1 (round (* sh scale))))
         (clip (fb-clip dst))
         (x0 (max 0 ox (if clip (first clip) 0))) (x1 (min dw (+ ox ow) (if clip (third clip) dw)))
         (y0 (max 0 oy (if clip (second clip) 0))) (y1 (min dh (+ oy oh) (if clip (fourth clip) dh))))
    (declare (type fixnum sw sh dw dh ow oh x0 x1 y0 y1))
    (when (and (< x0 x1) (< y0 y1) (plusp sw) (plusp sh))
      (flet ((sx-of (tx) (min (1- sw) (floor (* (- tx ox) sw) ow)))
             (sy-of (ty) (min (1- sh) (floor (* (- ty oy) sh) oh))))
        (declare (inline sx-of sy-of))
        (cond
          ((and (eq (fb-format dst) :i420) (eq (fb-format src) :i420))
           (let* ((n (- x1 x0))
                  (cols (make-array n :element-type 'fixnum))
                  (syp (fb-y src)) (dyp (fb-y dst)) (last -1) (built 0))
             (declare (type (simple-array fixnum (*)) cols)
                      (type (simple-array (unsigned-byte 8) (*)) syp dyp)
                      (type fixnum n last built))
             (dotimes (i n) (setf (aref cols i) (sx-of (+ x0 i))))
             (loop for ty of-type fixnum from y0 below y1
                   for sy of-type fixnum = (sy-of ty)
                   for drow of-type fixnum = (* ty dw)
                   do (if (= sy last)
                          (replace dyp dyp :start1 (+ drow x0) :end1 (+ drow x1) :start2 built)
                          (let ((srow (* sy sw)))
                            (declare (type fixnum srow))
                            (dotimes (i n)
                              (setf (aref dyp (+ drow x0 i)) (aref syp (+ srow (aref cols i)))))
                            (setq last sy built (+ drow x0)))))
             (let* ((scw (fb-chroma-width src)) (dcw (fb-chroma-width dst))
                    (sup (fb-u src)) (svp (fb-v src)) (dup (fb-u dst)) (dvp (fb-v dst))
                    (cx0 (ash x0 -1)) (cx1 (ash (1+ x1) -1)) (cn (- cx1 cx0))
                    (ccols (make-array cn :element-type 'fixnum)))
               (declare (type (simple-array (unsigned-byte 8) (*)) sup svp dup dvp)
                        (type (simple-array fixnum (*)) ccols) (type fixnum scw dcw cx0 cx1 cn))
               (dotimes (i cn)
                 (setf (aref ccols i) (ash (sx-of (max x0 (min (1- x1) (* 2 (+ cx0 i))))) -1)))
               (loop for cy of-type fixnum from (ash y0 -1) below (ash (1+ y1) -1)
                     for srow of-type fixnum = (* (ash (sy-of (max y0 (min (1- y1) (* 2 cy)))) -1) scw)
                     for drow of-type fixnum = (+ (* cy dcw) cx0)
                     do (dotimes (i cn)
                          (setf (aref dup (+ drow i)) (aref sup (+ srow (aref ccols i)))
                                (aref dvp (+ drow i)) (aref svp (+ srow (aref ccols i)))))))))
          ((and (eq (fb-format dst) :xrgb) (eq (fb-format src) :i420))
           ;; each source row the rectangle needs converted once into a scratch row, then
           ;; magnified by the column map; a row that repeats the last is a copy
           (let* ((n (- x1 x0)) (sx0 (sx-of x0)) (sn (1+ (- (sx-of (1- x1)) sx0)))
                  (srow (make-array sn :element-type '(unsigned-byte 32)))
                  (dp (fb-pixels dst)) (last -1) (built 0))
             (declare (type fixnum n sx0 sn last built)
                      (type (simple-array (unsigned-byte 32) (*)) srow dp))
             (loop for ty of-type fixnum from y0 below y1
                   for sy of-type fixnum = (sy-of ty)
                   for drow of-type fixnum = (+ (* ty dw) x0)
                   do (if (= sy last)
                          (replace dp dp :start1 drow :end1 (+ drow n) :start2 built)
                          (progn
                            (fb-i420-row-xrgb src sy sx0 sn srow)
                            (dotimes (i n)
                              (setf (aref dp (+ drow i)) (aref srow (- (sx-of (+ x0 i)) sx0))))
                            (setq last sy built drow))))))
          (t
           (loop for ty from y0 below y1
                 do (let ((sy (sy-of ty)))
                      (loop for tx from x0 below x1
                            do (fb-put dst tx ty (fb-get src (sx-of tx) sy)))))))))
    (fb-touch dst)
    dst))

(defun fb-hline (fb x y w color) (fb-rect fb x y w 1 color))
(defun fb-vline (fb x y h color) (fb-rect fb x y 1 h color))

(defun fb-frame (fb x y w h color &optional (thickness 1))
  "Rectangle outline (border only) of THICKNESS pixels."
  (fb-rect fb x y w thickness color)                       ; top
  (fb-rect fb x (+ y (- h thickness)) w thickness color)   ; bottom
  (fb-rect fb x y thickness h color)                       ; left
  (fb-rect fb (+ x (- w thickness)) y thickness h color)   ; right
  fb)

(defun fb-blit (dst src dx dy)
  "Copy the whole framebuffer SRC into DST with its top-left at (DX,DY) (clipped)."
  ;; the same format, no clip box (which FB-PUT ignores and FB-BLIT-CLIPPED keeps): row copies.
  ;; Pixel by pixel was 167 ms for a 1280x560 :XRGB window on the PC desk, row copies 0.3 ms.
  (when (and (eq (fb-format dst) (fb-format src)) (null (fb-clip dst)))
    (return-from fb-blit (fb-blit-clipped dst src dx dy)))
  (dotimes (sy (fb-height src) dst)
    (dotimes (sx (fb-width src))
      (fb-put dst (+ dx sx) (+ dy sy) (fb-get src sx sy)))))

(defun fb-blit-scaled (dst src dx dy scale)
  "Copy SRC into DST at (DX,DY), magnified by SCALE (a positive rational).

   FOR CONTENT THAT DOES NOT KNOW ABOUT DENSITY, which is nearly all of it.  An application
   drawing at a fixed number of pixels per character is drawing for one density, and on a
   screen with twice as many pixels it comes out half the size — a browser and a file manager
   that are legible on one machine and tiny on another, with nothing wrong in either of them.
   Magnifying their output is what every desktop does for such a program, and it is the only
   thing that CAN be done without the program's cooperation.

   NEAREST NEIGHBOUR, deliberately.  At an integer scale it is exact — every source pixel
   becomes a square block and nothing is invented — which is what text drawn as pixels wants;
   interpolating would blur glyph edges that were already sharp.  At a fractional scale it is
   uneven rather than soft, and that is the honest trade for a magnifier whose input is not a
   photograph.

   Written as a walk over the DESTINATION so every destination pixel is written exactly once:
   walking the source and painting blocks writes the overlaps repeatedly and leaves seams
   wherever the block size lands between pixels.

   THE REFERENCE VERSION, NOT THE ONE THE COMPOSITOR USES.  This goes through FB-GET and
   FB-PUT, which is a bounds check, a multiply and a generation bump per pixel: 68 ms for one
   1000x640 window magnified to 2x, against 0.7 ms for the row-wise CLIM-GLASS::BLIT-FB-SCALED
   that the WM actually calls.  Correct and obvious and a hundred times slower, which is the
   right trade for a primitive that exists to say what the operation IS — and the wrong one
   for a compositor, where it cost more than the frame budget and the desktop crawled."
  (cond
    ((= scale 1) (fb-blit dst src dx dy))
    ((and (integerp scale) (> scale 1) (eq (fb-format dst) :xrgb) (eq (fb-format src) :xrgb))
     (%fb-blit-scaled-int dst src dx dy scale))
    ((and (eq (fb-format dst) :i420) (eq (fb-format src) :i420) (null (fb-clip dst)))
     (fb-blit-scaled-clipped dst src dx dy scale))
    (t
      (let* ((sw (fb-width src)) (sh (fb-height src))
             (dw (round (* sw scale))) (dh (round (* sh scale))))
        (dotimes (y dh dst)
          (let ((sy (min (1- sh) (floor (* y sh) dh))))
            (dotimes (x dw)
              (fb-put dst (+ dx x) (+ dy y)
                      (fb-get src (min (1- sw) (floor (* x sw) dw)) sy)))))))))

(defun fb-blit-scaled-region (dst src k x y w h)
  "The rectangle (X,Y,W,H) of SRC into DST at (X*K, Y*K), magnified by the whole number K: the
   same pixels FB-BLIT-SCALED would put there, for a host that knows what changed and need not
   magnify the rest.  Clipped to both framebuffers."
  (when (and (eq (fb-format dst) :i420) (eq (fb-format src) :i420))
    ;; the rectangle as a clip box on DST, and the whole of SRC magnified under it
    (with-fb-clip (dst (* x k) (* y k) (* w k) (* h k))
      (fb-blit-scaled-clipped dst src 0 0 k))
    (return-from fb-blit-scaled-region dst))
  (unless (and (eq (fb-format dst) :xrgb) (eq (fb-format src) :xrgb))
    (dotimes (j (* h k))
      (dotimes (i (* w k))
        (fb-put dst (+ (* x k) i) (+ (* y k) j)
                (fb-get src (+ x (floor i k)) (+ y (floor j k))))))
    (return-from fb-blit-scaled-region dst))
  (let* ((sw (fb-width src)) (sh (fb-height src))
         (tw (fb-width dst)) (th (fb-height dst))
         (sp (fb-pixels src)) (dp (fb-pixels dst))
         (x (max 0 x)) (y (max 0 y))
         (xe (min sw (+ x w))) (ye (min sh (+ y h)))
         (dx0 (* x k)) (dx1 (min tw (* xe k))))
    (declare (type (simple-array (unsigned-byte 32) (*)) sp dp)
             (type fixnum sw sh tw th x y xe ye dx0 dx1 k))
    (when (and (< x xe) (< dx0 dx1))
      (loop for sy of-type fixnum from y below ye
            do (let ((srow (* sy sw)) (built -1))
                 (declare (type fixnum srow built))
                 (dotimes (j k)
                   (let ((ty (+ (* sy k) j)))
                     (declare (type fixnum ty))
                     (when (< ty th)
                       (let ((drow (* ty tw)))
                         (declare (type fixnum drow))
                         (if (>= built 0)
                             (replace dp dp :start1 (+ drow dx0) :end1 (+ drow dx1)
                                            :start2 (+ built dx0))
                             (let ((sx x) (tx dx0))
                               (declare (type fixnum sx tx))
                               (loop while (< tx dx1)
                                     do (let ((v (logand (aref sp (+ srow sx)) #xffffff)) (n 0))
                                          (declare (type fixnum n))
                                          (loop while (and (< n k) (< tx dx1))
                                                do (setf (aref dp (+ drow tx)) v)
                                                   (incf tx) (incf n))
                                          (incf sx)))
                               (setf built drow)))))))))
      (fb-touch dst))
    dst))

(defun %fb-blit-scaled-int (dst src dx dy k)
  "FB-BLIT-SCALED at a whole-number K > 1, a row at a time: the same pixels as the general
   path (destination pixel (dx+x, dy+y) is source (floor x/k, floor y/k), clipped to DST), but
   each magnified row is built once and copied to the K-1 rows below it, with no call per
   pixel.  A phone shows a 512-px window at 2x on every frame -- 1.3 million FB-PUTs, 131 ms
   on modus; this is the copy alone."
  (let* ((sw (fb-width src)) (sh (fb-height src))
         (tw (fb-width dst)) (th (fb-height dst))
         (sp (fb-pixels src)) (dp (fb-pixels dst))
         (x0 (max 0 dx)) (x1 (min tw (+ dx (* sw k)))))
    (declare (type (simple-array (unsigned-byte 32) (*)) sp dp)
             (type fixnum sw sh tw th x0 x1 k dx dy))
    (when (< x0 x1)
      (dotimes (sy sh)
        (let ((srow (* sy sw)) (built -1))
          (declare (type fixnum srow built))
          (dotimes (j k)
            (let ((ty (+ dy (* sy k) j)))
              (declare (type fixnum ty))
              (when (and (>= ty 0) (< ty th))
                (let ((drow (* ty tw)))
                  (declare (type fixnum drow))
                  (if (>= built 0)
                      (replace dp dp :start1 (+ drow x0) :end1 (+ drow x1) :start2 (+ built x0))
                      (let* ((off (- x0 dx)) (sx (floor off k)) (ph (- off (* sx k))) (tx x0))
                        (declare (type fixnum off sx ph tx))
                        (loop while (< tx x1)
                              do (let ((v (logand (aref sp (+ srow sx)) #xffffff)))
                                   (loop while (and (< ph k) (< tx x1))
                                         do (setf (aref dp (+ drow tx)) v)
                                            (incf tx) (incf ph))
                                   (setq ph 0)
                                   (incf sx)))
                        (setq built drow)))))))))
      (fb-touch dst))
    dst))

;;; ---- what a window keeps ------------------------------------------------------------------------
;;; An application whose window should come back as it was, when the desk starts again, gives KEEP-WITH a
;;; function, while its window is being opened (in its MAKE-FN), and begins from KEPT: what that function
;;; answered the last time, or NIL.  It answers data that READ reads back: lists, strings, numbers, keywords.
;;; glass.wm binds the two and asks (WM-WINDOWS-KEPT); anywhere else neither does anything.

(defvar *kept* nil "While a window is opened: what its application kept, or NIL.")
(defvar *keep-fn* nil "While a window is opened: set by KEEP-WITH.")

(defun kept (&optional kind)
  "What the application whose window is being opened kept, or NIL.  With KIND: only if it is a list that begins with
   KIND, and then the rest of it."
  (cond ((null kind) *kept*)
        ((and (consp *kept*) (eq (first *kept*) kind)) (rest *kept*))))

(defun keep-with (function)
  "FUNCTION, of no arguments, answers what KEPT will say when this window is opened again."
  (setf *keep-fn* function))
