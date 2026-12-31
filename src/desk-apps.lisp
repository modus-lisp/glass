;;;; desk-apps.lisp — the desk's own applications: Clock, Notes, Paint, and Media from warp
;;;; (with internet radio under it: media-radio.lisp).
;;;;
;;;; Each is a desk application (DESK-REGISTER-APP's MAKE-FN: called with the window's content
;;;; framebuffer, returning ON-KEY ON-POINTER DIRTY-P [COPY-P CLOSE-FN RESIZE-FN TEXT-P
;;;; SELECTION-FN DRAG-P]) and a
;;;; GLOBAL FUNCTION, so SERVE-DESK and SERVE-WM can hand it to their compositor thread by name.
;;;; RESIZE-FN (w h) resizes the content -- the app FB-RESIZEs its own framebuffer -- and is what
;;;; gives a window the window manager's resize corner; the desk ignores it.  DRAG-P (x y) says
;;;; whether a drag starting there is the app's: glass.wm's rack scrolls with one that is not, and
;;;; asks before the press reaches the app; without it every drag is the app's.  Clock and Notes
;;;; came from kiln's phone desk (kiln-android boot/app.lisp), unchanged but for the names
;;;; and the Clock's second line.

(in-package #:glass.desk)

(export '(clock-app notes-app paint-app media-app *media-root* *media-mixer* *standard-apps*
          call-with-media-thread draw-dial))

(defun %desk-paper () (glass:look :paper))
(setf *station-clock-bg* '%desk-paper)          ; what is around the railway's dial is the window's

;; A DIAL WITH NO NUMBERS, for an app and for whoever wants a time shown: station-clock.lisp's bars and discs
;; (integers, anti-aliased), in the desk's ink.  Lengths are 81sts of the radius, in 1/16 pixels.
(defun draw-dial (fb hour minute)
  "HOUR and MINUTE on a round dial in the middle of FB, an X8R8G8B8 framebuffer, all of which it fills."
  (let* ((w (glass:fb-width fb)) (h (glass:fb-height fb)) (cx (* 8 w)) (cy (* 8 h)) (scratch (make-sc-scratch))
         (rr (floor (* 64 (min w h)) 10)) (ink (glass:look :ink)))
    (glass:fb-fill fb (glass:look :paper))
    (labels ((of (k) (max 16 (floor (* rr k) 81)))
             (bar (sn cs from to w-in w-out color) (%sc-bar fb cx cy sn cs from to w-in w-out color scratch))
             (hand (num den len wide)
               (multiple-value-bind (sn cs) (%sc-dir num den)
                 (bar sn cs (- (of 14)) (- (of len) (of wide)) (of wide) (of wide) ink)
                 (bar sn cs (- (of len) (of wide) 8) (of len) (of wide) 10 ink))))      ; its point
      (dotimes (i 60)
        (multiple-value-bind (sn cs) (%sc-dir i 60)
          (if (zerop (mod i 5))
              (bar sn cs (of 72) (of 81) (of 2) (of 2) ink)
              (bar sn cs (of 77) (of 81) (of 1) (of 1) (glass:look :dim)))))
      (hand (+ (* 60 (mod hour 12)) minute) 720 46 6)
      (hand minute 60 68 4)
      (%sc-disc fb cx cy (of 5) ink)
      (%sc-disc fb cx cy (of 2) (glass:look :paper)))))

(defun clock-app (out &key zone)
  "Clock: the time on a round dial, drawn once a minute.  ZONE, hours west of Greenwich, or NIL for the Lisp's own.
   (The railway's clock, with its white face and a second hand to watch, is STATION-CLOCK-APP.)"
  (let ((shown nil))
    (values nil nil
            (lambda ()
              (let* ((now (get-universal-time)) (minute (floor now 60)))
                (unless (eql minute shown)
                  (setf shown minute)
                  (multiple-value-bind (s m h) (if zone (decode-universal-time now zone) (decode-universal-time now))
                    (declare (ignore s))
                    (let ((w (glass:fb-width out)) (ht (glass:fb-height out)))
                      (if (eq (glass:fb-format out) :i420)
                          (let ((fb (glass:make-framebuffer w ht 0 :xrgb)))
                            (draw-dial fb h m) (glass:fb-xrgb-rect-i420 out fb 0 0 0 0 w ht))
                          (draw-dial out h m)))
                    (glass:fb-touch out))
                  t)))
            nil nil
            (lambda (w h) (glass:fb-resize out w h (glass:look :paper)) (setf shown nil)))))

(defun %keysym-char (ks)
  "The character an X11 KEYSYM types, or NIL."
  (cond ((= ks #xff0d) #\Newline)
        ((= ks #xff09) #\Space)
        ((<= #x20 ks #xff) (code-char ks))
        ((<= #x1000000 ks #x110ffff) (code-char (- ks #x1000000)))))

(defun %wrap (line width size font)
  "LINE broken into rows no wider than WIDTH at SIZE in FONT: at spaces, and inside a word only
   when the word alone is wider than a row."
  (let ((rows '()) (row ""))
    (flet ((fits (s) (<= (glass:text-width s :size size :font font) width)))
      (dolist (word (let ((acc '()) (start 0))          ; split, keeping each word's trailing space
                      (loop for k from 0 below (length line)
                            when (char= (char line k) #\Space)
                              do (push (subseq line start (1+ k)) acc) (setf start (1+ k)))
                      (push (subseq line start) acc)
                      (nreverse acc)))
        (cond ((fits (concatenate 'string row (string-right-trim " " word)))
               (setf row (concatenate 'string row word)))
              (t
               (when (plusp (length row)) (push row rows))
               (setf row "")
               ;; a word longer than a row: as many characters as fit, then the rest
               (loop for ch across word
                     do (if (fits (concatenate 'string row (string ch)))
                            (setf row (concatenate 'string row (string ch)))
                            (progn (push row rows) (setf row (string ch))))))))
      (push row rows)
      (nreverse rows))))

(defun notes-app (fb)
  "Somewhere to type, laid out like the phone's own notes: 17-point text, the first line
   a bold title, words wrapped whole, a thin warm caret.  The caret goes where you tap (and follows
   a drag), typing and Backspace work at it, a hardware keyboard's arrows move it, and the view
   scrolls to keep it in sight."
  (let ((lines (coerce (or (first (glass:kept :notes)) '("")) 'vector)) (cl (or (second (glass:kept :notes)) 0))
        (cc (or (third (glass:kept :notes)) 0)) (top-row 0) (dirty t)
        (body (glass:default-font)) (bold (glass:default-font t))
        (size 17) (lh 23) (tsize 22) (tlh 30) (margin 16) (top 14)
        (layout nil))                     ; the visual rows, rebuilt when the text changes
   (symbol-macrolet ((ink (glass:look :ink)) (paper (glass:look :well)) (caret (glass:look :warm)))
    (labels ((style (li) (if (zerop li) (values bold tsize tlh) (values body size lh)))
             (rows ()
               ;; #((line start text font size height) ...): every visual row in order; a line's
               ;; rows partition it exactly, so START is the column its first character is at
               (or layout
                   (setf layout
                         (let ((w (- (glass:fb-width fb) (* 2 margin))) (out '()))
                           (dotimes (li (length lines) (coerce (nreverse out) 'vector))
                             (multiple-value-bind (font sz h) (style li)
                               (let ((start 0))
                                 (dolist (r (%wrap (aref lines li) w sz font))
                                   (push (list li start r font sz h) out)
                                   (incf start (length r))))))))))
             (changed () (setf layout nil dirty t))
             (caret-row ()
               ;; the row holding the caret: the last row of its line that starts at or before it
               (let ((rs (rows)) (best 0))
                 (dotimes (k (length rs) best)
                   (destructuring-bind (li start &rest _) (aref rs k)
                     (declare (ignore _))
                     (when (and (= li cl) (<= start cc)) (setf best k))))))
             (row-x (row col)
               ;; the x of column COL of ROW (COL relative to the line)
               (destructuring-bind (li start text font sz h) row
                 (declare (ignore li h))
                 (+ margin (glass:text-width (subseq text 0 (max 0 (min (length text) (- col start))))
                                             :size sz :font font))))
             (col-at (row x)
               ;; the column of ROW nearest the x coordinate X: the closest character boundary
               (destructuring-bind (li start text font sz h) row
                 (declare (ignore li h))
                 (let ((best 0) (bestd most-positive-fixnum) (w 0)
                       ;; a wrapped row's trailing space belongs before the next row, not after
                       (n (if (and (plusp (length text)) (char= (char text (1- (length text))) #\Space))
                              (1- (length text)) (length text))))
                   (loop for k from 0 to n
                         do (let ((d (abs (- (+ margin w) x))))
                              (when (< d bestd) (setf best k bestd d)))
                            (when (< k n)
                              (incf w (glass:text-width (string (char text k)) :size sz :font font))))
                   (+ start best))))
             (place (k x)
               ;; the caret onto visual row K at x X
               (let ((r (aref (rows) k))) (setf cl (first r) cc (col-at r x) dirty t)))
             (visible-count (from)
               (let ((room (- (glass:fb-height fb) top margin)) (used 0) (n 0) (rs (rows)))
                 (loop for k from from below (length rs)
                       do (incf used (sixth (aref rs k)))
                          (when (> used room) (return))
                          (incf n))
                 (max 1 n)))
             (scroll-to-caret ()
               (let ((k (caret-row)))
                 (when (< k top-row) (setf top-row k))
                 (loop while (>= k (+ top-row (visible-count top-row))) do (incf top-row))))
             (redraw ()
               (scroll-to-caret)
               (glass:fb-fill fb paper)
               (let ((rs (rows)) (ck (caret-row)) (y top))
                 (loop for k from top-row below (min (length rs) (+ top-row (visible-count top-row)))
                       do (destructuring-bind (li start text font sz h) (aref rs k)
                            (declare (ignore li start))
                            (glass:fb-text fb margin (+ y (floor (- h (* 1.2 sz)) 2)) text
                                           :size sz :color ink :font font)
                            (when (= k ck)
                              (glass:fb-rect fb (1+ (row-x (aref rs k) cc))
                                             (+ y (floor (- h (* 1.25 sz)) 2)) 2 (round (* 1.25 sz)) caret))
                            (incf y h)))))
             (row-at-y (py)
               ;; the visual row at local y PY, counting from the first shown; past the end, the last
               (let ((rs (rows)) (y top))
                 (loop for k from top-row below (length rs)
                       do (incf y (sixth (aref rs k)))
                          (when (< py y) (return-from row-at-y k)))
                 (1- (length rs))))
             (edit (ks)
               (let* ((line (aref lines cl)) (ch (%keysym-char ks)))
                 (cond
                   ((= ks #xff08)                                  ; BackSpace
                    (cond ((plusp cc)
                           (setf (aref lines cl) (concatenate 'string (subseq line 0 (1- cc)) (subseq line cc)))
                           (decf cc))
                          ((plusp cl)                              ; join with the line above
                           (let ((prev (aref lines (1- cl))))
                             (setf (aref lines (1- cl)) (concatenate 'string prev line)
                                   lines (concatenate 'vector (subseq lines 0 cl) (subseq lines (1+ cl))))
                             (decf cl) (setf cc (length prev))))))
                   ((= ks #xff51)                                  ; Left
                    (cond ((plusp cc) (decf cc))
                          ((plusp cl) (decf cl) (setf cc (length (aref lines cl))))))
                   ((= ks #xff53)                                  ; Right
                    (cond ((< cc (length line)) (incf cc))
                          ((< cl (1- (length lines))) (incf cl) (setf cc 0))))
                   ((or (= ks #xff52) (= ks #xff54))               ; Up, Down: the row above or below
                    (let* ((k (caret-row)) (x (row-x (aref (rows) k) cc))
                           (k2 (+ k (if (= ks #xff52) -1 1))))
                      (when (< -1 k2 (length (rows))) (place k2 x))))
                   ((eql ch #\Newline)                            ; split the line at the caret
                    (setf lines (concatenate 'vector (subseq lines 0 cl)
                                             (vector (subseq line 0 cc) (subseq line cc))
                                             (subseq lines (1+ cl))))
                    (incf cl) (setf cc 0))
                   (ch
                    (setf (aref lines cl) (concatenate 'string (subseq line 0 cc) (string ch) (subseq line cc)))
                    (incf cc))))
               (changed)))
      (glass:keep-with (lambda () (list :notes (coerce lines 'list) cl cc)))
      (values (lambda (down ks) (when down (edit ks)))
              ;; a press puts the caret where it lands, and a drag carries it along
              (lambda (mask x y)
                (when (logbitp 0 mask) (place (row-at-y y) x)))
              (lambda () (when dirty (setf dirty nil) (redraw) t))
              nil nil
              (lambda (w h) (glass:fb-resize fb w h paper) (changed))   ; re-wrap at the new width
              t)))))                       ; it takes typing: focusing it brings up the keyboard

(defun paint-app (fb)
  "Paint: press and drag to draw; any key clears.  A stroke is joined from each pointer event to
   the next: a finger on a phone reports a few dozen points a second, and stamped alone they
   were a trail of dots.  The strokes are kept, so the picture is there again at another size, and in
   another look."
  (let ((dirty t) (down nil) (lx nil) (ly nil)
        (strokes (make-array 64 :adjustable t :fill-pointer 0)))    ; (X0 Y0 X1 Y1) of each piece, as drawn
    (labels ((dab (x y) (glass:fb-rect fb (- x 3) (- y 3) 6 6 (glass:look :ink)))
             (piece (x0 y0 x y)
               ;; the brush every 2 pixels along the segment from the last point
               (let ((n (max 1 (ceiling (max (abs (- x x0)) (abs (- y y0))) 2))))
                 (loop for i from 1 to n
                       do (dab (+ x0 (round (* i (- x x0)) n)) (+ y0 (round (* i (- y y0)) n))))))
             (redraw ()
               (glass:fb-fill fb (glass:look :well))
               (loop for s across strokes do (apply #'piece s))
               (setf dirty t)))
      (loop for (x0 y0 x1 y1) on (glass:kept :paint) by #'cddddr
            when y1 do (vector-push-extend (list x0 y0 x1 y1) strokes))
      (glass:keep-with (lambda () (cons :paint (loop for s across strokes append s))))
      (redraw)
      (values
       (lambda (pressed keysym)
         (declare (ignore keysym))
         (when pressed (setf (fill-pointer strokes) 0) (redraw)))
       (lambda (mask x y)
         (setf down (logtest mask 1))
         (if (not down)
             (setf lx nil ly nil)
             (let ((s (list (or lx x) (or ly y) x y)))
               (vector-push-extend s strokes) (apply #'piece s)
               (setf lx x ly y dirty t))))
       (lambda () (prog1 dirty (setf dirty nil)))
       nil nil
       (lambda (w h) (glass:fb-resize fb w h (glass:look :well)) (redraw))))))

;;; ---- Media, from warp --------------------------------------------------------------------------
;;;
;;; warp's player (warp/media) is a desk app already -- kiln's phone desk opens it.  glass does not
;;; depend on warp: MEDIA-APP finds it at run time, and says so in the window when it is not loaded.

(defvar *media-root* nil
  "The folder MEDIA-APP's library plays from (a directory namestring), or NIL for none.")

(defvar *media-library* nil
  "The library every Media window shares, made on first open.  SERVE-DESK's compositor binds it,
   so the library belongs to the thread whose apps use it.")

(defvar *media-mixer* nil
  "The mixer the Media player is a source on, or NIL to play with no sound (the picture and the
   position then go by the wall clock).  Bound by the compositor that owns it: under SERVE-WM it
   is the compositor's own clockless mixer (glass.wm's sound), ticked by the compositor's loop.")

(defparameter *media-cooperative* t
  "Decode on the compositor's thread (warp-media's *COOPERATIVE*), between composites, rather than
   on a decoder thread of warp's own.  The compositor owns the player; on modus a decoder thread
   would have to share it, and that is the thing threads there cannot do.")

(defun call-with-media-thread (fn)
  "Call FN with this thread set up to own Media players: its own library cache, warp's decoder
   running cooperatively on it, and reed's decoder tables its own (GLASS:CALL-WITH-DECODER-TABLES).
   Every desktop's compositor thread runs inside this."
  (let* ((*media-library* nil)
         (coop (and (find-package "WARP-MEDIA") (find-symbol "*COOPERATIVE*" "WARP-MEDIA")))
         (tables (find-symbol "CALL-WITH-DECODER-TABLES" "GLASS"))      ; glass/audio's, if loaded
         (body (if coop
                   (lambda () (progv (list coop) (list *media-cooperative*) (funcall fn)))
                   fn)))
    (if (and coop tables (fboundp tables))
        (funcall tables body)
        (funcall body))))

(defun %warp-media-p ()
  "Is warp's file player (warp-media/glass) loaded?"
  (and (find-package "WARP-MEDIA") (find-symbol "MAKE-LIBRARY" "WARP-MEDIA")
       (find-package "WARP-MEDIA-GLASS") (find-symbol "MAKE-MEDIA-WINDOW" "WARP-MEDIA-GLASS") t))

(defun %warp-media-window (fb)
  "warp's player over *MEDIA-ROOT* in FB: (values ON-KEY ON-POINTER DIRTY-P COPY-P CLOSE-FN), or a
   window saying warp-media-glass is missing."
  (let ((make-lib (and (find-package "WARP-MEDIA") (find-symbol "MAKE-LIBRARY" "WARP-MEDIA")))
        (make-win (and (find-package "WARP-MEDIA-GLASS")
                       (find-symbol "MAKE-MEDIA-WINDOW" "WARP-MEDIA-GLASS"))))
    (if (not (and make-lib make-win))
        (progn (glass:fb-fill fb (glass:look :paper))
               (glass:fb-text fb 16 20 "Media needs warp-media-glass loaded." :size 14 :color (glass:look :ink))
               (values nil nil (let ((once t)) (lambda () (prog1 once (setf once nil))))))
        (let ((lib (or *media-library*
                       (setf *media-library* (funcall make-lib :root (or *media-root* "./")
                                                         :mixer *media-mixer*)))))
          ;; The player's sixth value is its CONSUMER, which a desktop would read as RESIZE-FN (and
          ;; once read as TEXT-P, raising a keyboard for it -- kiln found that).  So the sixth value
          ;; here is a real RESIZE-FN: the framebuffer resized, and the consumer RESYNCed -- it
          ;; forgets what it drew and lays the player out again at the new size (warp's layout reads
          ;; the viewport from the framebuffer on every pass).
          ;; and a TENTH, past the contract's nine: is there a picture (a film) showing?  Media's
          ;; THEATER asks it (media-radio.lisp).
          (multiple-value-bind (on-key on-pointer dirty-p copy-p close-fn consumer) (funcall make-win fb lib)
            (values on-key on-pointer dirty-p copy-p close-fn
                    (lambda (w h)
                      (glass:fb-resize fb w h) (glass:fb-fill fb (glass:look :paper))
                      (let ((resync (and (find-package "WARP") (find-symbol "RESYNC" "WARP"))))
                        (when (and resync consumer) (funcall resync consumer))))
                    nil nil nil
                    ;; a FILM: a song's cover is a picture too, but THEATER is for films
                    (let ((pic (or (find-symbol "HAS-VIDEO-P" "WARP-MEDIA") (find-symbol "HAS-PICTURE-P" "WARP-MEDIA"))))
                      (lambda () (and pic consumer (ignore-errors (funcall pic consumer)) t)))))))))

(defparameter *standard-apps*
  '(("Clock" clock-app :width 260 :height 200)
    ("Notes" notes-app :width 420 :height 300)
    ("Paint" paint-app :width 320 :height 240)
    ("Media" media-app :width 480 :height 520))
  "The desk's applications, as SERVE-DESK takes them: (LABEL MAKE-FN &key WIDTH HEIGHT).")
