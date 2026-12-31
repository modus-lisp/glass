;;;; test/term-scrollback-test.lisp — glass/term keeps the rows that scroll off the main screen,
;;;; Shift+PgUp/PgDn and the wheel page through them, output and typing return to the live screen,
;;;; and the alternate screen adds nothing.
;;;;   sbcl --non-interactive --load test/term-scrollback-test.lisp   (exits 0 iff every check passes)
;;;; (with glass and scribe findable by ASDF; modus: modus --script test/term-scrollback-test.lisp)

(require :asdf)
(handler-bind ((warning #'muffle-warning))
  (let ((*standard-output* (make-broadcast-stream))) (asdf:load-system :glass/term)))

(defpackage #:glass-term-scrollback-test (:use #:cl))
(in-package #:glass-term-scrollback-test)

(defvar *fails* 0)
(defun check (name ok)
  (format t "~&TERM-SCROLLBACK ~:[FAIL~;ok  ~] ~a~%" ok name)
  (unless ok (incf *fails*)))

(defun row-text (chars cols y)
  (string-right-trim " " (map 'string (lambda (c) (let ((k (glass-term::ch-code c)))
                                                     (if (< k 32) #\Space (code-char k))))
                              (subseq chars (* y cols) (* (1+ y) cols)))))

(defun screen (tm)
  "The rows as the window shows them now."
  (multiple-value-bind (ch co) (if (plusp (glass-term::terminal-view tm))
                                   (glass-term::view-grid tm)
                                   (values (glass-term::terminal-chars tm) nil))
    (declare (ignore co))
    (loop for y below (glass-term::terminal-rows tm)
          collect (row-text ch (glass-term::terminal-cols tm) y))))

(let* ((sent '())
       (tm (glass-term::make-terminal :cols 20 :rows 5 :ppem 14 :nerd-font nil
                                      :pty (lambda (s) (push s sent)))))
  (flet ((feed (s) (loop for c across s do (glass-term::feed-cp tm (char-code c))))
         (key (sym &optional (down t)) (glass-term::on-key tm down sym))
         (wheel (mask) (glass-term::on-mouse tm mask 10 10) (glass-term::on-mouse tm 0 10 10)))
    (dotimes (i 12) (feed (format nil "line ~d~c~c" i #\Return #\Newline)))
    ;; 12 lines and the cursor's empty line in 5 rows: lines 0..7 scrolled off
    (check "the rows that scrolled off are kept" (= (glass-term::terminal-hist-count tm) 8))
    (check "the live screen shows the last lines" (equal (first (screen tm)) "line 8"))
    (check "TERMINAL-SCROLLBACK: those kept, then the screen's, oldest first"
           (equal (append (loop for i below 12 collect (format nil "line ~d" i)) '("")) (glass-term::terminal-scrollback tm)))
    (check "and no more than it is asked for" (equal '("line 7" "line 8") (subseq (glass-term::terminal-scrollback tm 6) 0 2)))
    (key #xffe1) (key #xff55)                         ; Shift down, PgUp
    (check "Shift+PgUp goes back a page (rows - 1)" (= (glass-term::terminal-view tm) 4))
    (check "and shows the older rows" (equal (first (screen tm)) "line 4"))
    (check "Shift+PgUp sent nothing to the shell" (null sent))
    (key #xff55) (key #xff55)
    (check "it stops at the oldest row" (= (glass-term::terminal-view tm) 8))
    (check "which is line 0" (equal (first (screen tm)) "line 0"))
    (key #xff56)
    (check "Shift+PgDn comes forward" (= (glass-term::terminal-view tm) 4))
    (key #xffe1 nil)                                  ; Shift up
    (key (char-code #\a))
    (check "typing returns to the live screen" (zerop (glass-term::terminal-view tm)))
    (check "and the key went to the shell" (equal sent '("a")))
    (wheel 8) (wheel 8)
    (check "the wheel scrolls back three rows a notch" (= (glass-term::terminal-view tm) 6))
    (wheel 16)
    (check "and forward" (= (glass-term::terminal-view tm) 3))
    ;; rendering a scrolled view is the same as a full redraw of it, and hides the cursor
    (glass-term::render tm)
    (let ((partial (copy-seq (glass:fb-pixels (glass-term::terminal-fb tm)))))
      (setf (glass-term::terminal-drawn-chars tm) nil)
      (glass-term::render tm)
      (check "a scrolled render equals a full redraw"
             (equalp partial (glass:fb-pixels (glass-term::terminal-fb tm)))))
    (feed "x")
    (check "output returns to the live screen" (zerop (glass-term::terminal-view tm)))
    ;; the alternate screen keeps no history and the wheel does not scroll it
    (let ((n (glass-term::terminal-hist-count tm)))
      (feed (format nil "~c[?1049h" (code-char 27)))
      (dotimes (i 10) (feed (format nil "alt ~d~c~c" i #\Return #\Newline)))
      (check "the alternate screen adds no scrollback" (= n (glass-term::terminal-hist-count tm)))
      (wheel 8)
      (check "the wheel does not scroll the alternate screen" (zerop (glass-term::terminal-view tm)))
      (feed (format nil "~c[?1049l" (code-char 27))))
    ;; a narrower terminal still shows the old, wider rows (cut)
    (glass-term::resize-terminal tm 8 5)
    (glass-term::scroll-view tm 20)
    (check "after a resize the old rows still show, cut to the width"
           (every (lambda (r) (<= (length r) 8)) (screen tm)))
    ;; the ring is bounded
    (let ((tm2 (glass-term::make-terminal :cols 10 :rows 3 :ppem 14 :nerd-font nil
                                          :pty (lambda (s) s))))
      (setf (glass-term::terminal-hist-max tm2) 5)
      (dotimes (i 20) (loop for c across (format nil "r~d~c~c" i #\Return #\Newline)
                            do (glass-term::feed-cp tm2 (char-code c))))
      (glass-term::scroll-view tm2 100)
      (check "a full ring keeps the newest HIST-MAX rows"
             (and (= (glass-term::terminal-hist-count tm2) 5)
                  (equal (first (screen tm2)) "r13"))))))

(let ((tm (glass-term::make-terminal :cols 20 :rows 3 :ppem 14 :nerd-font nil :pty (lambda (s) s))) (e (code-char 27)) (bel (code-char 7)))
  (flet ((title (fmt &rest args) (loop for c across (apply #'format nil fmt args) do (glass-term::feed-cp tm (char-code c))) (glass-term::terminal-title tm)))
    (check "no title at first" (null (glass-term::terminal-title tm)))
    (check "OSC 0 to BEL is the title" (equal (title "~c]0;one~ca" e bel) "one"))
    (check "OSC 2 to ST too" (equal (title "~c]2; two; three ~c\\b" e e) "two; three"))
    (check "another OSC is not" (equal (title "~c]8;;http://x~c\\c" e e) "two; three"))
    (check "an escape that cuts one off still counts" (equal (title "~c]0;four~c[1md" e e) "four"))
    (check "no control characters in it" (equal (title "~c]0;fi~cve~c" e (code-char 1) bel) "five"))
    (check "an endless one is bounded" (<= (length (title "~c]0;~a~c" e (make-string 5000 :initial-element #\x) bel)) 256))
    (check "an empty one takes it away" (null (title "~c]0;~c" e bel)))
    (check "nothing of them is on the screen" (equal (first (screen tm)) "abcd"))))

(format t "sixel~%")
(let* ((said nil) (tm (glass-term::make-terminal :cols 20 :rows 6 :ppem 14 :nerd-font nil :pty (lambda (s) (push s said) s))) (e (code-char 27)))
  (labels ((feed (fmt &rest args) (loop for c across (apply #'format nil fmt args) do (glass-term::feed-char tm c)))
           (picture (fmt &rest args) (setf (glass-term::terminal-graphics tm) nil) (feed "~cPq~a~c\\" e (apply #'format nil fmt args) e) (cddr (first (glass-term::terminal-graphics tm))))
           (size (fb) (and fb (list (glass:fb-width fb) (glass:fb-height fb))))
           (at (fb x y) (logand #xffffff (glass:fb-get fb x y))))
    (feed "~c[c" e) (check "asked, it says it draws them" (search "?62;4;" (first said)))
    (let ((fb (picture "#1;2;100;0;0#2;2;0;0;100#1!10~~$#2!3?!2@-#2B")))
      (check "its size" (equal (size fb) '(10 8))) (check "red, blue over it, blue below" (equal (list (at fb 0 0) (at fb 3 0) (at fb 3 1) (at fb 0 7) (at fb 5 7)) (list #xff0000 #x0000ff #xff0000 #x0000ff (glass:look :well)))))
    (check "hue, lightness, saturation" (equal (loop for h in '(0 120 240) collect (at (picture "#5;1;~d;50;100#5@" h) 0 0)) '(#x0000ff #xff0000 #x00ff00)))
    (let ((t0 (get-internal-real-time)))
      (check "a thousand million of them are 2048" (equal (size (picture "!999999999~~!999999999~~~a" (make-string 9999 :initial-element #\~))) '(2048 6)))
      (check "no picture is higher than that" (<= (second (size (picture "~a" (with-output-to-string (s) (dotimes (i 2000) (write-string "!2000~-" s)))))) 2048))
      (check "a number without end, no numbers, nothing" (progn (picture "#~a;2;~a@" (make-string 5000 :initial-element #\9) (make-string 5000 :initial-element #\9)) (picture "#;;;;;;;;@!") (null (picture ""))))
      (check "and all in little time" (< (/ (- (get-internal-real-time) t0) internal-time-units-per-second) 5)))
    (setf (glass-term::terminal-graphics tm) nil) (dotimes (i 9) (feed "~c[H~cPq!2000~~~a~c\\" e e (with-output-to-string (s) (dotimes (i 300) (write-string "-!2000~" s))) e))
    (check "the old ones go when there are many" (<= 1 (length (glass-term::terminal-graphics tm)) 3))
    (setf (glass-term::terminal-fb tm) (glass:make-framebuffer 400 200 0))
    (glass-term::render tm) (glass-term:terminal-take-dirty tm) (glass-term::render tm) (check "a picture that stays is not drawn again" (not (glass-term:terminal-take-dirty tm)))
    (feed "x") (glass-term::render tm) (check "but when something is written it is" (glass-term:terminal-take-dirty tm))
    (feed "~c[2J" e) (check "a cleared screen has none" (null (glass-term::terminal-graphics tm)))))

(format t "emoji~%")
(let ((tm (glass-term::make-terminal :cols 8 :rows 3 :ppem 14 :nerd-font nil :pty (lambda (s) s))))
  (flet ((at (&rest codes)
           (loop for c across (format nil "~c[H~c[2J" (code-char 27) (code-char 27)) do (glass-term::feed-char tm c))
           (dolist (c codes) (glass-term::feed-char tm (code-char c))) (glass-term::terminal-cx tm))
         (wide (x) (glass-term::ch-wide-p (glass-term::tchar tm x 0))))
    (check "a face is two cells" (and (= 2 (at #x1F923)) (wide 0)))
    (check "a check mark too, a tick is one" (and (= 2 (at #x2705)) (= 1 (at #x2713))))
    (check "a warning sign is one, as an emoji two"
           (and (= 1 (at #x26A0)) (= 2 (at #x26A0 #xFE0F)) (wide 0) (= 3 (at #x26A0 #xFE0F 65)) (= 65 (glass-term::ch-code (glass-term::tchar tm 2 0)))))
    (check "the mark alone, after a letter, twice and at the edge does no harm"
           (and (= 0 (at #xFE0F)) (= 1 (at 65 #xFE0F)) (= 2 (at #x2764 #xFE0F #xFE0F)) (progn (at 65 65 65 65 65 65 65 #x2764 #xFE0F 66) t)))))

(format t "~&TERM-SCROLLBACK ~:[FAILED (~d)~;all passed~*~]~%" (zerop *fails*) *fails*)
(uiop:quit (if (zerop *fails*) 0 1))
