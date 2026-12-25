(in-package #:tui-protocol/tests)

;;; The renderer is checked by a real emulator: its output, fed to a
;;; terminal-protocol terminal, must reproduce the canvas cell for cell.

(defun screen-matches-canvas-p (term canvas)
  (let ((cells (getf (tp:terminal-snapshot term) :cells)))
    (loop for y below (tui:canvas-rows canvas)
          always (loop for x below (tui:canvas-cols canvas)
                       always (equalp (aref (aref cells y) x) (tui:canvas-cell canvas x y))))))

(defun scene-1 ()
  (let ((c (tui:make-canvas 20 4)))
    (tui:draw-box c 0 0 20 4 :title "menu" :style (tp:make-style :foreground (tp:make-rgb 9 8 7)))  ; rgb: the emulator resolves palette indexes
    (tui:draw-text c 2 1 "open" :style (tp:make-style :bold t :inverse t))
    (tui:draw-text c 2 2 "日本 close" :style (tp:make-style :foreground (tp:make-rgb 1 2 3)
                                                             :underline :curly))
    c))

(deftest full-render-reproduces-canvas
  (with-emulator (term 20 4)
    (let ((c (scene-1)))
      (tp:terminal-feed term (tui:render-full c))
      (ok (equal (getf (tp:terminal-snapshot term) :lines) (tui:canvas-lines c)))
      (ok (screen-matches-canvas-p term c)))))

(deftest diff-render-reproduces-canvas
  (with-emulator (term 20 4)
    (let ((a (scene-1)) (b (scene-1)))
      (tp:terminal-feed term (tui:render-full a))
      (tui:draw-text b 2 1 "save" :style (tp:make-style :italic t))
      (tui:draw-text b 15 2 "!!")
      (let ((bytes (tui:render-diff a b)))
        (ok (< (length bytes) (length (tui:render-full b))))
        (tp:terminal-feed term bytes))
      (ok (screen-matches-canvas-p term b))
      (ok (equalp (tui:render-diff b b)
                  (tui:render-diff b b)))))) ; deterministic

(deftest hyperlinks-and-palette
  (with-emulator (term 10 1)
    (let ((c (tui:make-canvas 10 1)))
      (tui:draw-text c 0 0 "link" :style (tp:make-style :hyperlink "https://x.test/" :foreground 9))
      (tui:draw-text c 5 0 "bg" :style (tp:make-style :background 200))
      (tp:terminal-feed term (tui:render-full c))
      (let ((row (aref (getf (tp:terminal-snapshot term) :cells) 0)))
        (ok (equal (tp:style-hyperlink (tp:cell-style (aref row 0))) "https://x.test/"))
        (ng (tp:style-hyperlink (tp:cell-style (aref row 5))))
        ;; The emulator resolves palette colours; the renderer sent index 9 and 200.
        (ok (tp:rgb-p (tp:style-foreground (tp:cell-style (aref row 0)))))
        (ok (tp:rgb-p (tp:style-background (tp:cell-style (aref row 5)))))))))

(deftest synchronized-and-cursor
  (let* ((c (tui:make-canvas 4 1))
         (bytes (map 'string #'code-char (tui:render-full c :synchronized t :cursor '(2 . 0)))))
    (ok (search (format nil "~C[?2026h" #\Esc) bytes))
    (ok (search (format nil "~C[1;3H~C[?25h" #\Esc #\Esc) bytes))))

(deftest blank-cells-keep-their-attributes
  (dolist (key '(:inverse :underline :overline :strikethrough :hyperlink))
    (let* ((style (tp:make-style key (case key
                                       (:hyperlink "http://a.example")
                                       (:underline :single)
                                       (t t))))
           (canvas (tui:make-canvas 10 2))
           (old (tui:make-canvas 10 2)))
      (tui:fill-rect canvas 0 0 10 1 :style style)
      (tui:draw-text canvas 0 0 "ab" :style style)
      (tui:draw-text canvas 0 1 "next")
      (dolist (bytes (list (tui:render-full canvas) (tui:render-diff old canvas)))
        (with-emulator (term 10 2)
          (tp:terminal-feed term bytes)
          (let ((cells (getf (tp:terminal-snapshot term) :cells)))
            (ok (every (lambda (cell) (equalp style (tp:cell-style cell))) (aref cells 0))
                (format nil "~(~A~) up to the last column" key))
            (ok (string= "n" (tp:cell-text (aref (aref cells 1) 0))))))))))

(defun rendered-as-drawn-p (canvas)
  (with-emulator (term (tui:canvas-cols canvas) (tui:canvas-rows canvas))
    (tp:terminal-feed term (tui:render-full canvas))
    (screen-matches-canvas-p term canvas)))

(deftest no-half-of-a-wide-character
  (testing "a sub-canvas over wide text, at both edges"
    (let ((canvas (tui:make-canvas 12 1)))
      (tui:draw-text canvas 0 0 "日本語日本語")
      (tui:draw-text (tui:sub-canvas canvas 3 0 4 1) 0 0 "|ab|")
      (ok (equal '("日 |ab| 本語") (tui:canvas-lines canvas)))
      (ok (rendered-as-drawn-p canvas))))
  (testing "wide text that starts left of the canvas"
    (let ((canvas (tui:make-canvas 6 1)))
      (ok (= 3 (tui:draw-text canvas -1 0 "日本")))
      (ok (equal '(" 本") (tui:canvas-lines canvas)))
      (ok (rendered-as-drawn-p canvas))))
  (testing "a mark after a cut character has nothing to join"
    (let ((canvas (tui:make-canvas 3 1)))
      (tui:draw-text canvas 2 0 (format nil "日~C" (code-char #x301)))
      (ok (equal '("") (tui:canvas-lines canvas)))
      (ok (rendered-as-drawn-p canvas)))))

(deftest sub-canvas-left-of-its-parent
  (let ((view (tui:sub-canvas (tui:make-canvas 10 5) -2 -1 5 3)))
    (ok (equal '(3 2) (list (tui:canvas-cols view) (tui:canvas-rows view)))
        "the part outside the canvas is gone"))
  (let ((view (tui:sub-canvas (tui:make-canvas 10 5) -8 0 5 3)))
    (ok (zerop (tui:canvas-cols view)))))

;;; Control characters in text: the emulator's screen equals the canvas, and
;;; no byte of the text reaches the terminal as a control.

(defun bytes-contain-p (bytes &rest seq)
  (search (coerce seq '(vector (unsigned-byte 8))) bytes))

(defun text-controls-in-output (bytes)
  "Control bytes in BYTES that are not the ESC opening one of the renderer's
 own sequences (CSI or OSC 8), plus any UTF-8 encoded C1 control."
  (loop for i below (length bytes)
        for b = (aref bytes i)
        when (or (and (= b 27)
                      (not (and (< (1+ i) (length bytes))
                                (member (aref bytes (1+ i)) '(91 93 92))))) ; [ ] \
                 (and (< b 32) (/= b 27))
                 (= b #x7f)
                 (and (= b #xc2) (< (1+ i) (length bytes))
                      (<= #x80 (aref bytes (1+ i)) #x9f)))
          collect i))

(deftest hostile-text-renders-as-drawn
  (with-emulator (term 40 2)
    (let ((c (tui:make-canvas 40 2)))
      (tui:draw-text c 0 0 (hostile))
      (tui:draw-text c 0 1 "next")
      (let ((bytes (tui:render-full c)))
        (ng (text-controls-in-output bytes))
        (ng (bytes-contain-p bytes 27 91 51 49 109))  ; ESC [ 3 1 m
        (ng (bytes-contain-p bytes #xc2 #x9b))        ; CSI
        (tp:terminal-feed term bytes))
      (ok (equal (getf (tp:terminal-snapshot term) :lines) (tui:canvas-lines c)))
      (ok (screen-matches-canvas-p term c)))))

(deftest tab-row-then-blank-frame-leaves-no-stale-cells
  ;; The repro from tui-protocol#4: a tab row, then a blank frame by diff.
  (with-emulator (term 100 1)
    (let ((a (tui:make-canvas 100 1))
          (b (tui:make-canvas 100 1)))
      (tui:draw-text a 0 0 (str "    15" #\Tab "(error \"boom\")"))
      (tp:terminal-feed term (tui:render-full a))
      (ok (screen-matches-canvas-p term a))
      (tp:terminal-feed term (tui:render-diff a b))
      (ok (equal (getf (tp:terminal-snapshot term) :lines) '("")))
      (ok (screen-matches-canvas-p term b)))))

(deftest-parametrize each-control-renders-as-drawn
    ((code) 8 9 13 27 #x7f #x85 #x9b)
  (with-emulator (term 12 1)
    (let ((c (tui:make-canvas 12 1)))
      (tui:draw-text c 0 0 (str "ab" code "cd"))
      (let ((bytes (tui:render-full c)))
        (ng (text-controls-in-output bytes))
        (tp:terminal-feed term bytes))
      (ok (screen-matches-canvas-p term c)))))

(deftest hyperlink-controls-are-not-emitted
  (let* ((c (tui:make-canvas 4 1))
         (evil (str "https://x.test/" #\Esc "\\" #\Esc "[2J" #x07)))
    (tui:draw-text c 0 0 "ok" :style (tp:make-style :hyperlink evil))
    (let ((bytes (tui:render-diff (tui:make-canvas 4 1) c)))   ; a diff sends no ESC [2J of its own
      (ng (text-controls-in-output bytes))
      (ng (bytes-contain-p bytes 27 91 50 74)))))   ; ESC [ 2 J
