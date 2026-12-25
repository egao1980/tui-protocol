(in-package #:tui-protocol/tests)

(deftest draw-text-and-lines
  (let ((c (tui:make-canvas 10 2)))
    (ok (= 5 (tui:draw-text c 0 0 "hello")))
    (tui:draw-text c 3 1 "x")
    (ok (equal (tui:canvas-lines c) '("hello" "   x")))))

(deftest wide-and-combining
  (let ((c (tui:make-canvas 6 1)))
    (ok (= 6 (tui:draw-text c 0 0 "日本ex")))   ; 2 + 2 + 1 + 1
    (ok (eq :wide (tp:cell-width (tui:canvas-cell c 0 0))))
    (ok (eq :spacer (tp:cell-width (tui:canvas-cell c 1 0))))
    (tui:draw-text c 4 0 (coerce (list #\e (code-char #x301)) 'string))
    (ok (equal (tp:cell-text (tui:canvas-cell c 4 0)) (coerce (list #\e (code-char #x301)) 'string)))))

(deftest clipping-and-half-wide
  (let ((c (tui:make-canvas 3 1)))
    (tui:draw-text c 1 0 "日本")      ; 日 fits at 1-2; 本 would be cut → nothing beyond
    (ok (equal (tui:canvas-lines c) '(" 日")))
    (tui:draw-text c 2 0 "z")         ; overwrites the spacer → the wide cell becomes blank
    (ok (equal (tui:canvas-lines c) '("  z")))))

(deftest sub-canvas-clips
  (let* ((c (tui:make-canvas 8 3))
         (s (tui:sub-canvas c 2 1 3 1)))
    (tui:draw-text s 0 0 "abcdef")
    (ok (equal (tui:canvas-lines c) '("" "  abc" "")))
    (ok (= 3 (tui:canvas-cols s)))))

(deftest boxes
  (let ((c (tui:make-canvas 8 3)))
    (tui:draw-box c 0 0 8 3 :title "hi")
    (ok (equal (tui:canvas-lines c) '("┌─hi───┐" "│      │" "└──────┘")))))

;;; Control characters: a tab expands to the next tab stop, every other C0
;;; control, DEL and C1 control becomes U+FFFD. None reaches a cell raw.

(defun str (&rest parts)
  "PARTS (strings, characters and char codes) as one string."
  (with-output-to-string (s)
    (dolist (p parts)
      (etypecase p
        (string (write-string p s))
        (character (write-char p s))
        (integer (write-char (code-char p) s))))))

(defun hostile ()
  "Text with a tab, an SGR, CR, BS, NEL (U+0085), DEL, CSI (U+009B) and BEL."
  (str "a" #\Tab "b" #\Esc "[31mc" #\Return "d" #\Backspace "e" #x85 "f" #x7f "g"
       #x9b "2Jh" #x07 "i"))

(defparameter +rc+ (string (code-char #xfffd)))

(defun control-free-p (canvas)
  (loop for y below (tui:canvas-rows canvas)
        always (loop for x below (tui:canvas-cols canvas)
                     always (notany (lambda (ch)
                                      (let ((c (char-code ch)))
                                        (or (< c 32) (<= #x7f c #x9f))))
                                    (tp:cell-text (tui:canvas-cell canvas x y))))))

(deftest tab-expands-to-next-stop
  (let ((c (tui:make-canvas 20 1)))
    (ok (= 8 (tui:canvas-tab-width c)))
    (ok (= 9 (tui:draw-text c 0 0 (str "a" #\Tab "b"))))
    (ok (equal (tui:canvas-lines c) '("a       b"))))
  (let ((c (tui:make-canvas 20 1)))
    (ok (= 16 (tui:draw-text c 8 0 (string #\Tab))))
    (ok (= 17 (tui:draw-text c 0 0 (str #\Tab #\Tab "x")))))
  (let ((c (tui:make-canvas 20 1 :tab-width 4)))
    (ok (= 4 (tui:canvas-tab-width c)))
    (ok (= 5 (tui:draw-text c 0 0 (str "abc" #\Tab "d"))))
    (ok (equal (tui:canvas-lines c) '("abc d")))
    ;; A sub-canvas keeps the tab width; stops count from its own left edge.
    (let ((s (tui:sub-canvas c 1 0 10 1)))
      (ok (= 4 (tui:canvas-tab-width s)))
      (ok (= 5 (tui:draw-text s 0 0 (str "x" #\Tab "y")))))))

(deftest tab-erases-what-it-covers
  (let ((c (tui:make-canvas 10 1)))
    (tui:draw-text c 0 0 "xxxxxxxxxx")
    (tui:draw-text c 0 0 (str "a" #\Tab "b"))
    (ok (equal (tui:canvas-lines c) '("a       bx")))))

(deftest text-width-is-what-draw-text-takes
  (ok (= 8 (tui:text-width (str #\Tab))))
  (ok (= 8 (tui:text-width (str "ab" #\Tab))))
  (ok (= 6 (tui:text-width (str #\Tab) :column 2)) "from column 2 to the stop at 8")
  (ok (= 4 (tui:text-width (str "ab" #\Tab) :tab-width 4)))
  (ok (= 1 (tui:text-width (str "ab" #\Tab "c") :start 3)))
  (ok (= 6 (tui:text-width (str "ab" #\Tab "c") :start 2 :end 3 :column 2)))
  (dolist (text (list "" "abc" "日本" (str "e" #x301) (str "a" #\Tab "日" #\Tab #\Tab "b")
                      (str #\Tab #x301 "x") (hostile)))
    (dolist (tab-width '(1 4 8))
      (dolist (x '(-3 0 1 5 9))
        (let ((canvas (tui:make-canvas 40 1 :tab-width tab-width)))
          (ok (= (tui:draw-text canvas x 0 text)
                 (+ x (tui:text-width text :column x :tab-width tab-width)))
              (format nil "~S from ~D, tab width ~D" text x tab-width)))))))

(deftest-parametrize controls-become-replacement
    ((code) 0 7 8 10 13 27 #x7f #x80 #x85 #x9b #x9f)
  (let ((c (tui:make-canvas 4 1)))
    (ok (= 3 (tui:draw-text c 0 0 (str "a" code "b"))))
    (ok (equal (tp:cell-text (tui:canvas-cell c 1 0)) +rc+))
    (ok (eq :narrow (tp:cell-width (tui:canvas-cell c 1 0))))))

(deftest hostile-text-on-canvas
  (let ((c (tui:make-canvas 40 1)))
    (tui:draw-text c 0 0 (hostile))
    (ok (control-free-p c))
    (ok (equal (tui:canvas-lines c)
               (list (str "a       b" +rc+ "[31mc" +rc+ "d" +rc+ "e" +rc+ "f" +rc+ "g"
                          +rc+ "2Jh" +rc+ "i"))))))

(deftest fill-rect-and-setf-cell-guard-controls
  (let ((c (tui:make-canvas 4 2)))
    (tui:fill-rect c 0 0 2 1 :char #\Esc)
    (tui:fill-rect c 2 0 2 1 :char #\Tab)
    (setf (tui:canvas-cell c 0 1) (tp:make-cell :text (str #\Esc "[31m")))
    (ok (control-free-p c))
    (ok (equal (tp:cell-text (tui:canvas-cell c 0 0)) +rc+))
    (ok (equal (tp:cell-text (tui:canvas-cell c 2 0)) ""))
    (ok (equal (tp:cell-text (tui:canvas-cell c 0 1)) (str +rc+ "[31m")))))

(deftest combining-after-control-joins-replacement
  (let ((c (tui:make-canvas 4 1)))
    (tui:draw-text c 0 0 (str #\Esc #x301))
    (ok (equal (tp:cell-text (tui:canvas-cell c 0 0)) (str +rc+ #x301)))))

(deftest control-actions-come-from-the-policy
  (ok (eq :expand-tab (tui:control-char-action #\Tab)))
  (ok (eq :replace (tui:control-char-action #\Esc)))
  (ok (eq :replace (tui:control-char-action (code-char #x85))))
  (ok (eq :draw (tui:control-char-action #\a)))
  (ok (eq :draw (tui:control-char-action (code-char #x301))))
  (ok (equal "c1" (tui:control-char-class (code-char #x9b))))
  ;; Each replacement names its rule: the decision explains itself.
  (let ((d (tui:control-class-decision "c1")))
    (ok (eq :forbid (policy-protocol:decision-effect d)))
    (ok (equal "c1" (policy-protocol:policy-rule-id (policy-protocol:decision-rule d))))
    (ok (search "c1" (policy-protocol:policy-explain d))))
  ;; A class no rule names falls to the default and is replaced (fail closed).
  (ok (eq :forbid (policy-protocol:decision-effect (tui:control-class-decision "other")))))
