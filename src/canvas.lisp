(in-package #:tui-protocol)

;;; A canvas is a grid of terminal-protocol cells. A sub-canvas is a clipped
;;; window onto its parent's storage: drawing at (0, 0) in it lands at its
;;; origin in the parent, and nothing escapes its rectangle.

(defstruct (canvas (:constructor %make-canvas))
  (cols 0 :type (integer 0))
  (rows 0 :type (integer 0))
  (store nil :type simple-vector)       ; shared row-major cells of the root
  (stride 0 :type (integer 0))          ; root width
  (x0 0 :type (integer 0))
  (y0 0 :type (integer 0))
  (tab-width 8 :type (integer 1)))      ; DRAW-TEXT's tab stops (controls.lisp)

(defun make-canvas (cols rows &key (tab-width 8))
  "A COLS × ROWS canvas of blank cells. DRAW-TEXT expands a tab to the next
multiple of TAB-WIDTH (counted from the canvas's left edge)."
  (check-type cols (integer 0))
  (check-type rows (integer 0))
  (check-type tab-width (integer 1))
  (%make-canvas :cols cols :rows rows :stride cols :tab-width tab-width
                :store (make-array (* cols rows) :initial-element (tp:make-cell))))

(defun sub-canvas (canvas x y w h)
  "A view of CANVAS's rectangle at X, Y of size W × H, clipped to CANVAS. It
has CANVAS's tab width; its tab stops count from its own left edge."
  (flet ((clip (start size limit)
           (let ((from (max 0 (min start limit))))
             (values from (max 0 (- (min (+ start size) limit) from))))))
    (multiple-value-bind (x w) (clip x w (canvas-cols canvas))
      (multiple-value-bind (y h) (clip y h (canvas-rows canvas))
        (%make-canvas :cols w :rows h :store (canvas-store canvas)
                      :stride (canvas-stride canvas) :tab-width (canvas-tab-width canvas)
                      :x0 (+ (canvas-x0 canvas) x) :y0 (+ (canvas-y0 canvas) y))))))

(defun %index (canvas x y)
  (+ (* (+ y (canvas-y0 canvas)) (canvas-stride canvas)) (canvas-x0 canvas) x))

(defun canvas-cell (canvas x y)
  "The cell at X, Y (a TERMINAL-PROTOCOL:CELL)."
  (aref (canvas-store canvas) (%index canvas x y)))

(defun (setf canvas-cell) (cell canvas x y)
  "Store CELL at X, Y (clipped). A control in its text is stored as U+FFFD
(controls.lisp)."
  (when (and (< -1 x (canvas-cols canvas)) (< -1 y (canvas-rows canvas)))
    (setf (aref (canvas-store canvas) (%index canvas x y)) (%clean-cell cell)))
  cell)

(defun %put (canvas x y cell)
  ;; Overwriting half of a wide character blanks the other half, also when that
  ;; one is outside this view of the store.
  (when (and (< -1 x (canvas-cols canvas)) (< -1 y (canvas-rows canvas)))
    (let* ((store (canvas-store canvas))
           (index (%index canvas x y))
           (column (+ x (canvas-x0 canvas)))
           (old (aref store index)))
      (flet ((blank (index)
               (setf (aref store index) (tp:make-cell :style (tp:cell-style (aref store index))))))
        (case (tp:cell-width old)
          (:wide (when (< (1+ column) (canvas-stride canvas)) (blank (1+ index))))
          (:spacer (when (plusp column) (blank (1- index)))))))
    (setf (canvas-cell canvas x y) cell)))

(defun clear-canvas (canvas &key (style tp:+default-style+))
  (fill-rect canvas 0 0 (canvas-cols canvas) (canvas-rows canvas) :style style))

(defun fill-rect (canvas x y w h &key (char #\Space) (style tp:+default-style+))
  "Fill a rectangle with CHAR in STYLE (clipped). With the default #\\Space the
cells are blank (erased), which a terminal shows as STYLE's background. A tab
fills blank cells, another control U+FFFD (controls.lisp)."
  (let ((cell (tp:make-cell :text (ecase (control-char-action char)
                                    (:draw (if (char= char #\Space) "" (string char)))
                                    (:expand-tab "")
                                    (:replace (string +control-replacement+)))
                            :style style)))
    (loop for yy from (max 0 y) below (min (+ y h) (canvas-rows canvas))
          do (loop for xx from (max 0 x) below (min (+ x w) (canvas-cols canvas))
                   do (%put canvas xx yy cell))))
  canvas)

(defun draw-text (canvas x y string &key (style tp:+default-style+))
  "Draw STRING starting at X, Y on one line, clipped to the canvas. Wide
characters take two cells, combining marks join the previous cell, and a
wide character that would be cut in half becomes a blank. A tab erases the
cells up to the next tab stop (CANVAS-TAB-WIDTH); every other control
character (C0, DEL, C1) shows as U+FFFD in one cell, so no control reaches
the terminal (controls.lisp). → the column after the text."
  (let ((last-x nil))
    (flet ((put-narrow (text)
             (%put canvas x y (tp:make-cell :text text :style style))
             (setf last-x x)
             (incf x 1)))
      (loop for ch across string
            do (ecase (control-char-action ch)
                 (:expand-tab
                  (let* ((tw (canvas-tab-width canvas))
                         (stop (* tw (1+ (floor x tw)))))
                    (loop for xx from x below stop
                          do (%put canvas xx y (tp:make-cell :style style)))
                    (setf last-x nil x stop)))
                 (:replace (put-narrow (string +control-replacement+)))
                 (:draw
                  (let ((w (tp:char-width ch)))
                    (cond ((zerop w)
                           (when (and last-x (< -1 last-x (canvas-cols canvas))
                                      (< -1 y (canvas-rows canvas)))
                             (let ((c (canvas-cell canvas last-x y)))
                               (setf (canvas-cell canvas last-x y)
                                     (tp:make-cell :text (concatenate 'string (tp:cell-text c)
                                                                      (string ch))
                                                   :width (tp:cell-width c)
                                                   :style (tp:cell-style c))))))
                          ((= w 2)
                           (let ((whole (and (<= 0 x) (< (1+ x) (canvas-cols canvas)))))
                             ;; Cut by an edge: the half inside is blank, and a mark has no base.
                             (%put canvas x y (if whole
                                                  (tp:make-cell :text (string ch) :width :wide :style style)
                                                  (tp:make-cell :style style)))
                             (%put canvas (1+ x) y (tp:make-cell :width (if whole :spacer :narrow)
                                                                 :style style))
                             (setf last-x (and whole x))
                             (incf x 2)))
                          (t (put-narrow (string ch)))))))))
    x))

(defun text-width (string &key (start 0) end (column 0) (tab-width 8))
  "The cells DRAW-TEXT gives STRING[START, END) when it starts at COLUMN of a
canvas with TAB-WIDTH: a tab reaches to the next tab stop, any other control
takes one cell, a wide character two, a combining mark none."
  (let ((x column))
    (loop for i from start below (or end (length string))
          for ch = (char string i)
          do (setf x (ecase (control-char-action ch)
                       (:draw (+ x (tp:char-width ch)))
                       (:replace (1+ x))
                       (:expand-tab (* tab-width (1+ (floor x tab-width)))))))
    (- x column)))

(defparameter +box-light+ '(#\┌ #\─ #\┐ #\│ #\└ #\┘))

(defun draw-box (canvas x y w h &key (style tp:+default-style+) title)
  "Draw a light box outline. TITLE, if given, sits in the top edge."
  (when (and (>= w 2) (>= h 2))
    (destructuring-bind (tl hz tr vt bl br) +box-light+
      (draw-text canvas x y (string tl) :style style)
      (fill-rect canvas (1+ x) y (- w 2) 1 :char hz :style style)
      (draw-text canvas (+ x w -1) y (string tr) :style style)
      (loop for yy from (1+ y) below (+ y h -1)
            do (draw-text canvas x yy (string vt) :style style)
               (draw-text canvas (+ x w -1) yy (string vt) :style style))
      (draw-text canvas x (+ y h -1) (string bl) :style style)
      (fill-rect canvas (1+ x) (+ y h -1) (- w 2) 1 :char hz :style style)
      (draw-text canvas (+ x w -1) (+ y h -1) (string br) :style style)
      (when (and title (> w 4))
        (draw-text (sub-canvas canvas (+ x 2) y (- w 4) 1) 0 0 title :style style))))
  canvas)

(defun canvas-lines (canvas)
  "One string per row, trailing blanks trimmed (like TERMINAL-SNAPSHOT :LINES)."
  (loop for y below (canvas-rows canvas)
        collect (string-right-trim
                 " "
                 (with-output-to-string (s)
                   (dotimes (x (canvas-cols canvas))
                     (let ((c (canvas-cell canvas x y)))
                       (unless (eq (tp:cell-width c) :spacer)
                         (write-string (if (string= (tp:cell-text c) "") " " (tp:cell-text c))
                                       s))))))))
