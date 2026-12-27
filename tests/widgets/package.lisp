(defpackage #:tui-protocol/widgets/tests
  (:use #:cl #:rove #:rove-fixtures)
  (:local-nicknames (#:tui #:tui-protocol) (#:tp #:terminal-protocol)
                    (#:unicode #:unicode-protocol)
                    (#:w #:tui-protocol/widgets)))
(in-package #:tui-protocol/widgets/tests)

;;; Model level: build messages, call WIDGET-UPDATE / WIDGET-VIEW on a canvas,
;;; compare TUI:CANVAS-LINES and cell styles (exact, no threads). End to end,
;;; on a running terminal: tui-backend-terminal/widgets/tests.

(defun u (&rest parts)
  "Concatenate strings, characters and code points: (u \"e\" #x301) → é."
  (with-output-to-string (s)
    (dolist (p parts)
      (etypecase p
        (string (write-string p s))
        (character (write-char p s))
        (integer (write-char (code-char p) s))))))

;;; ------------------------------------------------------------------
;;; Model level

(defun key (name &rest modifiers)
  "A key press without text: (key :enter :alt)."
  (tui:make-key-message :key name :modifiers modifiers))

(defun chars (string)
  "Key messages for typing STRING, as tui-type would send them."
  (loop for ch across string
        collect (multiple-value-bind (k shifted) (tui:char-key ch)
                  (tui:make-key-message :key k :text (string ch)
                                        :modifiers (when shifted '(:shift))))))

(defun paste (string) (tui:make-paste-message :text string))

(defun feed (widget &rest messages)
  "Send MESSAGES (key messages, lists of them, or strings to type) to WIDGET.
→ (values widget events commands): the events and commands returned, in order."
  (let ((events '()) (commands '()))
    (dolist (m messages)
      (dolist (msg (cond ((stringp m) (chars m)) ((listp m) m) (t (list m))))
        (multiple-value-bind (wd command event) (w:widget-update widget msg)
          (setf widget wd)
          (when command (push command commands))
          (when event (push event events)))))
    (values widget (nreverse events) (nreverse commands))))

(defun draw (widget cols rows)
  "A fresh COLS × ROWS canvas with WIDGET drawn on it."
  (let ((canvas (tui:make-canvas cols rows)))
    (w:widget-view widget canvas)
    canvas))

(defun lines (widget cols rows)
  "WIDGET drawn on COLS × ROWS → TUI:CANVAS-LINES (all ROWS rows)."
  (tui:canvas-lines (draw widget cols rows)))

(defun cell-style (canvas x y) (tp:cell-style (tui:canvas-cell canvas x y)))

(defun inverse-cells (canvas)
  "(x y) of every cell with the inverse attribute, row by row."
  (loop for y below (tui:canvas-rows canvas)
        nconc (loop for x below (tui:canvas-cols canvas)
                    when (tp:style-inverse (cell-style canvas x y))
                      collect (list x y))))

(defun pad (rows lines)
  "LINES followed by \"\" up to ROWS rows."
  (append lines (make-list (max 0 (- rows (length lines))) :initial-element "")))
