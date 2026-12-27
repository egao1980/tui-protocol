(in-package #:tui-protocol/widgets)

;;; ------------------------------------------------------------------
;;; text-input: the multi-line prompt editor of a coding-agent CLI.
;;;
;;; The buffer is a list of lines; the cursor is (row, col) where COL is a
;;; character index into the line and always sits on a cluster boundary (a
;;; cluster is a base character plus the zero-width characters after it).
;;; Display columns come from TP:CHAR-WIDTH.
;;;
;;; Keys (focused; :PRESS or :REPEAT):
;;;   text, no :CTRL/:ALT/:SUPER     insert the text
;;;   Enter                          submit; but after a "\" the backslash
;;;                                  becomes a newline; empty buffer: nothing
;;;   Alt+Enter, Shift+Enter,        insert a newline
;;;   Ctrl+Enter, Ctrl+J             (Shift+Enter only reaches us from
;;;                                  terminals that report it: CSI-u)
;;;   Backspace / Delete             delete the cluster before / at the
;;;                                  cursor, joining lines at the edges
;;;   Left / Right                   one cluster, crossing line ends
;;;   Ctrl or Alt + Left / Right,    word left / right (word char:
;;;   Alt+B / Alt+F                  ALPHANUMERICP or _); at a line edge,
;;;                                  to the previous end / next start
;;;   Home, Ctrl+A / End, Ctrl+E     line start / end
;;;   Up / Down                      previous / next line, same display
;;;                                  column or the nearest boundary left of
;;;                                  it; on the first / last row: history
;;;   Ctrl+K / Ctrl+U                kill to line end (at the end: join the
;;;                                  next line) / to line start
;;;   Ctrl+W                         delete the word before the cursor
;;;   Ctrl+G                         EDIT-EVENT with the value
;;;   Escape                         close the completion menu, else
;;;                                  CANCEL-EVENT (buffer kept)
;;;   Tab                            complete (below)
;;;   Shift + a motion key above     extend the selection; Up / Down then stay
;;;                                  in the text (its start / end)
;;;   Ctrl+Z / Ctrl+Y, Ctrl+Shift+Z  undo / redo
;;; Selection: a motion without Shift drops it, Left / Right go to its start /
;;; end. Text, a paste, a newline replace it; Backspace, Delete and the kill
;;; keys delete it. Enter submits the whole buffer.
;;; Undo: characters typed one after another are one step, any other edit is
;;; one; (SETF TEXT-INPUT-VALUE), submit and a history recall start anew.
;;; Paste: one insert at the cursor; CRLF and CR become LF, Tab becomes four
;;; spaces, other control characters are dropped; never submits.
;;;
;;; History (oldest first): Up on the first row recalls the previous entry
;;; (saving the draft on the first step), Down on the last row the next one,
;;; and past the newest restores the draft. A recalled entry puts the cursor
;;; at its end. Any edit ends browsing. Submit appends the value unless it
;;; equals the newest entry, clears the buffer and ends browsing.
;;;
;;; Completion (for @ mentions): the TOKEN is the text of the cursor's line
;;; from after the last space or tab before the cursor up to the cursor.
;;; COMPLETION-FUNCTION takes the token and returns candidate strings (each
;;; replaces the whole token) or NIL.
;;;   - After typed text, when the token starts with one of
;;;     COMPLETION-TRIGGERS, the function is called and the menu opens on a
;;;     non-NIL result with the first candidate selected.
;;;   - While the menu is open, every insert or delete calls it again; NIL
;;;     closes the menu; the function is called at most once per edit.
;;;     Up / Down move the selection (wrapping). Tab or
;;;     Enter accept: the token becomes the candidate, the menu closes and
;;;     does not reopen until the next typed text. Escape closes it. Left,
;;;     Right, Home, End close it and move.
;;;   - Tab with the menu closed calls the function on the token: one
;;;     candidate is accepted at once, several open the menu, NIL does
;;;     nothing. Without a function, Tab does nothing.
;;;
;;; View on a W x H canvas, prompt width PW, text width TW = W - PW:
;;;   - The prompt sits at column 0 of the first row; every other row starts
;;;     at column PW. Each line wraps by cells at TW (whole clusters; a wide
;;;     character that does not fit moves to the next row). A cursor at the
;;;     end of a line that exactly fills its last row is drawn at column 0
;;;     of one extra row.
;;;   - The cursor cell gets the inverse attribute added (on a wide
;;;     character, both of its cells); unfocused, no cursor is drawn.
;;;   - An empty buffer with a placeholder shows it after the prompt, faint,
;;;     with the cursor on its first cell.
;;;   - With the menu open it takes K = min(candidates, COMPLETION-MAX-ITEMS,
;;;     H - 1) rows; the text gets R = H - K. The menu rows come right after
;;;     the last text row drawn, from column 0: "> " before the selected
;;;     candidate, "  " before the others (truncated to W), a window of K
;;;     candidates from top = clamp(selected - K + 1, 0, candidates - K).
;;;   - Without the menu R = H. When the text has more rows than R, the
;;;     window shows rows [top, top + R) with
;;;     top = clamp(cursor-row - R + 1, 0, rows - R).

(defclass text-input (widget)
  ((prompt :initarg :prompt :initform "> " :accessor text-input-prompt)
   (placeholder :initarg :placeholder :initform nil :accessor text-input-placeholder)
   (history :initarg :history :initform '() :accessor text-input-history
            :documentation "Submitted values, oldest first.")
   (completion-function :initarg :completion-function :initform nil
                        :accessor text-input-completion-function)
   (completion-triggers :initarg :completion-triggers :initform '("@")
                        :accessor text-input-completion-triggers)
   (completion-max-items :initarg :completion-max-items :initform 5
                         :accessor text-input-completion-max-items)
   (initial-value :initarg :value :initform "")
   ;; Buffer and cursor. ROW indexes LINES; COL is a character index into
   ;; that line on a cluster boundary.
   (lines :initform (list "") :type list)
   (row :initform 0 :type (integer 0))
   (col :initform 0 :type (integer 0))
   ;; History browsing: index into HISTORY, or NIL; DRAFT is the buffer
   ;; saved on the first step.
   (browse :initform nil)
   (draft :initform "")
   ;; Completion menu: candidates (NIL = closed) and the selected index.
   (candidates :initform '())
   (cindex :initform 0)
   ;; The other end of the selection, a place (ROW . COL), or NIL.
   (anchor :initform nil)
   ;; Undo: buffers to go back to and to go on to, newest first; TYPING is
   ;; the place after the last typed character while a run of typing goes on.
   (steps :initform '())
   (undone :initform '())
   (typing :initform nil)
   ;; Per-message flags: the buffer was edited / the edit was typed text.
   (edited :initform nil)
   (typed :initform nil))
  (:documentation "Multi-line input with history, paste, wide characters and
a completion hook. :VALUE is the initial text (cursor at its end)."))

(defmethod initialize-instance :after ((input text-input) &key)
  (%load input (slot-value input 'initial-value)))

;;; ------------------------------------------------------------------
;;; Text helpers

(defun %split-lines (string)
  "STRING split at #\\Newline (\"\" → (\"\"))."
  (loop for start = 0 then (1+ end)
        for end = (position #\Newline string :start start)
        collect (subseq string start end)
        while end))

(defun %normalize-newlines (string)
  "CRLF and CR → LF."
  (with-output-to-string (out)
    (let ((n (length string)))
      (do ((i 0 (1+ i))) ((>= i n))
        (let ((ch (char string i)))
          (if (char= ch #\Return)
              (progn (write-char #\Newline out)
                     (when (and (< (1+ i) n) (char= (char string (1+ i)) #\Newline))
                       (incf i)))
              (write-char ch out)))))))

(defun %clean-text (string)
  "Text to insert: CRLF / CR → LF, Tab → four spaces, other control
characters dropped."
  (with-output-to-string (out)
    (loop for ch across (%normalize-newlines string)
          for code = (char-code ch)
          do (cond ((char= ch #\Newline) (write-char ch out))
                   ((char= ch #\Tab) (write-string "    " out))
                   ((or (< code 32) (<= 127 code 159)))
                   (t (write-char ch out))))))

(defun %word-char-p (char)
  (or (alphanumericp char) (char= char #\_)))

(defun %line-cells (input line start end)
  "The cells LINE[START, END) takes when START is drawn right after the prompt."
  (tui:text-width line :start start :end end :tab-width (widget-tab-width input)
                       :column (tp:string-width (text-input-prompt input))))

(defun %column-index (input line column)
  "The largest cluster boundary in LINE whose prefix is at most COLUMN cells."
  (%fit-end line 0 (length line) column :tab-width (widget-tab-width input)
                                        :column (tp:string-width (text-input-prompt input))))

;;; ------------------------------------------------------------------
;;; Accessors

(defun text-input-value (input)
  "The buffer as one string, lines joined with #\\Newline."
  (format nil "~{~A~^~%~}" (slot-value input 'lines)))

(defun %load (input string)
  "Replace the buffer without counting as an edit (history recall, clear
after submit); the cursor goes to the end, the menu closes, undo starts anew."
  (with-slots (lines row col anchor steps undone typing) input
    (setf lines (%split-lines (%normalize-newlines string))
          row (1- (length lines))
          col (length (car (last lines)))
          anchor nil steps '() undone '() typing nil))
  (%close-menu input))

(defun (setf text-input-value) (string input)
  "Replace the buffer (CRLF / CR become LF); the cursor goes to the end,
browsing and completion end, and there is nothing to undo."
  (check-type string string)
  (%load input string)
  (setf (slot-value input 'browse) nil)
  string)

(defun text-input-lines (input)
  "The buffer's lines (at least one, possibly \"\")."
  (copy-list (slot-value input 'lines)))

(defun text-input-cursor (input)
  "→ (values row col): line index and character index in that line."
  (values (slot-value input 'row) (slot-value input 'col)))

(defun %line (input &optional (row (slot-value input 'row)))
  (nth row (slot-value input 'lines)))

(defun %last-row (input)
  (1- (length (slot-value input 'lines))))

;;; ------------------------------------------------------------------
;;; Places, the selection, undo

(defun %index (input row col)
  "The character index of (ROW, COL) in the value."
  (loop for line in (slot-value input 'lines)
        repeat row
        sum (1+ (length line)) into before
        finally (return (+ before col))))

(defun %nearest-boundary (line index)
  "The cluster boundary of LINE nearest INDEX, of two the first."
  (if (< 0 index (length line))
      (let* ((bounds (%bounds line))
             (before (%cluster-start line (1+ index) bounds))
             (after (if (= before index)
                        index
                        (%cluster-end line before (length line) bounds))))
        (if (<= (- index before) (- after index)) before after))
      index))

(defun %boundary-from (line index)
  "The first cluster boundary of LINE at or after INDEX."
  (if (< 0 index (length line))
      (%cluster-end line (1- index) (length line) (%bounds line))
      index))

(defun %place (input index)
  "The place (ROW . COL) nearest INDEX of the value where the cursor can stand."
  (loop with last = (%last-row input)
        for line in (slot-value input 'lines)
        for row from 0
        for rest = index then (- rest size)
        for size = (1+ (length line))
        when (< rest size)
          return (cons row (%nearest-boundary line rest))
        when (= row last)
          return (cons row (length line))))

(defun %range (input)
  "(values r0 c0 r1 c1) of the selected text, in text order, or NIL."
  (with-slots (anchor row col) input
    (when anchor
      (destructuring-bind (r . c) anchor
        (cond ((or (< r row) (and (= r row) (< c col))) (values r c row col))
              ((and (= r row) (= c col)) nil)
              (t (values row col r c)))))))

(defun text-input-selection (input)
  "→ (values anchor caret): where the selection began and where the cursor is,
as character indices of the value; a line end counts as one character. Equal
when nothing is selected."
  (with-slots (row col anchor) input
    (let ((caret (%index input row col)))
      (values (if anchor (%index input (car anchor) (cdr anchor)) caret)
              caret))))

(defun text-input-select (input anchor &optional (caret anchor))
  "Select from ANCHOR to CARET, character indices of the value; the cursor
stands at CARET. Only ANCHOR: nothing is selected. An index past the end is the
end, one inside a cluster goes to the nearest boundary. → INPUT."
  (check-type anchor (integer 0))
  (check-type caret (integer 0))
  (let ((from (%place input anchor))
        (to (%place input caret)))
    (%close-menu input)
    (%move-to input (car to) (cdr to))
    (setf (slot-value input 'anchor) (and (not (equal from to)) from)))
  input)

(defconstant +undo-steps+ 1000 "The most steps of undo kept.")

(defun %snapshot (input)
  (with-slots (lines row col anchor) input
    (list lines row col anchor)))

(defun %note-step (input)
  "The buffer is about to be edited: a step to take back, unless the edit goes
on with a run of typing."
  (with-slots (steps undone typing typed row col) input
    (unless (and typed (equal typing (cons row col)) (not (%range input)))
      (push (%snapshot input) steps)
      (when (> (length steps) +undo-steps+)
        (setf steps (subseq steps 0 +undo-steps+))))
    (setf undone '())))

(defun %restore (input snapshot)
  (with-slots (lines row col anchor typing browse) input
    (setf (values lines row col anchor) (values-list snapshot)
          typing nil browse nil))
  (%close-menu input))

(defun text-input-undo (input)
  "Take the last edit back, with the cursor and the selection as they were
before it. Characters typed one after another are one edit. → true when there
was one."
  (with-slots (steps undone) input
    (when steps
      (push (%snapshot input) undone)
      (%restore input (pop steps))
      t)))

(defun text-input-redo (input)
  "Do again what TEXT-INPUT-UNDO took back last; an edit in between ends that.
→ true when there was something."
  (with-slots (steps undone) input
    (when undone
      (push (%snapshot input) steps)
      (%restore input (pop undone))
      t)))

(defun text-input-cursor-column (input)
  "The cursor's display column in its line, before wrapping (wide = 2,
combining = 0, a tab as drawn after the prompt)."
  (%line-cells input (%line input) 0 (slot-value input 'col)))

(defun text-input-completing-p (input)
  "True while the completion menu is open."
  (and (slot-value input 'candidates) t))

(defun text-input-completion-candidates (input)
  "The open menu's candidates, NIL when closed."
  (slot-value input 'candidates))

(defun text-input-completion-index (input)
  "Index of the selected candidate, NIL when closed."
  (and (slot-value input 'candidates) (slot-value input 'cindex)))

;;; ------------------------------------------------------------------
;;; Editing. %EDIT is the only writer of the buffer as an edit: it ends
;;; history browsing and flags the message as edited, and %AFTER-EDIT then
;;; runs the completion query at most once per message.

(defun %edit (input r0 c0 r1 c1 new)
  "Replace the text from (R0, C0) to (R1, C1) with NEW (which may hold
newlines); the cursor goes after NEW, or after the character that the end of
NEW is now a part of; nothing is selected."
  (%note-step input)
  (with-slots (lines row col browse edited typed anchor typing) input
    (let* ((before (subseq (nth r0 lines) 0 c0))
           (after (subseq (nth r1 lines) c1))
           (pieces (%split-lines new))
           (n (length pieces))
           (last-piece (car (last pieces)))
           (new-lines (if (= n 1)
                          (list (concatenate 'string before last-piece after))
                          (append (list (concatenate 'string before (first pieces)))
                                  (subseq pieces 1 (1- n))
                                  (list (concatenate 'string last-piece after))))))
      (setf lines (append (subseq lines 0 r0) new-lines (nthcdr (1+ r1) lines))
            row (+ r0 n -1)
            col (%boundary-from (car (last new-lines))
                                (if (= n 1) (+ c0 (length last-piece)) (length last-piece)))
            browse nil
            anchor nil
            typing (and typed (cons row col))
            edited t))))

(defun %insert (input string)
  "STRING in place of the selection, or at the cursor."
  (multiple-value-bind (r0 c0 r1 c1) (%range input)
    (cond (r0 (%edit input r0 c0 r1 c1 string))
          ((plusp (length string))
           (multiple-value-bind (r c) (text-input-cursor input)
             (%edit input r c r c string))))))

(defun %after-edit (input)
  "Completion after a message: one re-query while the menu is open, or one
query after typed text whose token starts with a trigger."
  (with-slots (edited typed candidates completion-function) input
    (when (and edited completion-function)
      (cond (candidates (%query input))
            ((and typed (%triggered-p input)) (%query input))))
    (setf edited nil typed nil)))

(defun text-input-insert (input string)
  "Insert STRING as a paste would: in place of the selection, or at the cursor;
one step of undo. An empty STRING deletes the selection. → INPUT."
  (check-type string string)
  (setf (slot-value input 'edited) nil (slot-value input 'typed) nil)
  (%insert input (%clean-text string))
  (%after-edit input)
  input)

;;; Positions

(defun %prev-position (input)
  "(values row col) one cluster before the cursor, or NIL at the start."
  (with-slots (row col) input
    (cond ((> col 0) (values row (%cluster-start (%line input) col)))
          ((> row 0) (values (1- row) (length (%line input (1- row)))))
          (t nil))))

(defun %next-position (input)
  "(values row col) one cluster after the cursor, or NIL at the end."
  (with-slots (row col) input
    (let ((line (%line input)))
      (cond ((< col (length line)) (values row (%cluster-end line col)))
            ((< row (%last-row input)) (values (1+ row) 0))
            (t nil)))))

(defun %word-left-position (input)
  (with-slots (row col) input
    (if (zerop col)
        (if (> row 0)
            (values (1- row) (length (%line input (1- row))))
            (values row col))
        (let* ((line (%line input)) (i col) (bounds (%bounds line)))
          (flet ((back (word)
                   ;; over the clusters that are of a WORD, or that are not
                   (loop while (plusp i)
                         do (let ((start (%cluster-start line i bounds)))
                              (if (eq word (and (%word-char-p (char line start)) t))
                                  (setf i start)
                                  (return))))))
            (back nil)
            (back t))
          (values row i)))))

(defun %word-right-position (input)
  (with-slots (row col) input
    (let* ((line (%line input)) (n (length line)))
      (if (= col n)
          (if (< row (%last-row input))
              (values (1+ row) 0)
              (values row col))
          (let ((i col) (bounds (%bounds line)))
            (loop while (and (< i n) (not (%word-char-p (char line i))))
                  do (setf i (%cluster-end line i n bounds)))
            (loop while (and (< i n) (%word-char-p (char line i)))
                  do (setf i (%cluster-end line i n bounds)))
            (values row i))))))

(defun %move-to (input r c)
  (when r
    (setf (slot-value input 'row) r (slot-value input 'col) c))
  (setf (slot-value input 'typing) nil))

(defun %hold (input shift)
  "Before a motion: with SHIFT the selection starts here unless there is one;
without, there is none."
  (with-slots (anchor row col) input
    (setf anchor (and shift (or anchor (cons row col))))))

(defun %delete-to (input r &optional c)
  "Delete between the cursor and (R, C), either side."
  (when r
    (with-slots (row col) input
      (if (or (< r row) (and (= r row) (< c col)))
          (%edit input r c row col "")
          (unless (and (= r row) (= c col))
            (%edit input row col r c ""))))))

;;; History

(defun %history-step (input direction)
  "DIRECTION -1 recalls an older entry, +1 a newer one (past the newest: the
draft). → true when it acted."
  (with-slots (history browse draft) input
    (let ((n (length history)))
      (cond ((minusp direction)
             (when (plusp n)
               (if browse
                   (setf browse (max 0 (1- browse)))
                   (setf draft (text-input-value input) browse (1- n)))
               (%load input (nth browse history))
               t))
            (browse
             (incf browse)
             (if (>= browse n)
                 (progn (setf browse nil) (%load input draft))
                 (%load input (nth browse history)))
             t)))))

(defun %vertical (input delta &optional shift)
  (%hold input shift)
  (with-slots (row) input
    (let ((target (+ row delta)))
      (cond ((<= 0 target (%last-row input))
             (let ((column (text-input-cursor-column input)))
               (%close-menu input)
               (%move-to input target (%column-index input (%line input target) column))))
            ;; a selection stays in the text: to its start or its end
            (shift (if (minusp delta)
                       (%move-to input 0 0)
                       (%move-to input row (length (%line input)))))
            (t (%history-step input delta))))))

(defun %submit (input)
  (let ((value (text-input-value input)))
    (with-slots (history browse) input
      (unless (equal value (car (last history)))
        (setf history (append history (list value))))
      (%load input "")
      (setf browse nil))
    (make-submit-event :widget input :text value)))

;;; Completion

(defun %token-start (input)
  (let ((line (%line input)) (col (slot-value input 'col)))
    (1+ (or (position-if (lambda (ch) (member ch '(#\Space #\Tab))) line
                         :end col :from-end t)
            -1))))

(defun %token (input)
  (subseq (%line input) (%token-start input) (slot-value input 'col)))

(defun %triggered-p (input)
  (let ((token (%token input)))
    (some (lambda (trigger)
            (and (<= (length trigger) (length token))
                 (string= trigger token :end2 (length trigger))))
          (text-input-completion-triggers input))))

(defun %close-menu (input)
  (setf (slot-value input 'candidates) '() (slot-value input 'cindex) 0))

(defun %query (input)
  "Call the completion function on the token (its errors propagate); open
the menu on a non-NIL result, else close it."
  (let ((found (funcall (text-input-completion-function input) (%token input))))
    (if found
        (setf (slot-value input 'candidates) (copy-list found)
              (slot-value input 'cindex) 0)
        (%close-menu input))
    found))

(defun text-input-refresh-completion (input)
  "Ask the completion function again, for candidates that arrived after the
user typed: when the menu is open (the selected candidate stays selected if it
is still there), or the token at the cursor starts with a trigger. Otherwise
nothing. → the candidates, or NIL."
  (with-slots (candidates cindex completion-function) input
    (when (and completion-function (or candidates (%triggered-p input)))
      (let* ((selected (and candidates (nth cindex candidates)))
             (found (%query input))
             (index (and selected (position selected found :test #'string=))))
        (when index (setf cindex index))
        found))))

(defun %replace-token (input candidate)
  (%close-menu input)
  (with-slots (row col) input
    (%edit input row (%token-start input) row col candidate)))

(defun %accept (input)
  (with-slots (candidates cindex) input
    (%replace-token input (nth cindex candidates))))

(defun %tab-complete (input)
  (when (text-input-completion-function input)
    (let ((found (%query input)))
      (when (and found (null (rest found)))
        (%replace-token input (first found))))))

(defun %menu-step (input delta)
  (with-slots (candidates cindex) input
    (setf cindex (mod (+ cindex delta) (length candidates)))))

;;; ------------------------------------------------------------------
;;; Keys

(defun %key (input message)
  "Act on a live key MESSAGE. → an event or NIL."
  (let* ((key (tui:key-message-key message))
         (mods (tui:key-message-modifiers message))
         (ctrl (member :ctrl mods))
         (alt (member :alt mods))
         (shift (member :shift mods))
         (plain (null (intersection mods '(:ctrl :alt :super))))
         (bare (null (intersection mods '(:ctrl :alt :shift :super))))
         (menu (slot-value input 'candidates)))
    (flet ((move (function)
             (%close-menu input)
             (%hold input shift)
             (multiple-value-bind (r c) (funcall function input)
               (%move-to input r c))
             nil)
           (leave (edge function)
             ;; without Shift a selection is left at its EDGE
             (multiple-value-bind (r0 c0 r1 c1) (%range input)
               (cond ((or shift (null r0)) function)
                     ((eq edge :start) (lambda (in) (declare (ignore in)) (values r0 c0)))
                     (t (lambda (in) (declare (ignore in)) (values r1 c1))))))
           (kill (function)
             ;; the selection, or what is between the cursor and FUNCTION's place
             (if (%range input)
                 (%insert input "")
                 (multiple-value-call #'%delete-to input (funcall function input)))
             nil))
      (cond
        ((eq key :enter)
         (with-slots (row col) input
           (cond ((not bare) (%insert input (string #\Newline)) nil)
                 (menu (%accept input) nil)
                 ((and (> col 0) (char= #\\ (char (%line input) (1- col)))
                       (not (%range input)))
                  (%edit input row (1- col) row col (string #\Newline))
                  nil)
                 ((string= "" (text-input-value input)) nil)
                 (t (%submit input)))))
        ((and ctrl (eq key :j)) (%insert input (string #\Newline)) nil)
        ((eq key :tab) (if menu (%accept input) (%tab-complete input)) nil)
        ((eq key :escape)
         (if menu
             (progn (%close-menu input) nil)
             (make-cancel-event :widget input)))
        ((and menu (eq key :arrow-up)) (%menu-step input -1) nil)
        ((and menu (eq key :arrow-down)) (%menu-step input 1) nil)
        ((or (and (eq key :arrow-left) (or ctrl alt)) (and alt (eq key :b)))
         (move #'%word-left-position))
        ((or (and (eq key :arrow-right) (or ctrl alt)) (and alt (eq key :f)))
         (move #'%word-right-position))
        ((eq key :arrow-left) (move (leave :start #'%prev-position)))
        ((eq key :arrow-right) (move (leave :end #'%next-position)))
        ((or (eq key :home) (and ctrl (eq key :a)))
         (move (lambda (in) (values (slot-value in 'row) 0))))
        ((or (eq key :end) (and ctrl (eq key :e)))
         (move (lambda (in) (values (slot-value in 'row) (length (%line in))))))
        ((eq key :arrow-up) (%vertical input -1 shift) nil)
        ((eq key :arrow-down) (%vertical input 1 shift) nil)
        ((or (eq key :backspace) (and ctrl (eq key :h))) (kill #'%prev-position))
        ((eq key :delete) (kill #'%next-position))
        ((and ctrl (eq key :k))
         (kill (lambda (in)
                 (with-slots (row col) in
                   (if (< col (length (%line in)))
                       (values row (length (%line in)))
                       (%next-position in))))))
        ((and ctrl (eq key :u)) (kill (lambda (in) (values (slot-value in 'row) 0))))
        ((and ctrl (eq key :w)) (kill #'%word-left-position))
        ((and ctrl (eq key :z)) (if shift (text-input-redo input) (text-input-undo input)) nil)
        ((and ctrl (eq key :y)) (text-input-redo input) nil)
        ((and ctrl (eq key :g)) (make-edit-event :widget input :text (text-input-value input)))
        ((and plain (tui:key-message-text message))
         (let ((text (%clean-text (tui:key-message-text message))))
           (when (plusp (length text))
             (setf (slot-value input 'typed) t)
             (%insert input text)))
         nil)
        (t nil)))))

(defmethod widget-update ((input text-input) message)
  (setf (slot-value input 'edited) nil (slot-value input 'typed) nil)
  (let ((event (typecase message
                 (tui:paste-message
                  (%insert input (%clean-text (tui:paste-message-text message)))
                  nil)
                 (tui:key-message (%key input message))
                 (t nil))))
    (%after-edit input)
    (values input nil event)))

;;; ------------------------------------------------------------------
;;; View

(defun %mark-cell (canvas x y &key (inverse t) underline)
  "Add the INVERSE or the UNDERLINE attribute to the cell at X, Y (and to a wide
cell's spacer)."
  (when (and (< -1 x (tui:canvas-cols canvas)) (< -1 y (tui:canvas-rows canvas)))
    (let* ((old (tui:canvas-cell canvas x y))
           (style (tp:copy-style (tp:cell-style old))))
      (when inverse (setf (tp:style-inverse style) t))
      (when underline (setf (tp:style-underline style) :single))
      (setf (tui:canvas-cell canvas x y)
            (tp:make-cell :text (tp:cell-text old) :width (tp:cell-width old) :style style))
      (when (eq :wide (tp:cell-width old))
        (%mark-cell canvas (1+ x) y :inverse inverse :underline underline)))))

(defun %caret-cells (input)
  "The cells the cursor covers: all of a character of several code points."
  (with-slots (col) input
    (let* ((line (%line input))
           (end (if (< col (length line)) (%cluster-end line col) col)))
      (if (< (1+ col) end)
          (max 1 (tui:text-width line :start col :end end))
          1))))

(defun %draw-selection (input canvas range x y row)
  "Invert what RANGE (as %RANGE gives it, a list) has of the visual ROW (line
start end line-index), drawn at X, Y."
  (destructuring-bind (line start end index) row
    (destructuring-bind (r0 c0 r1 c1) range
      (when (<= r0 index r1)
        (let ((from (max start (if (= index r0) c0 0)))
              (to (min end (if (= index r1) c1 (length line)))))
          (when (< from to)
            (loop for cell from (%line-cells input line start from)
                    below (%line-cells input line start to)
                  do (%mark-cell canvas (+ x cell) y))))))))

(defun %clamp (value low high)
  (max low (min value high)))

(defun %faint-runs (runs)
  (mapcar (lambda (run)
            (%make-text-run (text-run-text run)
                            (let ((s (tp:copy-style (text-run-style run))))
                              (setf (tp:style-faint s) t)
                              s)))
          (as-runs runs)))

(defmethod widget-view ((input text-input) canvas)
  (let ((w (tui:canvas-cols canvas))
        (h (tui:canvas-rows canvas)))
    (setf (widget-width input) w (widget-height input) h)
    (when (or (zerop w) (zerop h))
      (return-from widget-view nil))
    (let* ((prompt (text-input-prompt input))
           (pw (tp:string-width prompt))
           (tw (max 1 (- w pw)))
           (rows '())                   ; (line start end), reversed while built
           (count 0)
           (cursor-row 0)
           (cursor-x pw))
      (multiple-value-bind (crow ccol) (text-input-cursor input)
        (loop for line in (slot-value input 'lines)
              for li from 0
              do (let ((ranges (%break-ranges line 0 (length line) tw :words nil :column pw
                                                                      :tab-width (widget-tab-width input))))
                   (loop for ((start . end) . more) on ranges
                         do (push (list line start end li) rows)
                            (when (and (= li crow)
                                       (or (< ccol end) (and (null more) (= ccol end)))
                                       (<= start ccol))
                              (if (and (null more) (= ccol end) (< start end)
                                       (<= tw (%line-cells input line start end)))
                                  ;; A full last row: the cursor goes on an extra row.
                                  (progn (incf count)
                                         (push (list line end end li) rows)
                                         (setf cursor-row count cursor-x pw))
                                  (setf cursor-row count
                                        cursor-x (+ pw (%line-cells input line start ccol)))))
                            (incf count)))))
      (setf rows (coerce (nreverse rows) 'vector))
      (let* ((n (length rows))
             (candidates (slot-value input 'candidates))
             (k (if candidates
                    (max 0 (min (length candidates) (text-input-completion-max-items input)
                                (1- h)))
                    0))
             (r (- h k))
             (top (%clamp (- cursor-row r -1) 0 (max 0 (- n r))))
             (shown (min r (- n top)))
             (range (and (widget-focused-p input) (%range input)
                         (multiple-value-list (%range input)))))
        (when (zerop top)
          (tui:draw-text canvas 0 0 prompt))
        (loop for i from top below (+ top shown)
              for (line start end) = (aref rows i)
              do (tui:draw-text canvas pw (- i top) (subseq line start end))
                 (when range
                   (%draw-selection input canvas range pw (- i top) (aref rows i))))
        (let ((placeholder (text-input-placeholder input)))
          (when (and placeholder (zerop top)
                     (equal '("") (slot-value input 'lines)))
            (draw-runs canvas pw 0 (%faint-runs placeholder))))
        (when (and (widget-focused-p input) (<= top cursor-row) (< cursor-row (+ top r)))
          ;; beside a selection the caret is underlined, so both ends can be told
          (loop for x from cursor-x repeat (%caret-cells input)
                          do (%mark-cell canvas x (- cursor-row top)
                                         :inverse (not range) :underline range)))
        (when (plusp k)
          (let* ((index (slot-value input 'cindex))
                 (mtop (%clamp (- index k -1) 0 (- (length candidates) k))))
            (loop for j below k
                  for ci = (+ mtop j)
                  do (draw-runs canvas 0 (+ shown j)
                                (truncate-runs (concatenate 'string
                                                            (if (= ci index) "> " "  ")
                                                            (nth ci candidates))
                                               w :tab-width (widget-tab-width input))))))))))
