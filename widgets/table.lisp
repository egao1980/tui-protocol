(in-package #:tui-protocol/widgets)

;;; ------------------------------------------------------------------
;;; Tables, laid out as rich.table does it (rich 15): the same column
;;; widths, wrapping, overflow and box characters for the same input at the
;;; same width (fixtures in tests/widgets/fixtures). Cells are plain text;
;;; the widget styles whole rows (header, borders). Not covered: column
;;; ratios, footers, row styles, vertical alignment other than rich's
;;; default (header bottom, body top), tab expansion.

(defparameter +table-boxes+
  '((:ascii . "+--+| |||-+|| |||-+||-+|| ||+--+")
    (:ascii2 . "+-++| ||+-++| ||+-+++-++| ||+-++")
    (:ascii-double-head . "+-++| ||+=++| ||+-+++-++| ||+-++")
    (:square . "┌─┬┐│ ││├─┼┤│ ││├─┼┤├─┼┤│ ││└─┴┘")
    (:square-double-head . "┌─┬┐│ ││╞═╪╡│ ││├─┼┤├─┼┤│ ││└─┴┘")
    (:minimal . "  ╷   │ ╶─┼╴  │ ╶─┼╴╶─┼╴  │   ╵ ")
    (:minimal-heavy-head . "  ╷   │ ╺━┿╸  │ ╶─┼╴╶─┼╴  │   ╵ ")
    (:minimal-double-head . "  ╷   │  ═╪   │  ─┼  ─┼   │   ╵ ")
    (:simple . "         ──          ──         ")
    (:simple-head . "         ──                     ")
    (:simple-heavy . "         ━━          ━━         ")
    (:horizontals . " ──      ──      ──  ──      ── ")
    (:rounded . "╭─┬╮│ ││├─┼┤│ ││├─┼┤├─┼┤│ ││╰─┴╯")
    (:heavy . "┏━┳┓┃ ┃┃┣━╋┫┃ ┃┃┣━╋┫┣━╋┫┃ ┃┃┗━┻┛")
    (:heavy-edge . "┏━┯┓┃ │┃┠─┼┨┃ │┃┠─┼┨┠─┼┨┃ │┃┗━┷┛")
    (:heavy-head . "┏━┳┓┃ ┃┃┡━╇┩│ ││├─┼┤├─┼┤│ ││└─┴┘")
    (:double . "╔═╦╗║ ║║╠═╬╣║ ║║╠═╬╣╠═╬╣║ ║║╚═╩╝")
    (:double-edge . "╔═╤╗║ │║╟─┼╢║ │║╟─┼╢╟─┼╢║ │║╚═╧╝")
    (:markdown . "    | |||-||| |||-|||-||| ||    "))
  "Box styles: 8 rows of 4 characters (rich.box order: top, head,
head_row, mid, row, foot_row, foot, bottom).")

(defparameter +plain-headed-boxes+
  '((:heavy-head . :square) (:square-double-head . :square)
    (:minimal-double-head . :minimal) (:minimal-heavy-head . :minimal)
    (:ascii-double-head . :ascii2))
  "The box used instead when the header is hidden.")

(defun table-box-names ()
  "The box style keywords."
  (mapcar #'car +table-boxes+))

(defun %box-char (box row col)
  (char (cdr (assoc box +table-boxes+)) (+ (* 4 row) col)))

;;; ------------------------------------------------------------------
;;; Columns and tables

(deftype table-justify () '(member :left :center :right))
(deftype table-overflow () '(member :ellipsis :fold :crop))

(deftype table-vertical () '(member :top :middle :bottom))

(defstruct (table-column (:constructor %make-table-column))
  (header "" :type (or string list))    ; cells: a string or a list of runs
  (footer "" :type (or string list))
  (justify :left :type table-justify)
  (vertical :top :type table-vertical)
  (no-wrap nil :type boolean)
  (overflow :ellipsis :type table-overflow)
  (width nil :type (or null (integer 0)))
  (min-width nil :type (or null (integer 0)))
  (max-width nil :type (or null (integer 0)))
  (ratio nil :type (or null (integer 0)))
  (cells '() :type list))

(defun make-table-column (&key (header "") (footer "") (justify :left) (vertical :top) no-wrap
                            (overflow :ellipsis) width min-width max-width ratio)
  "A column. HEADER and FOOTER are cells (see MAKE-TABLE). JUSTIFY :LEFT /
:CENTER / :RIGHT; VERTICAL :TOP / :MIDDLE / :BOTTOM places a body cell in a
higher row; OVERFLOW for words wider than the column: :ELLIPSIS (cut, ends in
\"…\"), :FOLD (split over lines), :CROP (cut). NO-WRAP keeps each line whole.
WIDTH fixes the content width; MIN-WIDTH / MAX-WIDTH bound it. RATIO: in an
EXPAND table, the column's share of the width the others leave."
  (%make-table-column :header (%cell header) :footer (%cell footer)
                      :justify justify :vertical vertical
                      :no-wrap (and no-wrap t) :overflow overflow
                      :width width :min-width min-width :max-width max-width :ratio ratio))

(defun %cell (x)
  "X as a cell: a string, or a list of runs."
  (cond ((stringp x) x)
        ((null x) "")
        ((or (text-run-p x) (consp x)) (as-runs x))
        (t (princ-to-string x))))

(defun %cell-text (x)
  "The text of %CELL X."
  (let ((cell (%cell x)))
    (if (stringp cell) cell (runs-string cell))))

(defun %no-tabs (cell)
  "CELL with tabs as spaces, stops every 8 cells from its own start."
  (cond ((consp cell) (expand-tabs cell))
        ((find #\Tab cell) (runs-string (expand-tabs cell)))
        (t cell)))

(defun %as-column (spec)
  (etypecase spec
    (table-column spec)
    (string (make-table-column :header spec))
    (cons (apply #'make-table-column :header (first spec) (rest spec)))))

(defclass table (widget)
  ((columns :initform '() :accessor table-columns)
   (row-count :initform 0 :accessor table-row-count)
   (box :initarg :box :initform :heavy-head :accessor table-box
        :documentation "A TABLE-BOX-NAMES keyword, or NIL for no lines.")
   (show-header :initarg :show-header :initform t :accessor table-show-header-p)
   (show-footer :initarg :show-footer :initform nil :accessor table-show-footer-p
                :documentation "A last row of the columns' footers.")
   (show-edge :initarg :show-edge :initform t :accessor table-show-edge-p)
   (show-lines :initarg :show-lines :initform nil :accessor table-show-lines-p
               :documentation "A rule between body rows.")
   (padding :initarg :padding :initform '(0 1) :accessor table-padding
            :documentation "Cell padding, CSS order: N, (V H) or (TOP RIGHT BOTTOM LEFT).")
   (pad-edge :initarg :pad-edge :initform t :accessor table-pad-edge-p)
   (collapse-padding :initarg :collapse-padding :initform nil
                     :accessor table-collapse-padding-p)
   (expand :initarg :expand :initform nil :accessor table-expand-p
           :documentation "Stretch the columns to the whole width.")
   (title :initarg :title :initform nil :accessor table-title)
   (caption :initarg :caption :initform nil :accessor table-caption)
   (header-style :initarg :header-style :initform (tp:make-style :bold t)
                 :accessor table-header-style)
   (footer-style :initarg :footer-style :initform (tp:make-style :bold t)
                 :accessor table-footer-style)
   (row-styles :initarg :row-styles :initform '() :accessor table-row-styles
               :documentation "Styles the body rows take in turn (zebra stripes).")
   (border-style :initarg :border-style :initform tp:+default-style+
                 :accessor table-border-style)
   (title-style :initarg :title-style :initform (tp:make-style :italic t)
                :accessor table-title-style)
   (offset :initarg :offset :initform 0 :accessor table-offset
           :documentation "First line drawn by WIDGET-VIEW; Up / Down / Page keys scroll."))
  (:documentation "Rows of text in columns, laid out like rich.table."))

(defmethod initialize-instance :after ((table table) &key columns rows)
  (let ((box (table-box table)))
    (unless (or (null box) (member box (table-box-names)))
      (error 'type-error :datum box :expected-type `(or null (member ,@(table-box-names))))))
  (dolist (c columns) (table-add-column table c))
  (dolist (r rows) (apply #'table-add-row table r)))

(defun make-table (&rest initargs &key columns rows box show-header show-footer show-edge
                                    show-lines padding pad-edge collapse-padding expand title
                                    caption header-style footer-style row-styles border-style
                                    title-style focused)
  "A TABLE. COLUMNS: header strings, (header . keys) lists or
TABLE-COLUMNs (keys as MAKE-TABLE-COLUMN). ROWS: lists of cells (strings,
runs, or anything PRINC shows). A run's style is laid over the style of its
row. BOX: a TABLE-BOX-NAMES keyword (default :HEAVY-HEAD) or NIL."
  (declare (ignore columns rows box show-header show-footer show-edge show-lines padding
                   pad-edge collapse-padding expand title caption header-style footer-style
                   row-styles border-style title-style focused))
  (apply #'make-instance 'table initargs))

(defun table-add-column (table column &rest keys)
  "Append COLUMN (a header, a column spec or a TABLE-COLUMN; KEYS as
MAKE-TABLE-COLUMN with a header). Existing rows get \"\". → TABLE."
  (let ((col (if keys (apply #'make-table-column :header column keys) (%as-column column))))
    (setf (table-column-cells col)
          (append (table-column-cells col)
                  (make-list (max 0 (- (table-row-count table) (length (table-column-cells col))))
                             :initial-element "")))
    (setf (table-columns table) (append (table-columns table) (list col))))
  table)

(defun table-add-row (table &rest cells)
  "Append a row. Missing cells are \"\"; extra cells add header-less
columns. → TABLE."
  (loop while (> (length cells) (length (table-columns table)))
        do (table-add-column table ""))
  (loop for col in (table-columns table)
        for rest = cells then (rest rest)
        do (setf (table-column-cells col)
                 (append (table-column-cells col) (list (%cell (first rest))))))
  (incf (table-row-count table))
  table)

(defun table-rows (table)
  "The body rows, as lists of cell strings."
  (let ((cols (mapcar #'table-column-cells (table-columns table))))
    (loop for i below (table-row-count table)
          collect (mapcar (lambda (c) (%cell-text (nth i c))) cols))))

;;; ------------------------------------------------------------------
;;; Text: rich's measuring, wrapping and justifying on plain strings.

(defun %white-p (ch)
  (member ch '(#\Space #\Tab #\Newline #\Return #\Page #.(code-char 11)
               #.(code-char #xa0) #.(code-char #x3000))))

(defun %split-on (string char)
  (loop for a = 0 then (1+ b)
        for b = (or (position char string :start a) (length string))
        collect (subseq string a b)
        while (< b (length string))))

(defun %words (string)
  "Whitespace-separated words."
  (loop with i = 0 and n = (length string)
        do (setf i (or (position-if-not #'%white-p string :start i) n))
        while (< i n)
        collect (let ((e (or (position-if #'%white-p string :start i) n)))
                  (prog1 (subseq string i e) (setf i e)))))

(defun %measure-text (string)
  "(min . max): widest word, widest line."
  (let* ((lines (%split-on string #\Newline))
         (lines (if (and lines (string= "" (car (last lines)))) (butlast lines) lines))
         (mx (loop for l in lines maximize (tp:string-width l)))
         (words (%words string)))
    (cons (if words (loop for w in words maximize (tp:string-width w)) mx) mx)))

(defun %spaces (n) (make-string (max 0 n) :initial-element #\Space))

(defun %set-cell-size (string total)
  "rich.cells.set_cell_size: STRING padded or cut to exactly TOTAL cells
(a wide character cut in half leaves a space)."
  (let ((n (length string)))
    (if (every (lambda (c) (= 1 (tp:char-width c))) string)
        (if (< n total)
            (concatenate 'string string (%spaces (- total n)))
            (subseq string 0 (if (minusp total) (max 0 (+ n total)) total)))
        (if (<= total 0)
            ""
            (let ((w (tp:string-width string)))
              (if (<= w total)
                  (concatenate 'string string (%spaces (- total w)))
                  (let* ((e (%fit-end string 0 n total))
                         (kept (subseq string 0 e)))
                    (concatenate 'string kept (%spaces (- total (tp:string-width kept)))))))))))

(defun %truncate (string width overflow &optional pad)
  (let* ((len (tp:string-width string))
         (s (cond ((<= len width) string)
                  ((eq overflow :ellipsis)
                   (concatenate 'string (%set-cell-size string (1- width)) "…"))
                  (t (%set-cell-size string width)))))
    (if (and pad (< len width))
        (concatenate 'string s (%spaces (- width len)))
        s)))

(defun %chop-cells (string width)
  "Pieces of STRING of at most WIDTH cells (rich.cells.chop_cells)."
  (let* ((pieces '()) (size 0) (offset 0) (i 0) (n (length string))
         (bounds (%bounds string)))
    (loop while (< i n)
          do (let* ((e (%cluster-end string i n bounds))
                    (w (tp:string-width string :start i :end e)))
               (when (> (+ size w) width)
                 (push (subseq string offset i) pieces)
                 (setf offset i size 0))
               (incf size w)
               (setf i e)))
    (when (plusp size) (push (subseq string offset) pieces))
    (nreverse pieces)))

(defun %divide-line (string width fold)
  "Break offsets for STRING at WIDTH (rich._wrap.divide_line)."
  (let ((breaks '()) (offset 0) (pos 0) (n (length string)))
    (loop
      (let* ((s (or (position-if-not #'%white-p string :start pos) n)))
        (when (>= s n) (return))
        (let* ((word-end (or (position-if #'%white-p string :start s) n))
               (end (or (position-if-not #'%white-p string :start word-end) n))
               (start pos)
               (word (subseq string start end))
               (word-len (tp:string-width string :start start :end word-end)))
          (cond ((>= (- width offset) word-len)
                 (incf offset (tp:string-width word)))
                ((> word-len width)
                 (if fold
                     (loop for (line . more) on (%chop-cells word width)
                           do (when (/= start 0) (push start breaks))
                              (if more
                                  (incf start (length line))
                                  (setf offset (tp:string-width line))))
                     (progn (when (/= start 0) (push start breaks))
                            (setf offset (tp:string-width word)))))
                ((and (/= offset 0) (/= start 0))
                 (push start breaks)
                 (setf offset (tp:string-width word))))
          (setf pos end))))
    (nreverse breaks)))

(defun %rstrip (s) (string-right-trim '(#\Space #\Tab #\Newline #\Return) s))

(defun %styled-line (line lead runs text start end)
  "LINE as runs. After LEAD blanks it holds TEXT (= RUNS-STRING RUNS) from START,
not past END, then an ellipsis or padding: the text gets the styles of RUNS, an
ellipsis the style before it."
  (let* ((stop (or (mismatch line text :start1 lead :start2 start :end2 end) (length line)))
         (kept (%slice runs start (+ start (- stop lead))))
         (cut (and kept (< stop (length line)) (char= #\… (char line stop))))
         (rest (if cut (1+ stop) stop)))
    (flet ((plain (from to)
             (when (< from to) (list (%make-text-run (subseq line from to) tp:+default-style+)))))
      (append (plain 0 lead)
              kept
              (when cut (list (%make-text-run "…" (text-run-style (car (last kept))))))
              (plain rest (length line))))))

(defun %justify-line (piece width justify overflow)
  "PIECE padded or cut to WIDTH cells. → (values line leading-blanks)."
  (multiple-value-bind (line lead)
      (if (eq justify :left)
          (values (%truncate piece width overflow t) 0)
          (let* ((q (%truncate (%rstrip piece) width overflow))
                 (room (- width (tp:string-width q)))
                 (lead (if (eq justify :center) (floor room 2) room)))
            (values (concatenate 'string (%spaces lead) q (%spaces (- room lead))) lead)))
    (values (%set-cell-size (%truncate line width overflow) width) (max 0 lead))))

(defun %wrap-cell (cell width justify overflow no-wrap)
  "CELL as lines of exactly WIDTH cells (rich Text.wrap + render_lines pad):
strings, or lists of runs when CELL has runs."
  (let ((text (%cell-text cell)))
    (loop for line in (%split-on text #\Newline)
          for base = 0 then (+ base previous 1)
          for previous = (length line)
          nconc (loop for (a b) on (cons 0 (unless no-wrap
                                             (%divide-line line width (eq overflow :fold))))
                      collect (let ((p (subseq line a (or b (length line)))))
                                ;; rstrip_end: drop trailing blanks past WIDTH chars
                                (when (and (not no-wrap) (> (length p) width))
                                  (let ((ws (- (length p) (length (%rstrip p)))))
                                    (setf p (subseq p 0 (- (length p)
                                                           (min ws (- (length p) width)))))))
                                (multiple-value-bind (out lead)
                                    (%justify-line p width justify overflow)
                                  (if (stringp cell)
                                      out
                                      (%styled-line out lead cell text (+ base a)
                                                    (+ base a (length p))))))))))

;;; ------------------------------------------------------------------
;;; Layout (rich Table._calculate_column_widths and friends)

(defun %unpack-padding (pad)
  (etypecase pad
    (integer (list pad pad pad pad))
    (cons (ecase (length pad)
            (1 (list (first pad) (first pad) (first pad) (first pad)))
            (2 (list (first pad) (second pad) (first pad) (second pad)))
            (4 (copy-list pad))))))

(defun %cell-padding (table ci first-row last-row)
  "(top right bottom left) of a cell."
  (destructuring-bind (top right bottom left) (%unpack-padding (table-padding table))
    (let ((first-col (zerop ci))
          (last-col (= ci (1- (length (table-columns table))))))
      (when (table-collapse-padding-p table)
        (unless first-col (setf left (max 0 (- left right))))
        (unless last-row (setf bottom (max 0 (- top bottom)))))
      (unless (table-pad-edge-p table)
        (when first-col (setf left 0))
        (when last-col (setf right 0))
        (when first-row (setf top 0))
        (when last-row (setf bottom 0)))
      (list top right bottom left))))

(defun %padding-width (table ci)
  (destructuring-bind (top right bottom left) (%unpack-padding (table-padding table))
    (declare (ignore top bottom))
    (when (table-collapse-padding-p table)
      (setf left 0 right (abs (- left right))))
    (unless (table-pad-edge-p table)
      (when (zerop ci) (setf left 0))
      (when (= ci (1- (length (table-columns table)))) (setf right 0)))
    (+ left right)))

(defun %extra-width (table)
  (let ((box (table-box table)) (n (length (table-columns table))))
    (+ (if (and box (table-show-edge-p table)) 2 0)
       (if box (1- n) 0))))

(defun %column-cells (table ci)
  "(cell . padding) for each cell of column CI: header, body, footer."
  (let* ((col (nth ci (table-columns table)))
         (cells (append (when (table-show-header-p table) (list (table-column-header col)))
                        (table-column-cells col)
                        (when (table-show-footer-p table) (list (table-column-footer col))))))
    (loop for (cell . more) on cells
          for first = t then nil
          collect (cons (%no-tabs cell) (%cell-padding table ci first (null more))))))

(defun %normalize (m)
  (let* ((mn (car m)) (mx (cdr m))
         (mn (min (max 0 mn) mx)))
    (cons (max 0 mn) (max 0 (max mn mx)))))

(defun %with-maximum (m w) (cons (min (car m) w) (min (cdr m) w)))
(defun %with-minimum (m w) (let ((w (max 0 w))) (cons (max (car m) w) (max (cdr m) w))))

(defun %measure-get (m max-width)
  "Measurement.get's clean-up of a renderable's own measurement M."
  (if (< max-width 1)
      (cons 0 0)
      (let ((r (%with-maximum (%normalize m) max-width)))
        (if (< (cdr r) 1) (cons 0 0) (%normalize r)))))

(defun %measure-cell (text padding max-width)
  (if (< max-width 1)
      (cons 0 0)
      (let ((extra (+ (second padding) (fourth padding))))
        (%measure-get
         (if (< (- max-width extra) 1)
             (cons max-width max-width)
             (let ((m (%measure-get (%measure-text (%cell-text text)) max-width)))
               (%with-maximum (cons (+ (car m) extra) (+ (cdr m) extra)) max-width)))
         max-width))))

(defun %measure-column (table ci max-width)
  (if (< max-width 1)
      (cons 0 0)
      (let* ((col (nth ci (table-columns table)))
             (pw (%padding-width table ci)))
        (if (table-column-width col)
            (let ((w (+ (table-column-width col) pw)))
              (%with-maximum (cons w w) max-width))
            (let* ((ms (loop for (text . pad) in (%column-cells table ci)
                             collect (%measure-cell text pad max-width)))
                   (m (%with-maximum (cons (if ms (reduce #'max ms :key #'car) 1)
                                           (if ms (reduce #'max ms :key #'cdr) max-width))
                                     max-width)))
              (when (table-column-min-width col)
                (setf m (%with-minimum m (+ (table-column-min-width col) pw))))
              (when (table-column-max-width col)
                (setf m (%with-maximum m (+ (table-column-max-width col) pw))))
              m)))))

(defun %ratio-reduce (total ratios maximums values)
  (let* ((ratios (mapcar (lambda (r m) (if (zerop m) 0 r)) ratios maximums))
         (total-ratio (reduce #'+ ratios)))
    (if (zerop total-ratio)
        (copy-list values)
        (loop with remaining = total
              for r in ratios for m in maximums for v in values
              collect (if (and (plusp r) (plusp total-ratio))
                          (let ((d (min m (round (* r remaining) total-ratio))))
                            (decf remaining d)
                            (decf total-ratio r)
                            (- v d))
                          v)))))

(defun %ratio-distribute (total ratios &optional (minimums (mapcar (constantly 0) ratios)))
  (loop with total-ratio = (reduce #'+ ratios)
        with remaining = total
        for r in ratios
        for minimum in minimums
        collect (let ((d (if (plusp total-ratio)
                             (max minimum (ceiling (* r remaining) total-ratio))
                             remaining)))
                  (decf total-ratio r)
                  (decf remaining d)
                  d)))

(defun %collapse-widths (widths wrapable max-width)
  (let* ((total (reduce #'+ widths))
         (excess (- total max-width)))
    (when (some #'identity wrapable)
      (loop while (and (/= total 0) (plusp excess))
            do (let* ((max-col (loop for w in widths for ok in wrapable when ok maximize w))
                      (second (loop for w in widths for ok in wrapable
                                    maximize (if (and ok (/= w max-col)) w 0)))
                      (diff (- max-col second))
                      (ratios (loop for w in widths for ok in wrapable
                                    collect (if (and ok (= w max-col)) 1 0))))
                 (when (or (notany #'plusp ratios) (zerop diff)) (return))
                 (setf widths (%ratio-reduce excess ratios
                                             (make-list (length widths)
                                                        :initial-element (min excess diff))
                                             widths)
                       total (reduce #'+ widths)
                       excess (- total max-width)))))
    widths))

(defun %flexible-widths (table widths max-width)
  "WIDTHS with the columns that have a RATIO sharing what the others leave."
  (let* ((columns (table-columns table))
         (ratios (remove nil (mapcar #'table-column-ratio columns))))
    (if (notany #'plusp ratios)
        widths
        (let ((shares (%ratio-distribute
                       (- max-width (loop for w in widths for c in columns
                                          unless (table-column-ratio c) sum w))
                       ratios
                       (loop for c in columns for ci from 0
                             when (table-column-ratio c)
                               collect (+ (or (table-column-width c) 1)
                                          (%padding-width table ci))))))
          (loop for w in widths for c in columns
                collect (if (table-column-ratio c) (pop shares) w))))))

(defun %column-widths (table max-width)
  "Widths with padding, without borders."
  (let* ((n (length (table-columns table)))
         (widths (loop for ci below n
                       collect (let ((m (cdr (%measure-column table ci max-width))))
                                 (if (zerop m) 1 m))))
         (widths (if (table-expand-p table)
                     (%flexible-widths table widths max-width)
                     widths))
         (total (reduce #'+ widths)))
    (when (> total max-width)
      (setf widths (%collapse-widths
                    widths
                    (mapcar (lambda (c) (and (null (table-column-width c))
                                             (not (table-column-no-wrap c))))
                            (table-columns table))
                    max-width)
            total (reduce #'+ widths))
      (when (> total max-width)
        (setf widths (%ratio-reduce (- total max-width) (make-list n :initial-element 1)
                                    widths widths)
              total (reduce #'+ widths)))
      (setf widths (loop for w in widths for ci from 0
                         collect (cdr (%measure-column table ci w)))))
    (when (and (table-expand-p table) (< total max-width))
      (setf widths (mapcar #'+ widths (%ratio-distribute (- max-width total) widths))))
    widths))

(defun %render-cell (cell padding width col)
  "Lines of exactly WIDTH cells: strings, or lists of runs when CELL has runs."
  (destructuring-bind (top right bottom left) padding
    (let* ((inner (- width left right))
           (body (if (>= inner 1)
                     (%wrap-cell cell inner (table-column-justify col)
                                 (table-column-overflow col) (table-column-no-wrap col))
                     (list (%spaces inner))))
           (blank (%spaces width)))
      (append (make-list top :initial-element blank)
              (mapcar (lambda (l)
                        (if (stringp l)
                            (%set-cell-size (concatenate 'string (%spaces left) l (%spaces right))
                                            width)
                            (append (as-runs (%spaces left)) l (as-runs (%spaces right)))))
                      body)
              (make-list bottom :initial-element blank)))))

(defun %align-lines (lines height vertical blank)
  "LINES filled up to HEIGHT with BLANK, placed as VERTICAL says."
  (let* ((extra (- height (length lines)))
         (above (ecase vertical (:top 0) (:middle (floor extra 2)) (:bottom extra))))
    (append (make-list above :initial-element blank)
            lines
            (make-list (- extra above) :initial-element blank))))

(defun %over-style (style base)
  "STYLE laid over BASE: its colours where it has any, the attributes of both."
  (flet ((color (reader)
           (let ((c (funcall reader style)))
             (if (eq c :default) (funcall reader base) c)))
         (attribute (reader) (or (funcall reader style) (funcall reader base))))
    (cond ((equalp style tp:+default-style+) base)
          ((equalp base tp:+default-style+) style)
          (t (tp:make-style :foreground (color #'tp:style-foreground)
                            :background (color #'tp:style-background)
                            :underline-color (color #'tp:style-underline-color)
                            :bold (attribute #'tp:style-bold)
                            :faint (attribute #'tp:style-faint)
                            :italic (attribute #'tp:style-italic)
                            :blink (attribute #'tp:style-blink)
                            :inverse (attribute #'tp:style-inverse)
                            :invisible (attribute #'tp:style-invisible)
                            :strikethrough (attribute #'tp:style-strikethrough)
                            :overline (attribute #'tp:style-overline)
                            :underline (attribute #'tp:style-underline)
                            :hyperlink (attribute #'tp:style-hyperlink))))))

(defun %line-runs (line style)
  "LINE (a string or runs) as runs laid over STYLE."
  (if (stringp line)
      (when (plusp (length line)) (list (%make-text-run line style)))
      (loop for run in line
            collect (%make-text-run (text-run-text run)
                                    (%over-style (text-run-style run) style)))))

(defun %box-row (box widths row edge)
  "A rule: ROW is the box row (2 head_row, 4 row, 5 foot_row; 3 mid)."
  (with-output-to-string (s)
    (when edge (write-char (%box-char box row 0) s))
    (loop for (w . more) on widths
          do (write-string (make-string w :initial-element
                                        (if (= row 3) #\Space (%box-char box row 1)))
                           s)
             (when more (write-char (%box-char box row 2) s)))
    (when edge (write-char (%box-char box row 3) s))))

(defun %annotation (text width)
  "TEXT (a cell) wrapped (fold) and centred at WIDTH."
  (%wrap-cell (%no-tabs (%cell text)) (max 1 width) :center :fold nil))

(defun %row-lines (table row widths box style verticals brow)
  "One table row as lists of runs. ROW is its (cell . padding)s; BROW the box row
of its borders; VERTICALS where each column's cell goes."
  (let* ((rendered (loop for (cell . pad) in row for w in widths for col in (table-columns table)
                         collect (%render-cell cell pad w col)))
         (height (reduce #'max rendered :key #'length))
         (cells (loop for lines in rendered for w in widths for vertical in verticals
                      collect (%align-lines lines height vertical (%spaces w))))
         (border (table-border-style table))
         (edge (and box (table-show-edge-p table))))
    (flet ((bar (col)
             (let ((ch (%box-char box brow col)))
               ;; a blank divider belongs to the row
               (%line-runs (string ch) (if (and (= col 2) (char= ch #\Space))
                                           (%over-style border style)
                                           border)))))
      (loop for k below height
            collect (append (when edge (bar 0))
                            (loop for (lines . more) on cells
                                  append (%line-runs (nth k lines) style)
                                  when (and box more) append (bar 2))
                            (when edge (bar 3)))))))

(defun table-render (table width)
  "Lay TABLE out at most WIDTH cells wide (rich's rules). → (values lines
kinds runs): one string per line, a keyword per line (:TITLE, :BORDER,
:HEADER, :ROW, :FOOTER or :CAPTION), and the lines as lists of styled runs."
  (check-type width (integer 0))
  (let ((lines '()) (kinds '()))
    (labels ((emit (runs kind)
               (push runs lines)
               (push kind kinds))
             (rule (line) (emit (%line-runs line (table-border-style table)) :border))
             (annotate (text kind width)
               (when text
                 (dolist (l (%annotation text width)) (emit (%line-runs l (table-title-style table)) kind)))))
      (when (table-columns table)
        (let* ((extra (%extra-width table))
               (widths (%column-widths table (- width extra)))
               (table-width (+ (reduce #'+ widths) extra))
               (columns (table-columns table))
               (header (table-show-header-p table))
               (footer (table-show-footer-p table))
               (edge (table-show-edge-p table))
               (box (let ((b (table-box table)))
                      (if (and b (not header))
                          (or (cdr (assoc b +plain-headed-boxes+)) b)
                          b)))
               (rows (apply #'mapcar #'list
                            (loop for ci below (length columns) collect (%column-cells table ci))))
               (nrows (length rows))
               (row-styles (table-row-styles table)))
          (annotate (table-title table) :title table-width)
          (when (and box edge) (rule (%box-row-top box widths 0)))
          (loop
            for row in rows
            for ri from 0
            for first = (zerop ri)
            for last = (= ri (1- nrows))
            for kind = (cond ((and first header) :header) ((and last footer) :footer) (t :row))
            for body-index = (if header (1- ri) ri)
            for style = (ecase kind
                          (:header (table-header-style table))
                          (:footer (table-footer-style table))
                          (:row (if row-styles
                                    (nth (mod body-index (length row-styles)) row-styles)
                                    tp:+default-style+)))
            for verticals = (loop for col in columns
                                  collect (ecase kind
                                            (:header :bottom)
                                            (:footer :top)
                                            (:row (table-column-vertical col))))
            do (when (and box last footer) (rule (%box-row box widths 5 edge)))
               (dolist (line (%row-lines table row widths box style verticals
                                         (cond (first 1) (last 6) (t 3))))
                 (emit line kind))
               (when (and box first header) (rule (%box-row box widths 2 edge)))
               (when (and box (table-show-lines-p table) (eq kind :row) (not last)
                          (not (and footer (>= ri (- nrows 2)))))
                 (rule (%box-row box widths 4 edge))))
          (when (and box edge) (rule (%box-row-top box widths 7)))
          (annotate (table-caption table) :caption table-width))))
    (let ((runs (nreverse lines)))
      (values (mapcar #'runs-string runs) (nreverse kinds) runs))))

(defun %box-row-top (box widths row)
  "Top (ROW 0) or bottom (ROW 7) edge: corners, line, dividers."
  (with-output-to-string (s)
    (write-char (%box-char box row 0) s)
    (loop for (w . more) on widths
          do (write-string (make-string w :initial-element (%box-char box row 1)) s)
             (when more (write-char (%box-char box row 2) s)))
    (write-char (%box-char box row 3) s)))

(defun table-lines (table width)
  "TABLE-RENDER's lines only."
  (values (table-render table width)))

(defun print-table (table &key (stream *standard-output*) (width 80))
  "Write TABLE to STREAM, laid out at most WIDTH cells wide, one line per
row of text. TABLE may also be a list of rows (the first is the header).
→ TABLE."
  (let ((table (if (listp table)
                   (make-table :columns (mapcar #'%cell-text (first table)) :rows (rest table))
                   table)))
    (dolist (line (table-lines table width))
      (write-string line stream)
      (terpri stream))
    (force-output stream)
    table))

;;; ------------------------------------------------------------------
;;; Widget: lines from OFFSET, header and borders in their styles. Focused,
;;; Up / Down scroll a line, Page Up / Page Down a screen, Home / End.

(defmethod widget-update ((table table) message)
  (when (tui:key-message-p message)
    (let* ((total (length (table-lines table (max 1 (widget-width table)))))
           (h (max 1 (widget-height table)))
           (max-offset (max 0 (- total h)))
           (offset (table-offset table)))
      (setf (table-offset table)
            (max 0 (min max-offset
                        (case (tui:key-message-key message)
                          (:arrow-up (1- offset))
                          (:arrow-down (1+ offset))
                          (:page-up (- offset h))
                          (:page-down (+ offset h))
                          (:home 0)
                          (:end max-offset)
                          (t offset)))))))
  (values table nil nil))

(defmethod widget-view ((table table) canvas)
  (let ((cols (tui:canvas-cols canvas)) (rows (tui:canvas-rows canvas)))
    (setf (widget-width table) cols (widget-height table) rows)
    (loop for line in (nthcdr (table-offset table) (nth-value 2 (table-render table cols)))
          for y below rows
          do (draw-runs canvas 0 y line))))
