(in-package #:tui-protocol/widgets)

;;; ------------------------------------------------------------------
;;; Progress meters, in tqdm's format.
;;;
;;; FORMAT-METER is tqdm's format_meter (no bar_format): the same text for
;;; the same inputs (fixtures in tests/widgets/fixtures). PROGRESS keeps
;;; the count, clock and smoothed rate. Used two ways:
;;;  - on a stream (WITH-PROGRESS, DO-PROGRESS): a TTY gets one line
;;;    rewritten with #\Return; any other stream gets plain lines;
;;;  - as widgets: PROGRESS-BAR (one row) and PROGRESS-GROUP (one row per bar).

;;; Number formatting, as Python's format specs do it: the exact binary value
;;; rounded half to even (ROUND on the RATIONAL).

(defun %fixed (x digits &optional (width 0))
  "Python f\"{X:WIDTH.DIGITSf}\"."
  (let* ((r (rational x))
         (scale (expt 10 digits))
         (scaled (round (* (abs r) scale)))
         (body (if (zerop digits)
                   (format nil "~D" scaled)
                   (multiple-value-bind (int frac) (floor scaled scale)
                     (format nil "~D.~v,'0D" int digits frac)))))
    (format nil "~v@A" width (if (minusp r) (concatenate 'string "-" body) body))))

(defun %number-string (x)
  "Python str() for an integer or float count."
  (if (integerp x)
      (format nil "~D" x)
      (let ((*read-default-float-format* 'double-float))
        (prin1-to-string (float x 1d0)))))

(defun format-interval (seconds)
  "SECONDS as [H:]MM:SS (truncated toward zero), as tqdm.format_interval."
  (check-type seconds real)
  (multiple-value-bind (mins s) (floor (abs (truncate seconds)) 60)
    (multiple-value-bind (h m) (floor mins 60)
      (format nil "~:[~;-~]~:[~*~;~D:~]~2,'0D:~2,'0D" (minusp seconds) (plusp h) h m s))))

(defun format-sizeof (num &key (suffix "") (divisor 1000))
  "NUM with an SI prefix (k M G T P E Z Y), 3 significant digits, as
tqdm.format_sizeof: 1234 → \"1.23k\"."
  (check-type num real)
  (let ((num (float num 1d0)))
    (dolist (unit '("" "k" "M" "G" "T" "P" "E" "Z")
                  (format nil "~AY~A" (%fixed num 1 3) suffix))
      (when (< (abs num) 999.5d0)
        (return (format nil "~A~A~A"
                        (cond ((< (abs num) 9.995d0) (%fixed num 2 1))
                              ((< (abs num) 99.95d0) (%fixed num 1 2))
                              (t (%fixed num 0 3)))
                        unit suffix)))
      (setf num (/ num divisor)))))

(defparameter +progress-ascii+ " 123456789#"
  "tqdm's ASCII bar charset: blank, 9 partial steps, full.")
(defparameter +progress-unicode+ " ▏▎▍▌▋▊▉█"
  "tqdm's Unicode bar charset: blank, 1/8 … 7/8 blocks, full block.")

(defun %bar (frac width charset)
  (let* ((nsyms (1- (length charset)))
         (frac (max 0d0 (min 1d0 frac))))
    (multiple-value-bind (full part) (floor (truncate (* (* frac width) nsyms)) nsyms)
      (with-output-to-string (s)
        (dotimes (i full) (write-char (char charset nsyms) s))
        (when (< full width)
          (write-char (char charset part) s)
          (dotimes (i (- width full 1)) (write-char (char charset 0) s)))))))

(defun %trim-width (string width)
  "STRING cut to at most WIDTH display cells (tqdm's disp_trim)."
  (subseq string 0 (%fit-end string 0 (length string) width)))

(define-condition meter-format-error (tui:tui-error)
  ((field :initarg :field :reader meter-format-error-field)
   (reason :initarg :reason :reader meter-format-error-reason))
  (:report (lambda (c s)
             (format s "Bar format field {~A}: ~A" (meter-format-error-field c)
                     (meter-format-error-reason c))))
  (:documentation "A :BAR-FORMAT that cannot be used. Restart USE-VALUE: a string
to show in the field's place."))

(defun %format-field (value spec field)
  "VALUE (a string, a real or NIL = unknown, shown as \"?\") by a Python format
spec: [<>][width][.digits][s|d|f]."
  (let ((pos 0) (end (length spec)))
    (labels ((bad () (error 'meter-format-error
                            :field field :reason (format nil "cannot format ~S by ~S" value spec)))
             (accept (chars)
               (when (and (< pos end) (find (char spec pos) chars))
                 (prog1 (char spec pos) (incf pos))))
             (digits ()
               (let ((stop (or (position-if-not #'digit-char-p spec :start pos) end)))
                 (when (< pos stop)
                   (prog1 (parse-integer spec :start pos :end stop) (setf pos stop))))))
      (let* ((align (accept "<>"))
             (width (or (digits) 0))
             (digits (when (accept ".") (or (digits) (bad))))
             (type (accept "sdf")))
        (when (or (< pos end)
                  (and digits (not (eql type #\f)))
                  (case type
                    (#\s (realp value))
                    (#\d (not (typep value '(or null integer))))
                    (#\f (stringp value))))
          (bad))
        (let* ((text (cond ((null value) "?")
                           ((stringp value) value)
                           ((eql type #\f) (%fixed value (or digits 6)))
                           (t (%number-string value))))
               (pad (%spaces (- width (length text)))))
          (if (eql (or align (if (stringp value) #\< #\>)) #\<)
              (concatenate 'string text pad)
              (concatenate 'string pad text)))))))

(defun %fill-format (template expand)
  "TEMPLATE with each {field} or {field:spec} replaced by (EXPAND field spec), a
string; {{ and }} are braces. A METER-FORMAT-ERROR has the restart USE-VALUE.
→ (values string start end): where the first {bar} sits, NIL without one."
  (let ((start nil) (end nil) (pos 0) (n (length template)) (length 0))
    (values
     (with-output-to-string (out)
       (flet ((put (string) (write-string string out) (incf length (length string))))
         (loop while (< pos n)
               do (let* ((ch (char template pos))
                         (brace (find ch "{}")))
                    (cond ((and brace (< (1+ pos) n) (char= ch (char template (1+ pos))))
                           (put (string ch))
                           (incf pos 2))
                          (brace
                           (let* ((close (and (char= ch #\{) (position #\} template :start pos)))
                                  (field (subseq template (1+ pos) (or close n)))
                                  (colon (position #\: field))
                                  (name (subseq field 0 colon))
                                  (text (restart-case
                                            (if close
                                                (funcall expand name
                                                         (if colon (subseq field (1+ colon)) ""))
                                                (error 'meter-format-error
                                                       :field field :reason "unbalanced brace"))
                                          (use-value (string)
                                            :report "Show another string in its place."
                                            string))))
                             (when (and (string= name "bar") (null start))
                               (setf start length end (+ length (length text))))
                             (put text)
                             (setf pos (if close (1+ close) n))))
                          (t (put (string ch))
                             (incf pos)))))))
     start end)))

(defun %bar-field (spec frac free charset)
  "tqdm's {bar:SPEC}: a width (negative: FREE cells less that many; none: FREE)
and a charset letter: a = ASCII, u = Unicode, b = blank."
  (let* ((letter (and (plusp (length spec))
                      (find (char-downcase (char spec (1- (length spec)))) "aub")))
         (number (if letter (subseq spec 0 (1- (length spec))) spec))
         (width (cond ((string= number "") free)
                      ((ignore-errors (parse-integer number)))
                      (t (error 'meter-format-error :field (format nil "bar:~A" spec)
                                                    :reason "the width is not a number")))))
    (%bar frac (max 0 (if (minusp width) (+ width free) width))
          (case letter
            (#\a +progress-ascii+)
            (#\u +progress-unicode+)
            (#\b "  ")
            (t charset)))))

(defun %custom-meter (template fields frac ncols charset)
  "TEMPLATE filled from FIELDS, an alist (name . value), as tqdm does: a {bar}
without a width takes what the rest leaves of NCOLS, or 10 cells. → as
%FILL-FORMAT."
  (flet ((fill-in (bar)
           (%fill-format template
                         (lambda (name spec)
                           (if (string= name "bar")
                               (funcall bar spec)
                               (let ((field (assoc name fields :test #'string=)))
                                 (unless field
                                   (error 'meter-format-error
                                          :field name :reason "no such field"))
                                 (%format-field (cdr field) spec name)))))))
    (let ((free (if (and ncols (plusp ncols))
                    (max 1 (- ncols (tp:string-width (fill-in (constantly "")))))
                    10)))
      (fill-in (lambda (spec) (%bar-field spec frac free charset))))))

(defun %without (string part)
  "STRING without the occurrences of PART."
  (with-output-to-string (out)
    (loop for start = 0 then (+ hit (length part))
          for hit = (search part string :start2 start)
          do (write-string string out :start start :end hit)
          while hit)))

(defun format-meter (n total elapsed &key ncols (prefix "") ascii (unit "it") unit-scale
                                       rate postfix (unit-divisor 1000) (initial 0) bar-format)
  "tqdm's format_meter: \"desc:  42%|████▏     | 42/100 [00:03<00:04, 12.50it/s]\".
N count done, TOTAL expected (NIL or 0 = unknown: no bar, no ETA), ELAPSED
seconds. NCOLS: whole width, the bar fills what is left (0 = no bar; NIL =
a 10-cell bar). ASCII: T for \" 123456789#\", a string for a charset, NIL
for Unicode blocks. UNIT-SCALE: T for SI prefixes (UNIT-DIVISOR 1024 for
bytes), a number to multiply N / TOTAL / RATE by. RATE overrides the
average (N - INITIAL) / ELAPSED. POSTFIX is appended after \", \".
BAR-FORMAT: tqdm's bar_format, a string with fields such as
\"{desc}: {percentage:3.0f}%|{bar:20}| {n_fmt}/{total_fmt} {rate_fmt}\" (the
README lists them); a wrong one signals METER-FORMAT-ERROR.
→ (values string bar-start bar-end): where the bar sits, NIL without one."
  (check-type n real)
  (check-type total (or null real))
  (check-type elapsed real)
  (check-type ncols (or null (integer 0)))
  (check-type bar-format (or null string))
  (let ((prefix (or prefix ""))
        (si unit-scale))
    (when (and total (or (>= n (+ total 1/2))))
      (setf total nil))
    (when (and (realp unit-scale) (/= unit-scale 1))
      (when (and total (/= total 0)) (setf total (* total unit-scale)))
      (setf n (* n unit-scale))
      (when rate (setf rate (* rate unit-scale)))
      (setf si nil))
    (let* ((elapsed-str (format-interval elapsed))
           (rate (if (and (null rate) (/= elapsed 0))
                     (/ (float (- n initial) 1d0) (float elapsed 1d0))
                     rate))
           (rate (and rate (/= rate 0) rate))
           (inv-rate (and rate (/ 1d0 rate)))
           (rate-noinv-fmt (format nil "~A~A/s" (cond ((null rate) "?")
                                                      (si (format-sizeof rate))
                                                      (t (%fixed rate 2 5)))
                                   unit))
           (rate-inv-fmt (format nil "~As/~A" (cond ((null inv-rate) "?")
                                                    (si (format-sizeof inv-rate))
                                                    (t (%fixed inv-rate 2 5)))
                                 unit))
           (slow (and inv-rate (> inv-rate 1)))
           (rate-fmt (if slow rate-inv-fmt rate-noinv-fmt))
           (n-fmt (if si (format-sizeof n :divisor unit-divisor) (%number-string n)))
           (total-fmt (cond ((null total) "?")
                            (si (format-sizeof total :divisor unit-divisor))
                            (t (%number-string total))))
           (postfix (if (and postfix (plusp (length postfix)))
                        (concatenate 'string ", " postfix)
                        ""))
           (known (and total (/= total 0)))
           (remaining (if (and rate known) (/ (- total n) rate) 0))
           (remaining-str (if rate (format-interval remaining) "?"))
           (frac (if known (/ (float n 1d0) (float total 1d0)) 0d0))
           (l-bar (cond ((zerop (length prefix)) "")
                        ((and (>= (length prefix) 2)
                              (string= ": " prefix :start2 (- (length prefix) 2)))
                         prefix)
                        (t (concatenate 'string prefix ": "))))
           (l-bar (if known
                      (format nil "~A~A%|" l-bar (%fixed (* frac 100) 0 3))
                      (concatenate 'string l-bar "|")))
           (r-bar (format nil "| ~A/~A [~A<~A, ~A~A]"
                          n-fmt total-fmt elapsed-str remaining-str rate-fmt postfix))
           (charset (cond ((not known) "  ")
                          ((eq ascii t) +progress-ascii+)
                          ((stringp ascii) ascii)
                          (t +progress-unicode+))))
      (flet ((fit (line &optional start end)
               (let ((line (if (and ncols (plusp ncols)) (%trim-width line ncols) line)))
                 (values line
                         (and start (min start (length line)))
                         (and end (min end (length line)))))))
        (cond ((and known (eql ncols 0))
               (values (concatenate 'string (subseq l-bar 0 (1- (length l-bar)))
                                    (subseq r-bar 1))
                       nil nil))
              (bar-format
               (multiple-value-call #'fit
                                    (%custom-meter
                                     ;; as tqdm: an empty description takes its colon along
                                     (if (and known (zerop (length prefix)))
                                         (%without bar-format "{desc}: ")
                                         bar-format)
                                     `(("desc" . ,prefix) ("percentage" . ,(* frac 100))
                                       ("n" . ,n) ("n_fmt" . ,n-fmt) ("total" . ,total) ("total_fmt" . ,total-fmt)
                                       ("elapsed" . ,elapsed-str) ("elapsed_s" . ,elapsed)
                                       ("remaining" . ,remaining-str) ("remaining_s" . ,remaining)
                                       ("rate" . ,(if slow inv-rate rate)) ("rate_fmt" . ,rate-fmt)
                                       ("rate_noinv" . ,rate) ("rate_noinv_fmt" . ,rate-noinv-fmt)
                                       ("rate_inv" . ,inv-rate) ("rate_inv_fmt" . ,rate-inv-fmt)
                                       ("unit" . ,unit) ("unit_divisor" . ,unit-divisor) ("postfix" . ,postfix)
                                       ("ncols" . ,ncols) ("l_bar" . ,l-bar) ("r_bar" . ,r-bar))
                                     frac ncols charset)))
              (known
               (let* ((width (if ncols
                                 (max 1 (- ncols (tp:string-width l-bar) (tp:string-width r-bar)))
                                 10))
                      (bar (%bar frac width charset))
                      (start (length l-bar)))
                 (fit (concatenate 'string l-bar bar r-bar) start (+ start (length bar)))))
              (t (fit (format nil "~A~A~A [~A, ~A~A]"
                              (if (plusp (length prefix)) (concatenate 'string prefix ": ") "")
                              n-fmt unit elapsed-str rate-fmt postfix))))))))

;;; ------------------------------------------------------------------
;;; PROGRESS: count, clock, smoothed rate.

(defun %default-clock ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defclass progress ()
  ((n :initarg :n :initform 0 :accessor progress-n
      :documentation "Count done so far.")
   (total :initarg :total :initform nil :accessor progress-total
          :documentation "Expected count, or NIL when unknown.")
   (description :initarg :description :initform "" :accessor progress-description)
   (unit :initarg :unit :initform "it" :accessor progress-unit)
   (unit-scale :initarg :unit-scale :initform nil :accessor progress-unit-scale)
   (unit-divisor :initarg :unit-divisor :initform 1000 :accessor progress-unit-divisor)
   (ascii :initarg :ascii :initform nil :accessor progress-ascii)
   (bar-format :initarg :bar-format :initform nil :accessor progress-bar-format
               :documentation "FORMAT-METER's :BAR-FORMAT.")
   (postfix :initarg :postfix :initform nil :accessor progress-postfix)
   (smoothing :initarg :smoothing :initform 0.3d0 :accessor progress-smoothing
              :documentation "EMA factor for the rate: 0 = overall average, 1 = last step.")
   (clock :initarg :clock :initform #'%default-clock :accessor progress-clock
          :documentation "→ now in seconds (a real). Tests pass a fake one.")
   (initial :initarg :initial :initform 0 :reader progress-initial)
   (start-time :initform nil :accessor %start-time)
   (last-n :initform 0 :accessor %last-n)
   (last-time :initform nil :accessor %last-time)
   (ema-dn :initform (cons 0d0 0) :accessor %ema-dn)
   (ema-dt :initform (cons 0d0 0) :accessor %ema-dt))
  (:documentation "A progress count with tqdm's timing: elapsed time from
creation, the rate as an exponential moving average of the steps."))

(defmethod initialize-instance :after ((p progress) &key)
  (let ((now (funcall (progress-clock p))))
    (setf (progress-n p) (max (progress-n p) (progress-initial p))
          (%start-time p) now
          (%last-time p) now
          (%last-n p) (progress-n p))))

(defun %ema-push (cell x alpha)
  (setf (car cell) (+ (* alpha x) (* (- 1 alpha) (car cell))))
  (incf (cdr cell)))

(defun %ema-value (cell alpha)
  (if (zerop (cdr cell))
      (car cell)
      (/ (car cell) (- 1 (expt (- 1 alpha) (cdr cell))))))

(defun progress-elapsed (progress &optional (now (funcall (progress-clock progress))))
  "Seconds since PROGRESS started."
  (- now (%start-time progress)))

(defun progress-rate (progress)
  "Smoothed units per second, or NIL before the first measured step (then
FORMAT-METER falls back to the average)."
  (let ((alpha (progress-smoothing progress)))
    (when (plusp alpha)
      (let ((dt (%ema-value (%ema-dt progress) alpha)))
        (unless (zerop dt)
          (/ (%ema-value (%ema-dn progress) alpha) dt))))))

(defun progress-finished-p (progress)
  "True once a known total is reached."
  (let ((total (progress-total progress)))
    (and total (plusp total) (>= (progress-n progress) total))))

(defun progress-line (progress &key ncols (now (funcall (progress-clock progress))))
  "PROGRESS as FORMAT-METER text. → (values string bar-start bar-end)."
  (format-meter (progress-n progress) (progress-total progress)
                (progress-elapsed progress now)
                :ncols ncols :prefix (progress-description progress)
                :ascii (progress-ascii progress) :unit (progress-unit progress)
                :unit-scale (progress-unit-scale progress)
                :unit-divisor (progress-unit-divisor progress)
                :rate (progress-rate progress) :postfix (progress-postfix progress)
                :initial (progress-initial progress)
                :bar-format (progress-bar-format progress)))

(defun %progress-step (progress now)
  "Fold the count and time since the last step into the rate estimate."
  (let ((dn (- (progress-n progress) (%last-n progress)))
        (dt (- now (%last-time progress)))
        (alpha (progress-smoothing progress)))
    (when (and (plusp alpha) (plusp dt) (/= dn 0))
      (%ema-push (%ema-dn progress) (float dn 1d0) alpha)
      (%ema-push (%ema-dt progress) (float dt 1d0) alpha))
    (setf (%last-n progress) (progress-n progress)
          (%last-time progress) now)))

(defgeneric progress-update (progress &optional n)
  (:documentation "Add N (default 1) to the count. → PROGRESS.")
  (:method ((progress progress) &optional (n 1))
    (check-type n real)
    (incf (progress-n progress) n)
    progress))

;;; ------------------------------------------------------------------
;;; Progress on a stream (tqdm's job).

(defclass stream-progress (progress)
  ((stream :initarg :stream :initform *standard-output* :reader progress-stream)
   (tty :initarg :tty :initform :auto
        :documentation ":AUTO = INTERACTIVE-STREAM-P of the stream.")
   (ncols :initarg :ncols :initform nil :accessor progress-ncols
          :documentation "FORMAT-METER's :NCOLS, or a function of no arguments that
returns it, called at each redraw (a terminal whose width changes).")
   (position :initarg :position :initform 0 :reader progress-position
             :documentation "Row below the cursor for stacked bars (TTY only).")
   (leave :initarg :leave :initform t :reader progress-leave-p
          :documentation "Keep the last line on close (TTY); NIL erases it.")
   (mininterval :initarg :mininterval :initform nil
                :documentation "Seconds between redraws; NIL = 0.1 on a TTY, 1 on plain lines.")
   (disable :initarg :disable :initform nil :reader progress-disabled-p)
   (last-len :initform 0 :accessor %last-len)
   (closed :initform nil :accessor progress-closed-p))
  (:documentation "A PROGRESS that draws itself on a stream. A TTY gets one
line rewritten in place (\\r, padded to wipe the old text; POSITION n uses
the nth row below with newlines and ESC [A). Other streams get plain lines,
one per redraw, never carriage returns or escapes."))

(defun progress-tty-p (progress)
  "True when PROGRESS rewrites its line in place."
  (let ((tty (slot-value progress 'tty)))
    (if (eq tty :auto)
        (setf (slot-value progress 'tty)
              (and (interactive-stream-p (progress-stream progress)) t))
        tty)))

(defun %mininterval (progress)
  (or (slot-value progress 'mininterval) (if (progress-tty-p progress) 0.1 1)))

(defun %display (progress line)
  (let ((out (progress-stream progress))
        (pos (progress-position progress)))
    (if (progress-tty-p progress)
        (let ((w (tp:string-width line)))
          (dotimes (i pos) (terpri out))
          (write-char #\Return out)
          (write-string line out)
          (dotimes (i (max 0 (- (%last-len progress) w))) (write-char #\Space out))
          (dotimes (i pos) (format out "~C[A" (code-char 27)))
          (setf (%last-len progress) w))
        (progn (write-string line out) (terpri out)))
    (force-output out)))

(defun progress-refresh (progress)
  "Redraw PROGRESS now. → PROGRESS."
  (unless (or (progress-disabled-p progress) (progress-closed-p progress))
    (let ((ncols (progress-ncols progress)))
      (%display progress (progress-line progress :ncols (if (functionp ncols)
                                                            (funcall ncols)
                                                            ncols)))))
  progress)

(defmethod initialize-instance :after ((p stream-progress) &key)
  (progress-refresh p))

(defmethod progress-update ((progress stream-progress) &optional (n 1))
  (declare (ignore n))
  (call-next-method)
  (let ((now (funcall (progress-clock progress))))
    (when (>= (- now (%last-time progress)) (%mininterval progress))
      (%progress-step progress now)
      (progress-refresh progress)))
  progress)

(defun progress-close (progress)
  "Finish PROGRESS: the final line (with LEAVE, and always on plain lines)
or an erased line. Idempotent. → PROGRESS."
  (unless (progress-closed-p progress)
    (unless (progress-disabled-p progress)
      (%progress-step progress (funcall (progress-clock progress)))
      (let ((out (progress-stream progress)))
        (cond ((not (progress-tty-p progress))
               (progress-refresh progress))
              ((progress-leave-p progress)
               (progress-refresh progress)
               (when (zerop (progress-position progress)) (terpri out)))
              (t (%display progress "")
                 (write-char #\Return out)))
        (force-output out)))
    (setf (progress-closed-p progress) t))
  progress)

(defun make-progress (&rest initargs &key total description stream ncols tty position leave
                                       mininterval disable unit unit-scale unit-divisor
                                       ascii bar-format postfix smoothing clock initial)
  "A STREAM-PROGRESS (drawn once at once). See FORMAT-METER for the
display keys; NCOLS may also be a function that returns the width, called at
each redraw. STREAM defaults to *STANDARD-OUTPUT*, TTY to :AUTO."
  (declare (ignore total description stream ncols tty position leave mininterval disable
                   unit unit-scale unit-divisor ascii bar-format postfix smoothing clock
                   initial))
  (apply #'make-instance 'stream-progress initargs))

(defmacro with-progress ((var &rest initargs) &body body)
  "Bind VAR to (MAKE-PROGRESS . INITARGS) around BODY; PROGRESS-UPDATE it
there. Closed on any exit. → BODY's values.
  (with-progress (p :total 3 :description \"files\")
    (dolist (f files) (copy f) (progress-update p)))"
  `(let ((,var (make-progress ,@initargs)))
     (unwind-protect (progn ,@body)
       (progress-close ,var))))

(defmacro do-progress ((var sequence &rest initargs) &body body)
  "Run BODY with VAR bound to each element of SEQUENCE, with a progress
meter (total = its length) advanced after each. INITARGS as MAKE-PROGRESS.
→ NIL."
  (let ((p (gensym "PROGRESS")) (seq (gensym "SEQUENCE")))
    `(let ((,seq ,sequence))
       (with-progress (,p :total (length ,seq) ,@initargs)
         (map nil (lambda (,var) ,@body (progress-update ,p)) ,seq))
       nil)))

;;; ------------------------------------------------------------------
;;; Widgets.
;;;
;;; PROGRESS-BAR: one row, the FORMAT-METER line at the canvas width (NCOLS
;;; = cols), drawn in STYLE with the bar cells in BAR-STYLE. A
;;; PROGRESS-MESSAGE advances it; ticks redraw (elapsed / ETA) every
;;; INTERVAL seconds while it is not finished. PROGRESS-GROUP: several
;;; bars, one row each, top down.

(defstruct (progress-message (:include tui:message))
  "Sent with TUI:TUI-SEND from a worker: add ADVANCE, or set N / TOTAL /
DESCRIPTION when non-NIL. BAR picks a bar in a PROGRESS-GROUP (the bar
or its index); NIL = the receiving bar, or the first of a group."
  (bar nil)
  (advance 0 :type real)
  (n nil :type (or null real))
  (total nil :type (or null real))
  (description nil :type (or null string)))

(defclass progress-bar (ticking-widget progress)
  ((style :initarg :style :initform tp:+default-style+ :accessor progress-bar-style)
   (bar-style :initarg :bar-style :initform nil :accessor progress-bar-bar-style
              :documentation "Style of the bar cells; NIL = STYLE.")
   (interval :initarg :interval :initform nil :accessor progress-bar-interval
             :documentation "Seconds between redraw ticks; NIL = no ticks."))
  (:documentation "A one-row tqdm-style meter widget."))

(defmethod progress-update ((bar progress-bar) &optional (n 1))
  (declare (ignore n))
  (call-next-method)
  (%progress-step bar (funcall (progress-clock bar)))
  bar)

(defun %apply-progress-message (bar message)
  (when (progress-message-total message)
    (setf (progress-total bar) (progress-message-total message)))
  (when (progress-message-description message)
    (setf (progress-description bar) (progress-message-description message)))
  (when (progress-message-n message)
    (setf (progress-n bar) (progress-message-n message)))
  (progress-update bar (progress-message-advance message)))

(defun %tick-command (widget interval running start)
  "The next tick of WIDGET (START: the first one), or NIL."
  (when (and interval running)
    (if start (%start-ticks widget interval) (%next-tick widget interval))))

(defmethod widget-init ((bar progress-bar))
  (%tick-command bar (progress-bar-interval bar) (not (progress-finished-p bar)) t))

(defmethod widget-update ((bar progress-bar) message)
  (cond ((progress-message-p message)
         (%apply-progress-message bar message)
         (values bar nil nil))
        ((%own-tick-p bar message)
         (values bar (%tick-command bar (progress-bar-interval bar)
                                    (not (progress-finished-p bar)) nil)
                 nil))
        (t (values bar nil nil))))

(defun %draw-meter (bar canvas y)
  (let ((cols (tui:canvas-cols canvas))
        (style (progress-bar-style bar)))
    (multiple-value-bind (line start end) (progress-line bar :ncols cols)
      (if (and start (progress-bar-bar-style bar))
          (let ((x (tui:draw-text canvas 0 y (subseq line 0 start) :style style)))
            (setf x (tui:draw-text canvas x y (subseq line start end)
                                   :style (progress-bar-bar-style bar)))
            (tui:draw-text canvas x y (subseq line end) :style style))
          (tui:draw-text canvas 0 y line :style style)))))

(defmethod widget-view ((bar progress-bar) canvas)
  (setf (widget-width bar) (tui:canvas-cols canvas)
        (widget-height bar) (tui:canvas-rows canvas))
  (when (plusp (tui:canvas-rows canvas))
    (%draw-meter bar canvas 0)))

(defclass progress-group (ticking-widget)
  ((bars :initarg :bars :initform '() :accessor progress-group-bars
         :documentation "PROGRESS-BARs, drawn one per row in order.")
   (interval :initarg :interval :initform nil :accessor progress-group-interval
             :documentation "Seconds between redraw ticks; NIL = no ticks."))
  (:documentation "Several PROGRESS-BARs stacked, one per row."))

(defun progress-group-add (group &rest initargs)
  "Make a PROGRESS-BAR from INITARGS, append it to GROUP. → the bar."
  (let ((bar (apply #'make-instance 'progress-bar initargs)))
    (setf (progress-group-bars group) (append (progress-group-bars group) (list bar)))
    bar))

(defun %group-running-p (group)
  (some (lambda (b) (not (progress-finished-p b))) (progress-group-bars group)))

(defmethod widget-init ((group progress-group))
  (%tick-command group (progress-group-interval group) (%group-running-p group) t))

(defmethod widget-update ((group progress-group) message)
  (cond ((progress-message-p message)
         (let* ((bars (progress-group-bars group))
                (which (progress-message-bar message))
                (bar (typecase which
                       (null (first bars))
                       (integer (nth which bars))
                       (t (find which bars)))))
           (when bar (%apply-progress-message bar message))
           (values group nil nil)))
        ((%own-tick-p group message)
         (values group (%tick-command group (progress-group-interval group)
                                      (%group-running-p group) nil)
                 nil))
        (t (values group nil nil))))

(defmethod widget-view ((group progress-group) canvas)
  (setf (widget-width group) (tui:canvas-cols canvas)
        (widget-height group) (tui:canvas-rows canvas))
  (loop for bar in (progress-group-bars group)
        for y below (tui:canvas-rows canvas)
        do (%draw-meter bar canvas y)))
