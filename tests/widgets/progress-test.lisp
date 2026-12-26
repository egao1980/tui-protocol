(in-package #:tui-protocol/widgets/tests)

;;; ------------------------------------------------------------------
;;; Fixtures recorded from Python (fixtures/gen_parity.py).

(defun fixture-forms (name)
  "All forms of fixtures/NAME."
  (with-open-file (in (asdf:system-relative-pathname
                       "tui-protocol" (format nil "tests/widgets/fixtures/~A" name))
                      :external-format :utf-8)
    (let ((*read-default-float-format* 'double-float))
      (loop for form = (read in nil in) until (eq form in) collect form))))

(defun fixture-section (name key)
  (rest (find key (fixture-forms name) :key #'first)))

(defun parity (label cases actual expected)
  "Compare each case; print the misses and the N of M line. → T when all agree."
  (let ((agree 0) (total (length cases)))
    (dolist (c cases)
      (let ((got (funcall actual c)) (want (funcall expected c)))
        (if (equal got want)
            (incf agree)
            (format t "~&  ~A mismatch ~S~%    got  ~S~%    want ~S~%" label c got want))))
    (format t "~&  ~A parity: ~D of ~D agree~%" label agree total)
    (= agree total)))

(defun meter-of (c)
  (destructuring-bind (&key n total elapsed ncols prefix ascii unit unit-scale rate postfix
                         unit-divisor initial bar-format &allow-other-keys) c
    (values (w:format-meter n total (float elapsed 1d0)
                            :ncols ncols :prefix (or prefix "") :ascii ascii
                            :unit (or unit "it") :unit-scale unit-scale
                            :rate (and rate (float rate 1d0)) :postfix postfix
                            :unit-divisor (or unit-divisor 1000) :initial (or initial 0)
                            :bar-format bar-format))))

(deftest tqdm-format-meter-parity
  (let ((cases (fixture-section "tqdm-meter.sexp" :meter)))
    (ok (> (length cases) 250))
    (ok (parity "format_meter" cases #'meter-of (lambda (c) (getf c :expected))))))

(deftest tqdm-format-interval-parity
  (ok (parity "format_interval" (fixture-section "tqdm-meter.sexp" :interval)
              (lambda (c) (w:format-interval (first c))) #'second)))

(deftest tqdm-format-sizeof-parity
  (ok (parity "format_sizeof" (fixture-section "tqdm-meter.sexp" :sizeof)
              (lambda (c) (w:format-sizeof (float (first c) 1d0) :divisor (second c)))
              #'third)))

(deftest format-meter-bar-position
  (multiple-value-bind (line start end) (w:format-meter 5 10 1)
    (ok (string= " 50%|█████     | 5/10 [00:01<00:01,  5.00it/s]" line))
    (ok (equal '(5 15) (list start end)) "the bar's place in the line"))
  (multiple-value-bind (line start) (w:format-meter 5 nil 1)
    (ok (string= "5it [00:01,  5.00it/s]" line))
    (ok (null start) "no bar without a total")))

(deftest bar-format-position-and-errors
  (flet ((meter (format &rest keys)
           (multiple-value-list (apply #'w:format-meter 5 10 1 :bar-format format keys))))
    (ok (equal '("go [██  ] {5}" 4 8) (meter "{desc} [{bar:4}] {{{n}}}" :prefix "go")))
    (ok (equal '("a██" 1 3) (meter "a{bar:8}b" :ncols 3)) "cut to NCOLS")
    (ok (equal '("5" nil nil) (meter "{n}")) "no bar")
    (ok (equal "?/? " (w:format-meter 5 nil 0 :bar-format "{total}/{rate:.2f} ")) "unknown numbers")
    (dolist (bad '("{nope}" "{n" "n}" "{n:%Y}" "{desc:.2f}" "{n:.f}" "{bar:wide}"))
      (ok (signals (meter bad) 'w:meter-format-error) bad))
    (ok (equal '("5 <eta> █████     " 8 18)
               (handler-bind ((w:meter-format-error
                                (lambda (c)
                                  (use-value (format nil "<~A>" (w:meter-format-error-field c)) c))))
                 (meter "{n} {eta} {bar}")))
        "USE-VALUE"))
  (let ((bar (make-instance 'w:progress-bar :total 4 :n 1 :clock (fake-clock)
                                            :bar-format "{n}/{total} {bar}|")))
    (ok (equal '("1/4 █▊     |") (lines bar 12 1)) "the widget fills the row")))

;;; ------------------------------------------------------------------
;;; On a stream

(defun fake-clock (&optional (start 0))
  "→ (values clock advance): a clock function and (lambda (seconds)) moving it."
  (let ((now start))
    (values (lambda () now) (lambda (dt) (incf now dt)))))

(deftest progress-plain-lines
  (multiple-value-bind (clock advance) (fake-clock)
    (let ((text (with-output-to-string (out)
                  (w:with-progress (p :total 4 :stream out :clock clock :smoothing 0)
                    (dotimes (i 4)
                      (funcall advance 1)
                      (w:progress-update p))))))
      (ok (equal '("  0%|          | 0/4 [00:00<?, ?it/s]"
                   " 25%|██▌       | 1/4 [00:01<00:03,  1.00it/s]"
                   " 50%|█████     | 2/4 [00:02<00:02,  1.00it/s]"
                   " 75%|███████▌  | 3/4 [00:03<00:01,  1.00it/s]"
                   "100%|██████████| 4/4 [00:04<00:00,  1.00it/s]"
                   "100%|██████████| 4/4 [00:04<00:00,  1.00it/s]")
                 (%lines text))
          "a line per redraw, the final line on close")
      (ok (not (find #\Return text)) "no carriage returns")
      (ok (not (find (code-char 27) text)) "no escapes"))))

(defun %lines (text)
  (let ((parts (loop for a = 0 then (1+ b)
                     for b = (position #\Newline text :start a)
                     collect (subseq text a (or b (length text)))
                     while b)))
    (if (string= "" (car (last parts))) (butlast parts) parts)))

(deftest progress-plain-throttled
  (multiple-value-bind (clock advance) (fake-clock)
    (let ((text (with-output-to-string (out)
                  (w:with-progress (p :total 100 :stream out :clock clock :smoothing 0)
                    (dotimes (i 100)
                      (funcall advance 1/10)
                      (w:progress-update p))))))
      (ok (= 12 (length (%lines text)))
          "plain lines at most once a second: start, 10 redraws, close"))))

(deftest progress-tty-rewrites
  (multiple-value-bind (clock advance) (fake-clock)
    (let ((text (with-output-to-string (out)
                  (w:with-progress (p :total 2 :stream out :clock clock :tty t
                                      :description "go" :smoothing 0)
                    (funcall advance 1)
                    (w:progress-update p)
                    (setf (w:progress-description p) "") ; shorter → padded
                    (funcall advance 1)
                    (w:progress-update p)))))
      (ok (equal (format nil "~C~A~C~A~C~A~A~C~A~A~%"
                         #\Return "go:   0%|          | 0/2 [00:00<?, ?it/s]"
                         #\Return "go:  50%|█████     | 1/2 [00:01<00:01,  1.00it/s]"
                         #\Return "100%|██████████| 2/2 [00:02<00:00,  1.00it/s]" "    "
                         #\Return "100%|██████████| 2/2 [00:02<00:00,  1.00it/s]" "")
                 text)
          "\\r before each line, spaces wipe a longer old line, newline on close"))))

(deftest progress-ncols-function
  (let* ((widths (list 40 30 50))
         (text (with-output-to-string (out)
                 (let ((p (w:make-progress :total 2 :stream out :clock (fake-clock)
                                           :ncols (lambda () (pop widths)))))
                   (w:progress-refresh p)
                   (w:progress-refresh p)))))
    (ok (equal '(40 30 50) (mapcar #'tp:string-width (%lines text)))
        "asked at each redraw")))

(deftest progress-tty-position-and-erase
  (multiple-value-bind (clock) (fake-clock)
    (let* ((esc (code-char 27))
           (text (with-output-to-string (out)
                   (w:with-progress (p :total 2 :stream out :clock clock :tty t
                                       :position 2 :leave nil :ncols 0)))))
      (ok (equal (format nil "~%~%~C~A~C[A~C[A~%~%~C~A~C[A~C[A~C"
                         #\Return "  0% 0/2 [00:00<?, ?it/s]" esc esc
                         #\Return "                         " esc esc #\Return)
                 text)
          "POSITION moves down and back up; LEAVE NIL blanks the line"))))

(deftest progress-disabled-and-tty-detection
  (ok (string= "" (with-output-to-string (out)
                    (w:with-progress (p :total 3 :stream out :disable t)
                      (w:progress-update p 3)))))
  (let ((p (w:make-progress :total 1 :stream (make-broadcast-stream))))
    (ok (not (w:progress-tty-p p)) "a non-interactive stream: plain lines")
    (w:progress-close p)
    (ok (w:progress-closed-p p))
    (ok (eq p (w:progress-close p)) "close twice is fine")))

(deftest do-progress-iterates
  (let* ((seen '())
         (text (with-output-to-string (out)
                 (ok (null (w:do-progress (x '(a b c) :stream out :mininterval 0)
                             (push x seen)))))))
    (ok (equal '(c b a) seen))
    (ok (search "3/3" text) "total from the length")))

(deftest progress-rate-smoothing
  (multiple-value-bind (clock advance) (fake-clock)
    (let ((p (make-instance 'w:progress-bar :total 100 :clock clock)))
      (ok (null (w:progress-rate p)) "no steps yet")
      (funcall advance 1) (w:progress-update p 10)
      (ok (= 10 (w:progress-rate p)) "one step: its rate")
      (funcall advance 1) (w:progress-update p 20)
      (let ((rate (w:progress-rate p)))
        (ok (< 10 rate 20) "EMA between the two steps")
        (ok (< (abs (- rate (/ (+ (* 0.3d0 20) (* 0.7d0 0.3d0 10)) (- 1 (expt 0.7d0 2))))) 1d-9)
            "tqdm's bias-corrected EMA")))))

;;; ------------------------------------------------------------------
;;; Widgets

(deftest progress-bar-view
  (multiple-value-bind (clock advance) (fake-clock)
    (let ((bar (make-instance 'w:progress-bar :total 10 :description "dl" :clock clock)))
      (ok (equal '("dl:   0%|                  | 0/10 [00:00<?, ?it/s]" "")
                 (lines bar 50 2)) "the bar fills the canvas width")
      (funcall advance 2)
      (feed bar (w:make-progress-message :advance 5))
      (ok (equal '("dl:  50%|█████████         | 5/10 [00:02<00:02,  2.50it/s]")
                 (lines bar 58 1)))
      (feed bar (w:make-progress-message :n 1 :total nil :description "scan"))
      (ok (= 1 (w:progress-n bar)))))
  (let* ((bold (tp:make-style :bold t))
         (bar (make-instance 'w:progress-bar :total 4 :n 2 :bar-style bold))
         (canvas (draw bar 40 1)))
    (ok (not (tp:style-bold (cell-style canvas 0 0))) "text in STYLE")
    (ok (tp:style-bold (cell-style canvas 5 0)) "bar cells in BAR-STYLE")
    (ok (not (tp:style-bold (cell-style canvas 30 0))))))

(deftest progress-bar-ticks
  (let* ((bar (make-instance 'w:progress-bar :total 2 :interval 0.5))
         (tick (tick-of (w:widget-init bar))))
    (ok (= 0.5 (tui:tick-message-time tick)))
    (multiple-value-bind (bar events commands) (feed bar tick)
      (declare (ignore bar))
      (ok (null events))
      (ok (equalp (list tick) (mapcar #'tick-of commands)) "ticks while running"))
    (w:progress-update bar 2)
    (ok (w:progress-finished-p bar))
    (multiple-value-bind (bar events commands) (feed bar tick)
      (declare (ignore bar events))
      (ok (null commands) "finished: the chain ends")))
  (ok (null (w:widget-init (make-instance 'w:progress-bar :total 2))) "no interval: no ticks"))

(deftest progress-group-view
  (multiple-value-bind (clock advance) (fake-clock)
    (let ((group (make-instance 'w:progress-group)))
      (w:progress-group-add group :total 4 :description "a" :ascii t :clock clock)
      (w:progress-group-add group :total nil :description "b" :unit "B" :clock clock)
      (funcall advance 2)
      (feed group (w:make-progress-message :bar 1 :advance 7)
            (w:make-progress-message :advance 2))
      (ok (equal '("a:  50%|#####5     | 2/4 [00:02<00:02,  1.00it/s]"
                   "b: 7B [00:02,  3.50B/s]"
                   "")
                 (lines group 49 3))
          "one row per bar; BAR picks one by index, NIL = the first"))))

(deftest progress-bar-e2e
  (let ((bar (make-instance 'w:progress-bar :total 4 :ascii t :interval 0.05)))
    (with-widget-tui (tui program bar :cols 40 :rows 1)
      (ok (screen-is tui '("  0%|             | 0/4 [00:00<?, ?it/s]")))
      (setf (w:progress-n bar) 4)         ; a worker's count; the next tick redraws
      (ok (h:tui-wait-until tui (lambda () (let ((row (first (h:tui-screen tui))))
                                         (and (search "100%|#" row) (search "| 4/4 [" row))))
                            :timeout 3)
          "ticks redraw a count changed elsewhere"))))
