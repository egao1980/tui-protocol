(in-package #:tui-protocol/tests)

;;; A scripted in-memory backend: input chunks are handed out one per read;
;;; output goes to an emulator so the test can look at the screen.

(defclass scripted-backend (tui:tui-backend)
  ((input :initarg :input :initform '() :accessor input)
   (term :initarg :term :reader term)
   (started :initform nil :accessor started)
   (stopped :initform nil :accessor stopped)))

(defmethod tui:backend-start ((b scripted-backend) &key alt-screen mouse)
  (declare (ignore alt-screen mouse))
  (setf (started b) t)
  (tp:terminal-size (term b)))
(defmethod tui:backend-stop ((b scripted-backend)) (setf (stopped b) t))
(defmethod tui:backend-size ((b scripted-backend)) (tp:terminal-size (term b)))
(defmethod tui:backend-write ((b scripted-backend) octets) (tp:terminal-feed (term b) octets))
(defmethod tui:backend-read ((b scripted-backend) &key timeout)
  (declare (ignore timeout))
  (if (input b) (octets (pop (input b))) nil))

(defclass counter () ())
(defmethod tui:tui-init ((p counter)) (values 0 nil))
(defmethod tui:tui-update ((p counter) model (m tui:key-message))
  (case (tui:key-message-key m)
    (:equal (values (1+ model) nil))         ; "+" is Shift+Equal
    (:minus (values (1- model) nil))
    (:q (values model :quit))
    (t (values model nil))))
(defmethod tui:tui-view ((p counter) model canvas)
  (tui:draw-box canvas 0 0 (tui:canvas-cols canvas) 3 :title "counter")
  (tui:draw-text canvas 2 1 (format nil "count: ~D" model)))

(deftest counter-program-runs-and-restores
  (with-emulator (term 20 4)
    (let* ((backend (make-instance 'scripted-backend :term term :input (list "++" "+" "-" "q"))))
      (ok (= 2 (tui:run-tui (make-instance 'counter) :backend backend :alt-screen nil)))
      (ok (and (started backend) (stopped backend)))
      ;; The last frame drawn is on screen.
      (ok (equal (second (getf (tp:terminal-snapshot term) :lines)) "│ count: 2         │"))
      ;; Teardown turned bracketed paste back off.
      (ng (tp:terminal-mode term :bracketed-paste)))))

(defclass ticking () ())
(defmethod tui:tui-init ((p ticking)) (values 0 (tui:tick 0)))
(defmethod tui:tui-update ((p ticking) model (m tui:tick-message))
  (if (>= model 2) (values model :quit) (values (1+ model) (tui:tick 0))))
(defmethod tui:tui-update ((p ticking) model (m tui:message)) (values model nil))
(defmethod tui:tui-view ((p ticking) model canvas) (tui:draw-text canvas 0 0 (princ-to-string model)))

(deftest ticks-and-tasks
  (with-emulator (term 10 2)
    (let ((backend (make-instance 'scripted-backend :term term
                                                    :input (make-list 50 :initial-element ""))))
      (ok (= 2 (tui:run-tui (make-instance 'ticking) :backend backend :alt-screen nil))))))

(defclass crashing () ())
(defmethod tui:tui-view ((p crashing) model canvas) (declare (ignore model canvas)))
(defmethod tui:tui-update ((p crashing) model m) (declare (ignore model m)) (error "boom"))

(deftest terminal-restored-on-error
  (with-emulator (term 10 2)
    (let ((backend (make-instance 'scripted-backend :term term :input (list "x"))))
      (ok (signals (tui:run-tui (make-instance 'crashing) :backend backend :alt-screen nil)
                   'simple-error))
      (ok (stopped backend))
      (ng (tp:terminal-mode term :bracketed-paste)))))

(defclass ending (counter)
  ((ends :initform '() :accessor ends :documentation "(reason model terminal-given-back-p), newest first.")
   (backend :initarg :backend :reader ending-backend)))

(defmethod tui:tui-update ((p ending) model (m tui:key-message))
  (if (eq :x (tui:key-message-key m)) (error "boom") (call-next-method)))

(defmethod tui:tui-end ((p ending) model reason)
  (push (list reason model (stopped (ending-backend p))) (ends p)))

(deftest tui-end-once-on-every-way-out
  (with-emulator (term 20 4)
    (flet ((run (&rest input)
             (let* ((backend (make-instance 'scripted-backend :term term :input input))
                    (program (make-instance 'ending :backend backend)))
               (values (handler-case (tui:run-tui program :backend backend :alt-screen nil)
                         (simple-error () :signalled))
                       (ends program)))))
      (testing "quit"
        (multiple-value-bind (model ends) (run "++" "q")
          (ok (eql 2 model))
          (ok (equal '((:quit 2 t)) ends) "the terminal is given back first")))
      (testing "end of input"
        (multiple-value-bind (model ends) (run "+")
          (ok (eql 1 model) "the model is still returned")
          (ok (equal '((:input-end 1 t)) ends))))
      (testing "an error"
        (multiple-value-bind (model ends) (run "+" "x")
          (ok (eq :signalled model))
          (ok (equal '((:error 1 t)) ends)))))))

(define-condition task-trouble (error) ())

(defclass task-starter (ending) ())

(defmethod tui:tui-init ((p task-starter))
  (values 0 (tui:task (lambda () (error 'task-trouble)))))

(deftest an-error-in-a-task
  (with-emulator (term 20 4)
    (let* ((backend (make-instance 'waiting-backend :term term))
           (program (make-instance 'task-starter :backend backend))
           (caller (bt2:current-thread)) (thread nil))
      (ok (signals (handler-bind ((task-trouble
                                    (lambda (c) (declare (ignore c))
                                      (setf thread (bt2:current-thread)))))
                     (tui:run-tui program :backend backend :alt-screen nil))
                   'task-trouble)
          "reaches the caller of RUN-TUI")
      (ok (eq caller thread) "on the loop's thread")
      (ok (equal '((:error 0 t)) (ends program)) "TUI-END hears of it, the terminal is back"))))

(defclass bad-ending (ending) ())

(defmethod tui:tui-end ((p bad-ending) model reason)
  (declare (ignore model reason))
  (error 'type-error :datum p :expected-type 'nil))

(deftest an-error-in-tui-end
  (with-emulator (term 20 4)
    (flet ((run (&rest input)
             (let ((backend (make-instance 'scripted-backend :term term :input input)))
               (tui:run-tui (make-instance 'bad-ending :backend backend)
                            :backend backend :alt-screen nil))))
      (ok (signals (run "q") 'type-error))
      (let ((warnings 0))
        (ok (signals (handler-bind ((warning (lambda (c) (incf warnings) (muffle-warning c))))
                       (run "x"))
                     'simple-error)
            "does not replace the error that ended the loop")
        (ok (= 1 warnings) "and is reported as a warning")))))

(defclass waiting-backend (scripted-backend)
  ((lock :initform (bt2:make-lock) :reader lock)
   (ready :initform (bt2:make-condition-variable) :reader ready)
   (woken :initform nil :accessor woken)
   (timeouts :initform '() :accessor timeouts))
  (:documentation "Its read waits for BACKEND-WAKE, whatever the timeout (at most 10 s)."))

(defmethod tui:backend-wake ((b waiting-backend))
  (bt2:with-lock-held ((lock b))
    (setf (woken b) t)
    (bt2:condition-notify (ready b))))

(defmethod tui:backend-read ((b waiting-backend) &key timeout)
  ;; A function in INPUT is called for the string to hand out.
  (push timeout (timeouts b))
  (if (input b)
      (let ((next (pop (input b))))
        (octets (if (functionp next) (funcall next) next)))
      (bt2:with-lock-held ((lock b))
        (loop until (shiftf (woken b) nil)
              do (unless (bt2:condition-wait (ready b) (lock b) :timeout 10)
                   (error "not woken")))
        (octets ""))))

(defclass listening ()
  ((commands :initarg :commands :initform '() :reader commands))
  (:documentation "Its model is the list of messages, newest first; :STOP quits."))

(defmethod tui:tui-init ((p listening)) (values '() (apply #'tui:batch (commands p))))

(defmethod tui:tui-update ((p listening) model message)
  (values (cons (if (tui:key-message-p message) (tui:key-message-key message) message) model)
          (when (eq message :stop) :quit)))

(defmethod tui:tui-view ((p listening) model canvas)
  (declare (ignore model canvas)))

(deftest tui-send-wakes-the-loop
  (with-emulator (term 20 4)
    (flet ((run (backend &rest commands)
             (tui:run-tui (make-instance 'listening :commands commands)
                          :backend backend :alt-screen nil)))
      (testing "a read without a timeout returns when a message is sent"
        (ok (equal '(:stop) (run (make-instance 'waiting-backend :term term)
                                 (tui:task (lambda () :stop))))))
      (testing "a tick far away does not lengthen the read"
        (let ((backend (make-instance 'waiting-backend :term term)))
          (run backend (tui:tick 60) (tui:task (lambda () :stop)))
          (ok (every (lambda (timeout) (<= 0 timeout 0.05)) (timeouts backend)))))
      (testing "a wake between the bytes of one key does not split it"
        (flet ((send (message) (lambda () (tui:tui-send message) "")))
          (ok (equal '(:stop :arrow-up :first)
                     (run (make-instance 'waiting-backend
                                         :term term :input (list (string #\Esc) (send :first)
                                                                 "[A" (send :stop))))))))
      (testing "the default does nothing"
        (ok (null (tui:backend-wake (make-instance 'tui:tui-backend))))))))

(defun spin (seconds)
  "Pass SECONDS. A SLEEP may last much longer: macOS coalesces the timers of
background processes."
  (loop with end = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        while (< (get-internal-real-time) end)))

(deftest a-held-escape-waits-for-its-rest
  (with-emulator (term 20 4)
    (flet ((run (&rest input)
             (let ((backend (make-instance 'waiting-backend :term term :input input)))
               (values (tui:run-tui (make-instance 'listening :commands '())
                                    :backend backend :alt-screen nil)
                       (reverse (timeouts backend)))))
           (send (message &optional (seconds 0))
             (lambda () (spin seconds) (tui:tui-send message) ""))
           (nothing (seconds) (lambda () (spin seconds) "")))
      (testing "an empty read that came at once is no timeout"
        (ok (equal '(:stop :arrow-up)
                   (run (string #\Esc) (nothing 0) "[A" (send :stop)))))
      (testing "a lone one is Escape once the poll time is over"
        (multiple-value-bind (messages timeouts)
            (run (string #\Esc) (nothing 1/200) (nothing 1/20) (send :stop))
          (ok (equal '(:stop :escape) messages))
          (ok (<= 0 (third timeouts) 0.046) "the second read waits for the rest of the time only")))
      (testing "messages that keep coming do not hold it back"
        (let ((messages (reverse (apply #'run (string #\Esc)
                                        (append (loop repeat 20 collect (send :news 1/100))
                                                (list (send :stop)))))))
          (ok (member :escape messages))
          (ok (<= (position :escape messages) 5) "after 50 ms, at least 10 ms a message"))))))

(defclass drawing (listening) ()
  (:documentation "Draws the number of messages on every row."))

(defmethod tui:tui-view ((p drawing) model canvas)
  (dotimes (y (tui:canvas-rows canvas))
    (tui:draw-text canvas 0 y (format nil "row ~D of ~D" (length model) (tui:canvas-cols canvas)))))

(defclass counting-backend (scripted-backend)
  ((starts :initform 0 :accessor starts) (stops :initform 0 :accessor stops)))

(defmethod tui:backend-start :before ((b counting-backend) &key alt-screen mouse)
  (declare (ignore alt-screen mouse))
  (incf (starts b)))

(defmethod tui:backend-stop :before ((b counting-backend)) (incf (stops b)))

(deftest suspend-hands-the-terminal-over
  (with-emulator (term 20 3)
    (let* ((backend (make-instance 'scripted-backend :term term :input (list "x")))
           (during '())
           (after nil)
           (child (lambda ()
                    (setf during (list (stopped backend) (tp:terminal-mode term :bracketed-paste)))
                    (setf (stopped backend) nil (started backend) nil)
                    (tp:terminal-feed term (octets (format nil "~C[2J~C[Hchild was here" #\Esc #\Esc)))
                    :edited))
           (model (tui:run-tui
                   (make-instance 'drawing
                                  :commands (list (tui:suspend child)
                                                  (tui:suspend (lambda ()
                                                                 (setf after (started backend))
                                                                 nil))))
                   :backend backend :alt-screen nil)))
      (ok (equal '(t nil) during) "stopped, modes off, while the function runs")
      (ok after "started again after it")
      (ok (equal '(:x :edited) model) "its value is a message, NIL is none")
      (ok (equal '("row 2 of 20" "row 2 of 20" "row 2 of 20")
                 (mapcar (lambda (line) (string-right-trim " " line))
                         (getf (tp:terminal-snapshot term) :lines)))
          "the next frame is drawn in full"))))

(deftest suspend-size-change
  (with-emulator (term 20 3)
    (let ((model (tui:run-tui
                  (make-instance 'listening
                                 :commands (list (tui:suspend (lambda ()
                                                                (tp:terminal-resize term 12 2)
                                                                :back))))
                  :backend (make-instance 'scripted-backend :term term) :alt-screen nil)))
      (ok (eq :back (first model)))
      (ok (tui:resize-message-p (second model)) "the program hears of the new size first")
      (ok (= 12 (tui:resize-message-cols (second model))))
      (ok (= 2 (length model)) "once"))))

(deftest suspend-errors
  (with-emulator (term 20 3)
    (flet ((run (backend)
             (tui:run-tui (make-instance 'listening
                                         :commands (list (tui:suspend (lambda () (error "no editor")))))
                          :backend backend :alt-screen nil)))
      (testing "an error leaves the loop with the terminal given back once"
        (let ((backend (make-instance 'counting-backend :term term)))
          (ok (signals (run backend) 'simple-error))
          (ok (equal '(1 1) (list (starts backend) (stops backend))))))
      (testing "CONTINUE takes the terminal again"
        (let ((backend (make-instance 'counting-backend :term term :input (list "a"))))
          (ok (equal '(:a) (handler-bind ((simple-error #'continue)) (run backend))))
          (ok (equal '(2 2) (list (starts backend) (stops backend)))))))))

(defclass repairable (drawing) ((broken :initform t :accessor broken))
  (:documentation "Its view fails until it is repaired."))

(defmethod tui:tui-view :before ((p repairable) model canvas)
  (declare (ignore model canvas))
  (when (broken p)
    (with-simple-restart (repair "Repair it.") (invoke-debugger (make-condition 'simple-error)))
    (setf (broken p) nil)))

;; What the debugger prints belongs on the main screen: an uncaught error under
;; --disable-debugger is reported before anything unwinds.
(deftest the-debugger-gets-the-terminal
  (with-emulator (term 20 3)
    (let* ((backend (make-instance 'counting-backend :term term :input (list "x")))
           (during '())
           (outer (lambda (condition hook)
                    (declare (ignore condition hook))
                    (push (list (stops backend) (tp:terminal-active-screen term)
                                (tp:terminal-mode term :bracketed-paste))
                          during)
                    (setf (stopped backend) nil (started backend) nil)
                    (invoke-restart 'repair)))
           (model (let ((*debugger-hook* outer)
                        #+sbcl (sb-ext:*invoke-debugger-hook* outer))
                    (tui:run-tui (make-instance 'repairable) :backend backend))))
      (ok (equal '((1 :primary nil)) during) "it is given back before the debugger comes")
      (ok (equal '(2 2) (list (starts backend) (stops backend))) "a restart takes it again")
      (ok (equal '(:x) model) "and the program goes on")
      (ng (tp:terminal-mode term :bracketed-paste)))))

(defclass write-counting-backend (scripted-backend)
  ((writes :initform 0 :accessor writes)))

(defmethod tui:backend-write :after ((b write-counting-backend) octets)
  (declare (ignore octets))
  (incf (writes b)))

(deftest an-idle-program-writes-nothing
  (with-emulator (term 20 3)
    (flet ((writes-of (&rest input)
             (let ((backend (make-instance 'write-counting-backend :term term :input input)))
               (tui:run-tui (make-instance 'counter) :backend backend :alt-screen nil)
               (writes backend))))
      (ok (= 3 (writes-of)) "the modes, the first frame, the modes back")
      (ok (= 3 (apply #'writes-of (make-list 20 :initial-element ""))) "reads that time out")
      (ok (= 5 (writes-of "" "+" "" "+" "")) "a frame for each message"))))

(defclass recording-log (stack-log:log-backend)
  ((records :initform '() :accessor records :documentation "(level message . fields), newest first.")))

(defmethod stack-log:backend-log ((log recording-log) level logger-name message
                                  &key fields layout format)
  (declare (ignore logger-name layout format))
  (push (list* level message fields) (records log)))

(defclass broken-pipe-backend (scripted-backend) ()
  (:documentation "Writes fail once the input is used up."))

(defmethod tui:backend-write :before ((b broken-pipe-backend) octets)
  (declare (ignore octets))
  (unless (input b) (error "broken pipe")))

(deftest what-is-logged
  (with-emulator (term 20 3)
    (flet ((records-of (level program-class backend-class &rest input)
             (let* ((log (make-instance 'recording-log))
                    (stack-log:*log-backend* log) (stack-log:*log-level* level)
                    (stack-log:*log-async* nil) (stack-log:*log-filters* nil)
                    (backend (make-instance backend-class :term term :input input)))
               (handler-bind ((warning #'muffle-warning))
                 (ignore-errors
                   (tui:run-tui (make-instance program-class :backend backend)
                                :backend backend :alt-screen nil)))
               (reverse (records log)))))
      (testing "a run"
        (let ((records (records-of :debug 'ending 'scripted-backend "+secret" "q")))
          (ok (equal '(:debug :debug) (mapcar #'first records)) "its start and its end")
          (ok (search "QUIT" (string-upcase (prin1-to-string (second records)))))
          (ok (not (search "secret" (prin1-to-string records))) "never what was typed")))
      (testing "nothing below :DEBUG when all is well"
        (ok (null (records-of :info 'ending 'scripted-backend "q"))))
      (testing "errors that nobody would see"
        (let ((records (records-of :info 'ending 'broken-pipe-backend "+")))
          (ok (equal '(:error) (mapcar #'first records)))
          (ok (search "broken pipe" (prin1-to-string records)) "the teardown failed"))
        (let ((records (records-of :info 'bad-ending 'scripted-backend "x")))
          (ok (equal '(:error) (mapcar #'first records)) "an error in TUI-END after an error"))))))

(define-condition start-trouble (error) ())

(defclass unstartable-backend (scripted-backend)
  ((stop-fails :initarg :stop-fails :initform nil :reader stop-fails))
  (:documentation "Its start fails halfway: something is set, and nothing can be written."))
(defmethod tui:backend-start :after ((b unstartable-backend) &key alt-screen mouse)
  (declare (ignore alt-screen mouse))
  (error 'start-trouble))
(defmethod tui:backend-write ((b unstartable-backend) octets)
  (declare (ignore octets))
  (error "write on a backend that is not started"))
(defmethod tui:backend-stop :after ((b unstartable-backend))
  (when (stop-fails b) (error "stop failed")))

(deftest a-start-that-fails
  (with-emulator (term 20 3)
    (flet ((records-of (backend)
             (let* ((log (make-instance 'recording-log))
                    (stack-log:*log-backend* log) (stack-log:*log-level* :info)
                    (stack-log:*log-async* nil) (stack-log:*log-filters* nil))
               (ok (signals (tui:run-tui (make-instance 'ending :backend backend) :backend backend)
                            'start-trouble)
                   "the caller gets the condition of the start")
               (reverse (records log)))))
      (let ((backend (make-instance 'unstartable-backend :term term)))
        (ok (null (records-of backend)) "no word of modes that were never set")
        (ok (stopped backend) "what the start had set is given back"))
      (testing "giving it back fails too"
        (let ((records (records-of (make-instance 'unstartable-backend :term term :stop-fails t))))
          (ok (equal '(:error) (mapcar #'first records)))
          (ok (search "stop failed" (prin1-to-string records))))))))
