(in-package #:tui-protocol/tests)

;;; A scripted in-memory backend: input chunks are handed out one per read;
;;; output goes to an emulator so the test can look at the screen.

(defclass scripted-backend (tui:tui-backend)
  ((input :initarg :input :accessor input)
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
