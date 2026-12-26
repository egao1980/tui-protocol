(in-package #:tui-protocol/widgets/tests)

;;; The widget protocol and WIDGET-PROGRAM.

(deftest view-records-size
  (let ((vp (make-instance 'w:viewport :lines '("a"))))
    (ok (= 80 (w:widget-width vp)))
    (ok (= 24 (w:widget-height vp)))
    (draw vp 12 3)
    (ok (= 12 (w:widget-width vp)))
    (ok (= 3 (w:widget-height vp)))
    (w:widget-view vp (tui:sub-canvas (tui:make-canvas 30 10) 5 5 7 2))
    (ok (equal '(7 2) (list (w:widget-width vp) (w:widget-height vp))) "a sub-canvas's size")))

(deftest update-returns-the-widget
  (let ((input (make-instance 'w:text-input)))
    (multiple-value-bind (widget command event) (w:widget-update input (first (chars "a")))
      (ok (eq input widget) "updated in place and returned")
      (ok (null command))
      (ok (null event)))
    (multiple-value-bind (widget command event)
        (w:widget-update input (tui:make-resize-message :cols 10 :rows 3))
      (ok (eq input widget))
      (ok (null command))
      (ok (null event)))))

(deftest unfocused-ignores-keys-and-paste
  (let ((input (make-instance 'w:text-input :focused nil :value "x")))
    (feed input "abc" (paste "zz") (key :backspace))
    (ok (string= "x" (w:text-input-value input)))
    (ok (null (inverse-cells (draw input 10 2))) "no cursor drawn"))
  (let ((list (make-instance 'w:select-list :items '(a b c) :focused nil)))
    (feed list (key :arrow-down))
    (ok (= 0 (w:select-list-selected list)))))

(deftest release-events-are-ignored
  (let ((input (make-instance 'w:text-input)))
    (feed input (tui:make-key-message :key :a :text "a" :action :release)
          (tui:make-key-message :key :b :text "b" :action :repeat))
    (ok (string= "b" (w:text-input-value input)))))

(deftest widget-program-init-command
  (let* ((spinner (make-instance 'w:spinner :interval 0.25))
         (program (w:make-widget-program spinner)))
    (multiple-value-bind (model command) (tui:tui-init program)
      (ok (eq spinner model))
      (ok (= 0.25 (tui:tick-message-time (tick-of command)))))))
