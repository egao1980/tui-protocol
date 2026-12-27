(in-package #:tui-protocol/widgets/tests)

;;; Characters made of several code points (UAX 29), with a Unicode backend
;;; loaded (tui-protocol/graphemes).

(defparameter *clusters*
  (list (list "skin tone" (u #x1F44D #x1F3FD) 4)
        (list "family" (u #x1F468 #x200D #x1F469 #x200D #x1F467) 6)
        (list "flag" (u #x1F1E9 #x1F1EA) 2)
        (list "two accents" (u "e" #x301 #x323) 1)
        (list "keycap" (u "1" #xFE0F #x20E3) 1)
        (list "conjunct" (u #x915 #x94D #x937) 2))
  "Name, text and cells of one character each.")

(deftest a-cluster-is-one-character
  (loop for (name text) in *clusters*
        for n = (length text)
        do (testing name
             (let ((in (input)))
               (feed in "a" text)
               (ok (equal (list 0 (1+ n)) (cursor in)) "typed")
               (feed in "b" (key :arrow-left) (key :arrow-left))
               (ok (equal '(0 1) (cursor in)) "left")
               (feed in (key :arrow-right))
               (ok (equal (list 0 (1+ n)) (cursor in)) "right")
               (feed in (key :backspace))
               (ok (string= "ab" (w:text-input-value in)) "backspace")
               (feed in (paste text) (key :arrow-left) (key :delete))
               (ok (string= "ab" (w:text-input-value in)) "delete")
               (feed in (paste text) (key :arrow-left :shift))
               (ok (equal (list (1+ n) 1) (multiple-value-list (w:text-input-selection in)))
                   "shift and left")))))

(deftest a-row-of-flags
  (let ((in (input :value (u #x1F1E9 #x1F1EA #x1F1EB #x1F1F7 #x1F1EF #x1F1F5))))
    (feed in (key :arrow-left))
    (ok (equal '(0 4) (cursor in)))
    (feed in (key :backspace))
    (ok (string= (u #x1F1E9 #x1F1EA #x1F1EF #x1F1F5) (w:text-input-value in)))
    (ok (equal '(0 2) (cursor in)))))

(deftest words-and-places-keep-clusters-whole
  (let* ((thumb (u #x1F44D #x1F3FD))
         (in (input :value (concatenate 'string "ab " thumb thumb " cd"))))
    (feed in (key :arrow-left :ctrl) (key :arrow-left :ctrl))
    (ok (equal '(0 0) (cursor in)) "word left")
    (feed in (key :arrow-right :ctrl) (key :arrow-right :ctrl))
    (ok (equal '(0 10) (cursor in)) "word right")
    (w:text-input-select in 4)
    (ok (equal '(0 3) (cursor in)) "a place inside goes to the nearest bound")
    (setf (w:text-input-value in) (format nil "~a~%abc" thumb))
    (feed in (key :arrow-up))
    (ok (equal '(0 0) (cursor in)) "up does not land inside")))

(deftest an-edit-that-joins-characters
  (testing "what is typed before a modifier takes it"
    (let ((in (input :value (u #x1F3FD))))
      (feed in (key :home) (u #x1F44D))
      (ok (equal '(0 2) (cursor in)))
      (feed in (key :backspace))
      (ok (string= "" (w:text-input-value in)))))
  (testing "two halves of a flag come together"
    (let ((in (input :value (u #x1F1E9 "x" #x1F1EA))))
      (feed in (key :home) (key :arrow-right) (key :delete))
      (ok (equal '(0 2) (cursor in)))))
  (testing "undo"
    (let ((in (input :value "a")))
      (feed in (u #x1F44D #x1F3FD) (key :backspace) (key :z :ctrl))
      (ok (string= (u "a" #x1F44D #x1F3FD) (w:text-input-value in)))
      (ok (equal '(0 3) (cursor in))))))

(deftest cells-and-cuts-of-clusters
  (loop for (name text cells) in *clusters*
        do (testing name
             (ok (= cells (w:runs-width text)) "the cells are those drawn")
             (ok (= cells (tui:draw-text (tui:make-canvas 10 1) 0 0 text)))
             (let ((two (concatenate 'string text text)))
               (ok (equal (list text text)
                          (mapcar #'w:runs-string (w:wrap-runs two (1- (* 2 cells)))))
                   "wrapped between them")
               (ok (string= text (w:runs-string
                                  (w:truncate-runs two (1- (* 2 cells)) :ellipsis "")))
                   "cut between them"))))
  (testing "the cursor covers the whole character"
    (let ((in (input :prompt "" :value (u #x1F44D #x1F3FD "a"))))
      (setf (w:widget-focused-p in) t)
      (feed in (key :home))
      (ok (equal '((0 0) (1 0) (2 0) (3 0)) (inverse-cells (draw in 10 1)))))))

(deftest without-a-unicode-backend
  (let ((backends (unicode:unicode-backends)))
    (unwind-protect
         (progn
           (mapc #'unicode:unregister-unicode-backend backends)
           (let ((in (input :value (u "ae" #x301 #x323))))
             (feed in (key :backspace))
             (ok (string= "a" (w:text-input-value in)) "marks stay with their letter")))
      (mapc #'unicode:register-unicode-backend (reverse backends)))
    (ok (equal backends (unicode:unicode-backends)))))

(deftest a-long-line-takes-one-look-at-its-clusters
  (let* ((text (make-string 20000 :initial-element (code-char #x4E2D)))
         (in (input :value text))
         (start (get-internal-real-time)))
    (feed in (key :arrow-left :ctrl))
    (draw in 80 24)
    (ok (equal '(0 0) (cursor in)))
    (ok (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second)))))
