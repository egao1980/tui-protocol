(in-package #:tui-protocol/tests)

;;; Round trips: whatever the emulator's ENCODE-* produce, the decoder must
;;; turn back into the same event.

(defun decode-all (bytes &key split)
  (let ((d (tui:make-input-decoder)))
    (append (if split
                (loop for b across bytes
                      append (tui:decode-input d (make-array 1 :element-type '(unsigned-byte 8)
                                                               :initial-element b)))
                (tui:decode-input d bytes))
            (tui:flush-input d))))

(defun key-round-trip (term key &rest args &key text modifiers &allow-other-keys)
  (let* ((bytes (apply #'tp:encode-key term key args))
         (messages (decode-all bytes))
         (split (decode-all bytes :split t))
         (m (first messages)))
    (and (= 1 (length messages))
         (equalp messages split)
         (tui:key-message-p m)
         (eq (tui:key-message-key m) key)
         (equal (sort (copy-list (tui:key-message-modifiers m)) #'string<)
                (sort (copy-list modifiers) #'string<))
         ;; With Ctrl/Alt the terminal sends no text, so there is none to compare.
         (or (null text) (intersection modifiers '(:ctrl :alt))
             (equal (tui:key-message-text m) text)))))

(defparameter *keys*
  '((:a :text "a") (:z :text "z") (:a :text "A" :modifiers (:shift))
    (:digit-1 :text "1") (:digit-1 :text "!" :modifiers (:shift)) (:space :text " ")
    (:minus :text "-") (:slash :text "?" :modifiers (:shift))
    (:enter) (:tab) (:backspace) (:escape)
    (:arrow-up) (:arrow-down) (:arrow-left) (:arrow-right) (:home) (:end)
    (:page-up) (:page-down) (:insert) (:delete)
    (:f1) (:f2) (:f3) (:f4) (:f5) (:f6) (:f7) (:f8) (:f9) (:f10) (:f11) (:f12)
    (:c :text "c" :modifiers (:ctrl)) (:x :text "x" :modifiers (:alt))
    (:arrow-up :modifiers (:ctrl)) (:arrow-right :modifiers (:shift))
    (:arrow-left :modifiers (:alt :shift)) (:f5 :modifiers (:ctrl))
    (:delete :modifiers (:alt)) (:home :modifiers (:ctrl)) (:tab :modifiers (:shift))))

(deftest keys-round-trip
  (with-emulator (term 10 2)
    (dolist (k *keys*)
      (ok (apply #'key-round-trip term k) (format nil "~S" k)))))

(deftest keys-round-trip-in-application-cursor-mode
  (with-emulator (term 10 2)
    (tp:terminal-feed term (octets (format nil "~C[?1h" #\Esc)))
    (dolist (k '((:arrow-up) (:arrow-left) (:home) (:end)))
      (ok (apply #'key-round-trip term k) (format nil "~S" k)))))

(deftest non-ascii-text
  (let ((m (first (decode-all (octets "é")))))
    (ok (equal (tui:key-message-text m) "é"))
    (ok (eq (tui:key-message-key m) :unidentified))))

(deftest mouse-round-trip
  (with-emulator (term 20 10)
    (dolist (format '("1006h" nil))
      (tp:terminal-feed term (octets (format nil "~C[?1002h" #\Esc)))
      (when format (tp:terminal-feed term (octets (format nil "~C[?~A" #\Esc format))))
      (dolist (event '((:left :press 3 4 ()) (:left :release 3 4 ()) (:right :press 0 0 (:shift))
                       (:wheel-up :press 5 5 ()) (:left :motion 6 2 ()) (:middle :press 1 1 (:ctrl))))
        (destructuring-bind (button action x y mods) event
          (let ((m (first (decode-all (tp:encode-mouse term button action x y :modifiers mods)))))
            (ok (and (tui:mouse-message-p m)
                     (= x (tui:mouse-message-x m)) (= y (tui:mouse-message-y m))
                     (eq action (tui:mouse-message-action m))
                     ;; X10 releases carry no button.
                     (or (and (null format) (eq action :release))
                         (eq button (tui:mouse-message-button m)))
                     (equal mods (tui:mouse-message-modifiers m)))
                (format nil "~A ~S" (or format "x10") event)))))
      (tp:terminal-feed term (octets (format nil "~C[?1006l" #\Esc))))))

(deftest paste-and-focus
  (with-emulator (term 10 2)
    (tp:terminal-feed term (octets (format nil "~C[?2004h~C[?1004h" #\Esc #\Esc)))
    (let ((ms (decode-all (concatenate '(vector (unsigned-byte 8))
                                       (tp:encode-paste term "a b") (tp:encode-focus term nil)
                                       (tp:encode-key term :a :text "a")))))
      (ok (= 3 (length ms)))
      (ok (equal (tui:paste-message-text (first ms)) "a b"))
      (ok (not (tui:focus-message-focused-p (second ms))))
      (ok (eq :a (tui:key-message-key (third ms)))))
    ;; A paste split byte by byte still arrives whole.
    (let ((ms (decode-all (tp:encode-paste term "split me") :split t)))
      (ok (equal (mapcar #'tui:paste-message-text ms) '("split me"))))))

(deftest lone-escape-needs-flush
  (let ((d (tui:make-input-decoder)))
    (ok (null (tui:decode-input d (octets (string #\Esc)))))
    (ok (eq :escape (tui:key-message-key (first (tui:flush-input d)))))))

(defun key-of (m)
  "M as (key text . modifiers)."
  (if (tui:key-message-p m)
      (list* (tui:key-message-key m) (tui:key-message-text m) (tui:key-message-modifiers m))
      m))

(defun keys-of (&rest bytes)
  "The keys BYTES give; the same whole and byte by byte, or :DIFFERENT."
  (let* ((bytes (coerce bytes '(vector (unsigned-byte 8))))
         (whole (mapcar #'key-of (decode-all bytes)))
         (split (mapcar #'key-of (decode-all bytes :split t))))
    (if (equal whole split) whole :different)))

(deftest malformed-utf-8
  (let ((bad (list :unidentified (string (code-char #xFFFD)))))
    (ok (equal (list bad bad bad bad) (keys-of #xFF #xFF #xFF #xFF)))
    (ok (equal (list bad '(:a "a") '(:b "b")) (keys-of #xE9 97 98))
        "a Latin-1 byte does not take the next keys")
    (ok (equal (list bad '(:arrow-up nil)) (keys-of #xE9 27 91 65)) "nor a sequence")
    (ok (equal (list bad '(:a "a")) (keys-of #xE2 #x82 97)) "one U+FFFD for a cut character")
    (ok (equal (list bad) (keys-of #xE2 #x82)) "cut by the end of the input")
    (ok (equal (list bad bad bad) (keys-of #xED #xA0 #x80)) "a surrogate"))
  (testing "in a paste"
    (let ((bytes (coerce (append '(27 91 50 48 48 126 97 #xFF #xE9 98) '(27 91 50 48 49 126))
                         '(vector (unsigned-byte 8)))))
      (dolist (split '(nil t))
        (let ((m (decode-all bytes :split split)))
          (ok (equal (format nil "a~C~Cb" (code-char #xFFFD) (code-char #xFFFD))
                     (tui:paste-message-text (first m)))))))))

(deftest code-points-no-character-has
  (flet ((csi (string) (apply #'keys-of 27 91 (map 'list #'char-code string))))
    (ok (null (csi "1114112u")))
    (ok (null (csi "55296u")) "a surrogate")
    (ok (null (csi "27;5;99999999999~")))
    (ok (equal '((:a "a")) (csi "97u")))))

(deftest the-character-of-a-key
  (flet ((key (&rest bytes)
           (first (decode-all (coerce bytes '(vector (unsigned-byte 8))))))
         (csi (string)
           (first (decode-all (concatenate '(vector (unsigned-byte 8)) '(27 91)
                                           (map 'list #'char-code string))))))
    (testing "Ctrl and a character above ASCII: the character, and no typed text"
      (dolist (m (list (csi "233;5u") (csi "27;5;233~")))
        (ok (eql (code-char 233) (tui:key-message-char m)))
        (ok (null (tui:key-message-text m)))
        (ok (equal '(:ctrl) (tui:key-message-modifiers m)))))
    (testing "a typed character"
      (ok (eql #\a (tui:key-message-char (key 97))))
      (ok (eql (code-char 233) (tui:key-message-char (key 195 169)))))
    (testing "Alt and a character"
      (ok (eql (code-char #x436) (tui:key-message-char (key 27 208 182)))))
    (testing "keys that are no character, and a control byte, which does not say which"
      (dolist (m (list (csi "A") (csi "13;5u") (key 13) (key 1)))
        (ok (null (tui:key-message-char m)))))))

(deftest flushed-bytes-are-plain-keys
  (ok (equal '((:bracket-left "[" :alt)) (keys-of 27 91)) "Alt+[")
  (ok (equal '((:o "O" :shift :alt)) (keys-of 27 79)) "Alt+O")
  (ok (equal '((:bracket-left "[" :alt) (:digit-1 "1") (:semicolon ";")) (keys-of 27 91 49 59)))
  (ok (equal '((:escape nil) (:escape nil)) (keys-of 27 27))))

(deftest random-input-never-fails
  (let ((seed 21) (failures '()))
    (flet ((next (n)
             (setf seed (mod (+ (* seed 1103515245) 12345) (expt 2 31)))
             (mod (ash seed -8) n)))
      (dotimes (i 3000)
        (let ((bytes (make-array (1+ (next 12)) :element-type '(unsigned-byte 8))))
          (dotimes (k (length bytes))
            (setf (aref bytes k)
                  ;; mostly bytes that begin or end sequences
                  (if (zerop (next 3))
                      (next 256)
                      (aref #(27 91 79 60 77 109 59 49 57 126 117 32 200 127 0) (next 15)))))
          (handler-case (progn (decode-all bytes) (decode-all bytes :split t))
            (error (c) (push (list bytes c) failures))))))
    (ok (null failures))))

(deftest char-key-lookup
  (ok (equal (multiple-value-list (tui:char-key #\a)) '(:a nil)))
  (ok (equal (multiple-value-list (tui:char-key #\?)) '(:slash t)))
  (ok (eq :unidentified (tui:char-key #\é))))
