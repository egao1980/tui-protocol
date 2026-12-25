(in-package #:tui-protocol)

;;; Control characters in drawn text (tui-protocol#4). A terminal acts on a
;;; control instead of showing it, so a control in a cell would make the screen
;;; and the canvas disagree, and text could inject escape sequences. Every
;;; character drawn falls in one CLASS (CONTROL-CHAR-CLASS):
;;;   "tab"      U+0009
;;;   "c0"       U+0000-U+001F but the tab (ESC, CR, LF, BS, BEL, ...)
;;;   "del"      U+007F
;;;   "c1"       U+0080-U+009F (NEL, CSI, OSC, ST, ...)
;;;   "graphic"  everything else, wide characters and combining marks too
;;; and the class gets an ACTION (CONTROL-CHAR-ACTION):
;;;   :DRAW        drawn as it is
;;;   :EXPAND-TAB  DRAW-TEXT: blank cells up to the next tab stop (a multiple
;;;                of CANVAS-TAB-WIDTH from the canvas's left edge, default
;;;                8); FILL-RECT: a blank cell; inside one cell's text: U+FFFD
;;;   :REPLACE     +CONTROL-REPLACEMENT+ (U+FFFD), one narrow cell
;;; The class -> action table is the policy *CONTROL-CHAR-POLICY*
;;; (policy-protocol, rule rules-and-logic): action "draw", resource the
;;; class; a permit draws, a permit with the obligation (:expand :tab-stop)
;;; expands, anything else (forbid, ask, no decision, an unmet obligation)
;;; replaces: it fails closed. POLICY-EXPLAIN on it says why a character
;;; was replaced. Each class is decided once per policy and cached.
;;; Canvas cells never hold a control: DRAW-TEXT, FILL-RECT and
;;; (SETF CANVAS-CELL) apply the actions, and the renderer applies them
;;; again to cell text and hyperlink targets before writing any byte.

(defconstant +control-replacement+ (code-char #xfffd)
  "The character a control shows as: U+FFFD REPLACEMENT CHARACTER.")

(defparameter *control-char-policy*
  (policy-protocol:make-policy
   :name "tui-control-chars"
   :combining :forbid-overrides
   :default '(forbid :id "control" :feedback "not a graphic character: shown as U+FFFD")
   :rules '((permit :id "graphic" :action "draw" :resource "graphic")
            (permit :id "tab" :action "draw" :resource "tab"
                    :obligation (:expand :tab-stop))
            (forbid :id "c0" :action "draw" :resource "c0"
                    :feedback "C0 control: shown as U+FFFD")
            (forbid :id "del" :action "draw" :resource "del"
                    :feedback "DEL: shown as U+FFFD")
            (forbid :id "c1" :action "draw" :resource "c1"
                    :feedback "C1 control: shown as U+FFFD")))
  "The policy-protocol policy deciding what drawing does with each character
class (file header). Request: action \"draw\", resource the class.")

(defun control-char-class (char)
  "CHAR's class: \"tab\", \"c0\", \"del\", \"c1\" or \"graphic\" (file header)."
  (let ((code (char-code char)))
    (cond ((= code 9) "tab")
          ((< code #x20) "c0")
          ((= code #x7f) "del")
          ((<= #x80 code #x9f) "c1")
          (t "graphic"))))

(defun %decision-action (decision)
  (if (eq (policy-protocol:decision-effect decision) :permit)
      (if (member '("expand" "tab-stop") (policy-protocol:decision-obligations decision)
                  :test #'equal)
          :expand-tab
          :draw)
      :replace))

(defun control-class-decision (class &optional (policy *control-char-policy*))
  "POLICY's DECISION for drawing a character of CLASS."
  (policy-protocol:evaluate-policy policy (list :action "draw" :resource class)
                                   :obligations '("expand")))

(defvar *control-actions* nil
  "(policy . ((class . action) ...)): the cached actions of one policy.")

(defun %control-actions ()
  (let ((cache *control-actions*)
        (policy *control-char-policy*))
    (if (and cache (eq (car cache) policy))
        (cdr cache)
        ;; "graphic" first: nearly every character looked up is one.
        (let ((table (loop for class in '("graphic" "tab" "c0" "del" "c1")
                           collect (cons class (%decision-action
                                                (control-class-decision class policy))))))
          (setf *control-actions* (cons policy table))
          table))))

(defun control-char-action (char)
  "What drawing does with CHAR: :DRAW, :EXPAND-TAB or :REPLACE (file header)."
  (cdr (assoc (control-char-class char) (%control-actions) :test #'string=)))

(defun %clean-text (string)
  "STRING with every character whose action is not :DRAW as U+FFFD; STRING
itself when there is none."
  (if (every (lambda (ch) (eq (control-char-action ch) :draw)) string)
      string
      (map 'string (lambda (ch) (if (eq (control-char-action ch) :draw) ch +control-replacement+))
           string)))

(defun %clean-cell (cell)
  "CELL, or a copy whose text has no control (%CLEAN-TEXT)."
  (let* ((text (tp:cell-text cell))
         (clean (%clean-text text)))
    (if (eq clean text)
        cell
        (tp:make-cell :text clean :width (tp:cell-width cell) :style (tp:cell-style cell)))))
