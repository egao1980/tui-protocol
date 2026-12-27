(in-package #:tui-protocol)

;;; ------------------------------------------------------------------
;;; Program

(defgeneric tui-init (program)
  (:documentation "→ (values model command). COMMAND may be NIL.")
  (:method (program) (declare (ignore program)) (values nil nil)))

(defgeneric tui-update (program model message)
  (:documentation "→ (values model command) after MESSAGE.")
  (:method (program model message)
    (declare (ignore program message))
    (values model nil)))

(defgeneric tui-view (program model canvas)
  (:documentation "Draw MODEL on CANVAS, a fresh blank canvas the size of the
terminal. The return value is ignored."))

(defgeneric tui-end (program model reason)
  (:documentation "Called once when RUN-TUI is over, on its thread, after the
terminal was given back: the place to close what the program owns. MODEL is
the last one (NIL when TUI-INIT did not return). REASON is :QUIT (a command
returned it), :INPUT-END (the backend's input is gone) or :ERROR (any other
way out: an error, a throw). The value is ignored. Default: nothing. Not
called when the terminal could not be started. After :ERROR an error in here
becomes a warning, so that it does not hide the first one.")
  (:method (program model reason)
    (declare (ignore program model reason))
    nil))

;;; Commands: :QUIT, (TICK seconds), (TASK function), (BATCH command …).

(defun tick (seconds &key id)
  "Command: deliver a TICK-MESSAGE after SECONDS. ID comes back as its
TICK-MESSAGE-ID: who asked for the tick."
  (check-type seconds (real 0))
  (list :tick seconds id))

(defun task (function)
  "Command: call FUNCTION on another thread; a non-NIL return value is sent back
as a message. An error in FUNCTION is signalled by RUN-TUI, as one in TUI-UPDATE
is; handle it in FUNCTION to go on."
  (check-type function function)
  (list :task function))

(defun suspend (function)
  "Command: give the terminal back, call FUNCTION on the loop's thread, take the
terminal again and draw the whole screen. For a child that needs the terminal
(an editor, a pager, a shell). A non-NIL value comes back as a message before
that frame; a RESIZE-MESSAGE comes first when the size changed meanwhile.
Ticks and sent messages wait. An error in FUNCTION leaves the loop with the
terminal given back; the restart CONTINUE goes on without a message."
  (check-type function function)
  (list :suspend function))

(defun batch (&rest commands)
  (cons :batch (remove nil commands)))

;;; ------------------------------------------------------------------
;;; Backend

(defclass tui-backend () ()
  (:documentation "Where a TUI runs: bytes in, bytes out, a size."))

(defvar *tui-backend* nil)

(defgeneric backend-start (backend &key alt-screen mouse)
  (:documentation "Take over the terminal (raw mode, alt screen, mouse, paste,
focus). → (values cols rows)."))
(defgeneric backend-stop (backend)
  (:documentation "Give the terminal back exactly as it was."))
(defgeneric backend-read (backend &key timeout)
  (:documentation "→ octets the terminal sent, empty on timeout or after
BACKEND-WAKE, NIL when input is gone."))

(defgeneric backend-wake (backend)
  (:documentation "Make the current BACKEND-READ return early (empty), or the
next one when none is running: a wake is never lost, and several may count as
one. TUI-SEND calls it, from any thread and at any time, also when BACKEND is
not started (then it does nothing). Default: nothing, so that a sent message
waits for the read's timeout (at most 50 ms).")
  (:method (backend)
    (declare (ignore backend))
    nil))
(defgeneric backend-write (backend octets))
(defgeneric backend-size (backend)
  (:documentation "→ (values cols rows), current."))

(defun %csi-private (n set-p)
  (format nil "~C[?~D~:[l~;h~]" #\Esc n set-p))

(defun %setup-sequence (alt-screen mouse)
  (apply #'concatenate 'string
         (append (when alt-screen (list (%csi-private 1049 t)))
                 (list (%csi-private 2004 t) (%csi-private 1004 t))
                 (when mouse (list (%csi-private 1002 t) (%csi-private 1006 t))))))

(defun %teardown-sequence (alt-screen mouse)
  (apply #'concatenate 'string
         (format nil "~C[0m" #\Esc)
         (append (when mouse (list (%csi-private 1006 nil) (%csi-private 1002 nil)))
                 (list (%csi-private 1004 nil) (%csi-private 2004 nil) (%csi-private 25 t))
                 (when alt-screen (list (%csi-private 1049 nil))))))

;;; ------------------------------------------------------------------
;;; Loop

(defstruct (tui-run (:constructor %make-tui-run))
  program backend alt-screen mouse
  ;; who has the terminal: :STARTING while BACKEND-START runs, T after it
  (held nil :type (member nil :starting t))
  (model nil) (screen nil) (cols 80) (rows 24)
  (decoder (make-input-decoder))
  (input-time 0)                        ; internal real time of the last input
  (inbox '())                           ; messages being handled; the loop's thread only
  (queue '()) (lock (bt2:make-lock :name "tui-queue"))
  (timers '())                          ; (due-internal-time . seconds)
  (quit nil))                           ; why the loop ends: NIL, :QUIT or :INPUT-END

(defvar *tui* nil "The running TUI, inside TUI-UPDATE / TUI-VIEW and tasks it starts.")

(defun tui-send (message &optional (run *tui*))
  "Queue MESSAGE for the running TUI and wake its loop (safe from any thread)."
  (bt2:with-lock-held ((tui-run-lock run))
    (setf (tui-run-queue run) (append (tui-run-queue run) (list message))))
  (backend-wake (tui-run-backend run))
  message)

(defstruct task-failure
  "What a task that failed sends: the loop signals CONDITION."
  condition)

(defun %run-command (run command)
  (cond ((null command))
        ((eq command :quit) (setf (tui-run-quit run) :quit))
        ((eq (first command) :tick)
         (destructuring-bind (seconds id) (rest command)
           (push (cons (+ (get-internal-real-time)
                          (round (* seconds internal-time-units-per-second)))
                       id)
                 (tui-run-timers run))))
        ((eq (first command) :task)
         (let ((function (second command)))
           (bt2:make-thread (lambda ()
                              (let ((result (handler-case (let ((*tui* run)) (funcall function))
                                              (serious-condition (c) (make-task-failure :condition c)))))
                                (when result (tui-send result run))))
                            :name "tui-task")))
        ((eq (first command) :suspend) (%suspend run (second command)))
        ((eq (first command) :batch)
         (dolist (c (rest command)) (%run-command run c)))
        (t (error 'type-error :datum command :expected-type 'tui-command))))

(defun %handle-message (run message)
  (when (task-failure-p message) (error (task-failure-condition message)))
  (multiple-value-bind (model command)
      (tui-update (tui-run-program run) (tui-run-model run) message)
    (setf (tui-run-model run) model)
    (%run-command run command)))

(defun %due-ticks (run)
  (let ((now (get-internal-real-time)) (due '()))
    (setf (tui-run-timers run)
          (remove-if (lambda (timer)
                       (when (<= (car timer) now)
                         (push (make-tick-message :time (/ now internal-time-units-per-second)
                                                  :id (cdr timer))
                               due)
                         t))
                     (tui-run-timers run)))
    (nreverse due)))

(defconstant +poll-seconds+ 0.05
  "Longest read: a backend without BACKEND-WAKE sees sent messages this often,
and a held ESC becomes the Escape key after it.")

(defun %poll-rest (run)
  "Seconds until a key that the decoder holds in part counts as complete."
  (- +poll-seconds+ (/ (- (get-internal-real-time) (tui-run-input-time run))
                       internal-time-units-per-second)))

(defun %next-timeout (run)
  "Seconds to the next tick or to the end of the wait for the rest of a key, at
most +POLL-SECONDS+."
  (loop with now = (get-internal-real-time)
        with timeout = (if (input-pending-p (tui-run-decoder run))
                           (max 0 (%poll-rest run))
                           +poll-seconds+)
        for (due) in (tui-run-timers run)
        do (setf timeout (min timeout (max 0 (/ (- due now) internal-time-units-per-second))))
        finally (return timeout)))

(defun %take-terminal (run)
  (let ((alt-screen (tui-run-alt-screen run)) (mouse (tui-run-mouse run))
        (backend (tui-run-backend run)))
    (setf (tui-run-held run) :starting)
    (multiple-value-bind (cols rows) (backend-start backend :alt-screen alt-screen :mouse mouse)
      (setf (tui-run-held run) t
            (tui-run-cols run) cols (tui-run-rows run) rows
            (tui-run-screen run) nil (tui-run-decoder run) (make-input-decoder)))
    (backend-write backend (encoding:encode-utf-8 (%setup-sequence alt-screen mouse)))))

(defun %give-terminal-back (run)
  ;; May run while an error unwinds: a failing write must not replace that
  ;; error, and the backend must still be stopped.
  (let ((backend (tui-run-backend run)))
    (ecase (shiftf (tui-run-held run) nil)
      ((nil))
      ;; The start failed, maybe halfway: the backend resets what it had set. No
      ;; mode was written, and the caller is to get the condition of the start.
      (:starting
       (handler-case (backend-stop backend)
         (error (c)
           (log:log-error "The terminal may keep what a failed start had set: resetting it failed"
                          :error (princ-to-string c)))))
      ((t)
       (let ((trouble (handler-case
                          (progn
                            (backend-write backend
                                           (encoding:encode-utf-8
                                            (%teardown-sequence (tui-run-alt-screen run)
                                                                (tui-run-mouse run))))
                            nil)
                        (error (c) c))))
         (backend-stop backend)
         (when trouble
           (log:log-error "The terminal may keep the modes of the TUI: resetting them failed"
                          :error (princ-to-string trouble))))))))

(defun %take-terminal-again (run)
  "Take the terminal back; a size that changed meanwhile is a message."
  (let ((cols (tui-run-cols run)) (rows (tui-run-rows run)))
    (%take-terminal run)
    (log:debug "TUI resumed")
    (unless (and (= cols (tui-run-cols run)) (= rows (tui-run-rows run)))
      (setf (tui-run-inbox run)
            (append (tui-run-inbox run)
                    (list (make-resize-message :cols (tui-run-cols run)
                                               :rows (tui-run-rows run))))))))

(defun %suspend (run function)
  "Run a SUSPEND command."
  (%give-terminal-back run)
  (log:debug "TUI suspended")
  (let ((message (with-simple-restart (continue "Go back to the program.")
                   (funcall function))))
    (%take-terminal-again run)
    (when message
      (setf (tui-run-inbox run) (append (tui-run-inbox run) (list message))))))

(defun %call-without-terminal-in-debugger (run function)
  "Call FUNCTION. The debugger, or what stands in for it (the report of
--disable-debugger), comes before anything unwinds: the terminal is given back
first, else what it prints is lost with the alternate screen. A restart that goes
on with the program ends in %DRAW, which takes the terminal again."
  ;; SBCL asks its own hook first, and that one does not return when the debugger
  ;; is disabled
  (let* ((outer #+sbcl sb-ext:*invoke-debugger-hook* #-sbcl *debugger-hook*)
         (hook (lambda (condition self)
                 (declare (ignore self))
                 (%give-terminal-back run)
                 (setf (tui-run-screen run) nil)
                 (when outer (funcall outer condition outer)))))
    (let (#+sbcl (sb-ext:*invoke-debugger-hook* hook)
          #-sbcl (*debugger-hook* hook))
      (funcall function))))

(defun %draw (run synchronized)
  (let ((canvas (make-canvas (tui-run-cols run) (tui-run-rows run))))
    (tui-view (tui-run-program run) (tui-run-model run) canvas)
    (cond ((tui-run-held run)
           (backend-write (tui-run-backend run)
                          (render-diff (tui-run-screen run) canvas :synchronized synchronized))
           (setf (tui-run-screen run) canvas))
          (t                            ; a debugger had the terminal
           (%take-terminal-again run)
           (%draw run synchronized)))))

(defun %read-messages (run)
  "Wait for input, a wake or the next tick. → (values key-and-other-input
sent), two lists of messages."
  (let ((input (backend-read (tui-run-backend run) :timeout (%next-timeout run)))
        (sent (bt2:with-lock-held ((tui-run-lock run))
                (shiftf (tui-run-queue run) '())))
        (decoder (tui-run-decoder run)))
    (values (cond ((null input) (setf (tui-run-quit run) :input-end) '())
                  ((plusp (length input))
                   (setf (tui-run-input-time run) (get-internal-real-time))
                   (decode-input decoder input))
                  ;; An empty read is no timeout by itself: a wake or a due
                  ;; tick cuts it short, and the rest of a key may still come.
                  ((<= (%poll-rest run) 0) (flush-input decoder)))
            sent)))

(defun %next-messages (run)
  "→ the messages to handle next: a size change, input, ticks, sent messages."
  (multiple-value-bind (messages sent) (%read-messages run)
    (multiple-value-bind (cols rows) (backend-size (tui-run-backend run))
      (unless (and (= cols (tui-run-cols run)) (= rows (tui-run-rows run)))
        (setf (tui-run-cols run) cols (tui-run-rows run) rows (tui-run-screen run) nil)
        (push (make-resize-message :cols cols :rows rows) messages)))
    (append messages (%due-ticks run) sent)))

(defun %end-program (run reason)
  "TUI-END; after :ERROR its own errors only warn."
  (let ((program (tui-run-program run)) (model (tui-run-model run)))
    (log:debug "TUI ended" :program (type-of program) :reason reason)
    (if (eq reason :error)
        (handler-case (tui-end program model reason)
          (error (c)
            (log:log-error "TUI-END failed after an error"
                           :program (type-of program) :error (princ-to-string c))
            (warn "TUI-END of ~S signalled: ~A" program c)))
        (tui-end program model reason))))

(defun run-tui (program &key (backend *tui-backend*) (alt-screen t) mouse (synchronized t))
  "Run PROGRAM on BACKEND until a command returns :QUIT or input ends. A frame is
drawn at the start and after messages were handled: a model that changes on its
own needs a TICK, or a TUI-SEND from the thread that changes it. However the loop
exits, the terminal is restored and TUI-END is called. It is given back too while
the debugger is entered. → the final model."
  (unless backend (error 'tui-backend-error :cause "*TUI-BACKEND* is NIL"))
  (let* ((run (%make-tui-run :program program :backend backend
                             :alt-screen alt-screen :mouse mouse))
         (*tui* run)
         (begun nil) (reason :error))
    (flet ((run-program ()
             (%take-terminal run)
             (setf begun t)
             (log:debug "TUI started" :program (type-of program) :backend (type-of backend)
                                      :cols (tui-run-cols run) :rows (tui-run-rows run)
                                      :alt-screen alt-screen :mouse mouse)
             (multiple-value-bind (model command) (tui-init program)
               (setf (tui-run-model run) model)
               (%run-command run command))
             (loop
               (let ((news (tui-run-inbox run)))
                 (loop while (tui-run-inbox run)
                       do (%handle-message run (pop (tui-run-inbox run))))
                 ;; no screen: the first frame, or the terminal was away or resized
                 (when (or news (null (tui-run-screen run)))
                   (%draw run synchronized)))
               (when (tui-run-quit run)
                 (setf reason (tui-run-quit run))
                 (return (tui-run-model run)))
               ;; the drawing may have found a new size
               (unless (tui-run-inbox run)
                 (setf (tui-run-inbox run) (%next-messages run))))))
      (unwind-protect (%call-without-terminal-in-debugger run #'run-program)
        (unwind-protect (%give-terminal-back run)
          (when begun (%end-program run reason)))))))
