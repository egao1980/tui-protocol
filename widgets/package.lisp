(defpackage #:tui-protocol/widgets
  (:use #:cl)
  (:nicknames #:stack-tui-widgets)
  (:local-nicknames (#:tui #:tui-protocol) (#:tp #:terminal-protocol)
                    (#:unicode #:unicode-protocol))
  (:export
   ;; styled text runs
   #:text-run #:text-run-p #:text-run-text #:text-run-style
   #:as-runs #:runs-string #:runs-width #:draw-runs #:wrap-runs #:truncate-runs
   ;; widget protocol
   #:widget #:widget-width #:widget-height #:widget-focused-p
   #:widget-init #:widget-update #:widget-view
   ;; events a widget returns from WIDGET-UPDATE
   #:widget-event #:widget-event-p #:widget-event-widget
   #:submit-event #:submit-event-p #:make-submit-event #:submit-event-text
   #:cancel-event #:cancel-event-p #:make-cancel-event
   #:edit-event #:edit-event-p #:make-edit-event #:edit-event-text
   #:select-event #:select-event-p #:make-select-event
   #:select-event-index #:select-event-item
   #:confirm-event #:confirm-event-p #:make-confirm-event
   #:confirm-event-choice #:confirm-event-feedback
   ;; running one widget as a program
   #:widget-program #:make-widget-program #:widget-program-widget
   #:widget-program-quit-on #:widget-program-events
   ;; text-input
   #:text-input #:text-input-value #:text-input-lines #:text-input-cursor
   #:text-input-cursor-column #:text-input-prompt #:text-input-placeholder
   #:text-input-history #:text-input-insert
   #:text-input-completion-function #:text-input-completion-triggers
   #:text-input-completion-max-items #:text-input-completing-p
   #:text-input-completion-candidates #:text-input-completion-index
   ;; viewport
   #:viewport #:viewport-lines #:viewport-offset #:viewport-follow-p #:viewport-wrap-p
   #:viewport-append #:viewport-append-text #:viewport-row-count
   #:viewport-max-offset #:viewport-at-bottom-p
   ;; select-list
   #:select-list #:select-list-items #:select-list-selected #:select-list-selected-item
   #:select-list-label-function
   ;; confirm-dialog
   #:confirm-dialog #:confirm-dialog-title #:confirm-dialog-message
   #:confirm-dialog-choices #:confirm-dialog-selected #:confirm-dialog-mode
   #:confirm-dialog-feedback-choice #:confirm-dialog-feedback-input
   #:confirm-dialog-feedback-prompt #:+permission-choices+
   ;; spinner
   #:spinner #:spinner-frames #:spinner-frame #:spinner-interval #:spinner-label
   #:spinner-active-p #:spinner-start #:spinner-stop #:+braille-frames+
   ;; status-line
   #:status-line #:status-line-left #:status-line-right #:status-line-style
   ;; progress (tqdm format)
   #:format-meter #:format-interval #:format-sizeof
   #:+progress-ascii+ #:+progress-unicode+
   #:progress #:progress-n #:progress-total #:progress-description #:progress-unit
   #:progress-unit-scale #:progress-unit-divisor #:progress-ascii #:progress-postfix
   #:progress-smoothing #:progress-clock #:progress-initial
   #:progress-elapsed #:progress-rate #:progress-finished-p #:progress-line
   #:progress-update
   #:stream-progress #:make-progress #:progress-stream #:progress-tty-p #:progress-ncols
   #:progress-position #:progress-leave-p #:progress-disabled-p #:progress-closed-p
   #:progress-refresh #:progress-close #:with-progress #:do-progress
   #:progress-message #:make-progress-message #:progress-message-p
   #:progress-message-bar #:progress-message-advance #:progress-message-n
   #:progress-message-total #:progress-message-description
   #:progress-bar #:progress-bar-style #:progress-bar-bar-style #:progress-bar-interval
   #:progress-group #:progress-group-bars #:progress-group-interval #:progress-group-add
   ;; table (rich.table layout)
   #:table #:make-table #:table-columns #:table-rows #:table-row-count
   #:table-box #:table-box-names #:table-show-header-p #:table-show-edge-p
   #:table-show-lines-p #:table-padding #:table-pad-edge-p #:table-collapse-padding-p
   #:table-expand-p #:table-title #:table-caption #:table-header-style
   #:table-border-style #:table-title-style #:table-offset
   #:table-column #:make-table-column #:table-column-p #:table-column-header
   #:table-column-justify #:table-column-no-wrap #:table-column-overflow
   #:table-column-width #:table-column-min-width #:table-column-max-width
   #:table-add-column #:table-add-row #:table-render #:table-lines #:print-table #:expand-tabs #:widget-tab-width #:text-input-refresh-completion #:table-show-footer-p #:table-footer-style #:table-row-styles #:table-column-footer #:table-column-ratio #:table-column-vertical #:progress-bar-format #:meter-format-error #:meter-format-error-field #:meter-format-error-reason #:text-input-selection #:text-input-select #:text-input-undo #:text-input-redo))
