(defsystem "tui-protocol"
  :version "0.12.0"
  :description "CLOS terminal user interface protocol for cl-stack: init/update/view over a canvas of terminal-protocol cells, diff renderer, input decoder"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("terminal-protocol" "bordeaux-threads"
               (:version "encoding-protocol" "0.17.0")
               (:version "log-protocol" "0.1.4")
               (:version "policy-protocol" "0.6.0")
               (:version "logic-protocol" "0.8.0")
               (:version "logic-backend-datalog" "0.8.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "controls")
               (:file "canvas")
               (:file "render")
               (:file "messages")
               (:file "input")
               (:file "program"))
  :in-order-to ((test-op (test-op "tui-protocol/tests" "tui-protocol/widgets/tests"))))

(defsystem "tui-protocol/tests"
  :depends-on ("tui-protocol" "encoding-protocol" "log-protocol" "terminal-backend-lisp" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "canvas-test")
               (:file "render-test")
               (:file "input-test")
               (:file "program-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))

(defsystem "tui-protocol/widgets"
  :version "0.8.1"
  :description "Widgets for tui-protocol programs: multi-line text input, scrolling viewport, select list, confirm dialog, spinner, status line, styled text runs, progress bars (tqdm format), tables (rich.table layout)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("tui-protocol" "terminal-protocol" "bordeaux-threads"
               (:version "unicode-protocol" "0.3.0"))
  :serial t
  :pathname "widgets"
  :components ((:file "package")
               (:file "runs")
               (:file "widget")
               (:file "text-input")
               (:file "viewport")
               (:file "choices")
               (:file "indicators")
               (:file "progress")
               (:file "table"))
  :in-order-to ((test-op (test-op "tui-protocol/widgets/tests"))))

(defsystem "tui-protocol/graphemes"
  ;; No code: with a Unicode backend loaded the widgets take an emoji of several
  ;; code points as one character. A system of its own because of its size (ICU).
  :version "0.12.0"
  :description "tui-protocol/widgets with the Unicode backend that finds whole characters (grapheme clusters): for programs that edit text"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("tui-protocol/widgets" (:version "cl-stack-unicode" "0.1.2")))

(defsystem "tui-protocol/widgets/tests"
  ;; The widgets on a running terminal: tui-backend-terminal/widgets/tests.
  :depends-on ("tui-protocol/graphemes" "terminal-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests/widgets"
  :serial t
  :components ((:file "package")
               (:file "runs-test")
               (:file "program-test")
               (:file "text-input-test")
               (:file "graphemes-test")
               (:file "viewport-test")
               (:file "choices-test")
               (:file "indicators-test")
               (:module "fixtures"
                :components ((:static-file "tqdm-meter.sexp")
                             (:static-file "rich-table.sexp")
                             (:static-file "gen_parity.py")))
               (:file "progress-test")
               (:file "table-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
