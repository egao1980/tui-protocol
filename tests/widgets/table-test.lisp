(in-package #:tui-protocol/widgets/tests)

;;; ------------------------------------------------------------------
;;; rich.table parity (fixtures/rich-table.sexp)

(defun %kw (string)
  (and string (intern (substitute #\- #\_ (string-upcase string)) :keyword)))

(defun table-of (c)
  "The fixture case C as a W:TABLE."
  (destructuring-bind (&key columns rows box (show-header t) (show-edge t) show-lines
                            (padding '(0 1)) (pad-edge t) collapse-padding expand title caption
                       &allow-other-keys) c
    (w:make-table
     :columns (loop for col in columns
                    collect (destructuring-bind (&key header justify no-wrap overflow width
                                                      min-width max-width) col
                              (w:make-table-column :header header
                                                   :justify (or (%kw justify) :left)
                                                   :no-wrap no-wrap
                                                   :overflow (or (%kw overflow) :ellipsis)
                                                   :width width :min-width min-width
                                                   :max-width max-width)))
     :rows rows :box (%kw box) :show-header show-header :show-edge show-edge
     :show-lines show-lines :padding padding :pad-edge pad-edge
     :collapse-padding collapse-padding :expand expand :title title :caption caption)))

(deftest rich-table-parity
  (let ((cases (fixture-forms "rich-table.sexp")))
    (ok (> (length cases) 50))
    (ok (parity "rich.table" cases
                (lambda (c) (w:table-lines (table-of c) (getf c :width)))
                (lambda (c) (getf c :expected))))))

;;; ------------------------------------------------------------------
;;; API

(defun people ()
  (w:make-table :columns '("Name" ("Age" :justify :right))
                :rows '(("Alice" 30) ("Bob" 4))
                :box :rounded))

(deftest table-building
  (let ((tb (people)))
    (ok (equal '(("Alice" "30") ("Bob" "4")) (w:table-rows tb)) "cells are PRINC'd")
    (w:table-add-row tb "Eve")
    (ok (equal '("Eve" "") (third (w:table-rows tb))) "missing cells are empty")
    (w:table-add-row tb "Zed" 1 "extra")
    (ok (= 3 (length (w:table-columns tb))) "an extra cell adds a column")
    (ok (equal '("" "" "" "extra") (mapcar #'third (w:table-rows tb)))
        "older rows get empty cells in it"))
  (ok (signals (w:make-table :box :no-such-box) 'type-error))
  (ok (member :heavy-head (w:table-box-names)))
  (ok (null (w:table-lines (w:make-table) 40)) "no columns: nothing"))

(deftest table-print-helper
  (ok (string= (format nil "╭───────┬─────╮~%~
                            │ Name  │ Age │~%~
                            ├───────┼─────┤~%~
                            │ Alice │  30 │~%~
                            │ Bob   │   4 │~%~
                            ╰───────┴─────╯~%")
               (with-output-to-string (s) (w:print-table (people) :stream s))))
  (ok (string= (format nil "+----------+~%~
                            | k    | v |~%~
                            |------+---|~%~
                            | 日本 | 1 |~%~
                            +----------+~%")
               (with-output-to-string (s)
                 (w:print-table (w:make-table :columns '("k" "v") :rows '(("日本" 1)) :box :ascii)
                                :stream s :width 13)))
      "wide characters take two cells")
  (ok (string= (format nil "┏━━━┳━━━┓~%┃ a ┃ b ┃~%┡━━━╇━━━┩~%│ 1 │ 2 │~%└───┴───┘~%")
               (with-output-to-string (s) (w:print-table '(("a" "b") (1 2)) :stream s)))
      "a list of rows, header first; default box is HEAVY-HEAD"))

(deftest table-render-kinds
  (multiple-value-bind (lines kinds)
      (w:table-render (w:make-table :columns '("A") :rows '(("x")) :title "T" :box :square) 20)
    (ok (= (length lines) (length kinds)))
    (ok (equal '(:title :border :header :border :row :border) kinds))))

(deftest table-expands-tabs-from-the-cell-start
  (let ((table (w:make-table :columns (list "A" (u "B" #\Tab "C")) :box :square
                             :rows (list (list (u "a" #\Tab "b") "x") (list "c" "y")))))
    (ok (equal '("┌───────────┬───────────┐"
                 "│ A         │ B       C │"
                 "├───────────┼───────────┤"
                 "│ a       b │ x         │"
                 "│ c         │ y         │"
                 "└───────────┴───────────┘")
               (w:table-lines table 40)))
    (ok (equal (list (u "a" #\Tab "b") "x") (first (w:table-rows table))) "the cells keep the tab")))

(deftest table-widget-view
  (let* ((tb (people))
         (canvas (draw tb 30 8)))
    (ok (equal '("╭───────┬─────╮" "│ Name  │ Age │" "├───────┼─────┤"
                 "│ Alice │  30 │" "│ Bob   │   4 │" "╰───────┴─────╯" "" "")
               (tui:canvas-lines canvas)))
    (ok (tp:style-bold (cell-style canvas 2 1)) "header bold")
    (ok (not (tp:style-bold (cell-style canvas 2 3))) "body plain")
    (ok (equal '("╭───┬───╮" "│ … │ … │") (lines tb 9 2))
        "squeezed to the canvas width")))

(deftest table-widget-scrolls
  (let ((tb (w:make-table :columns '("n") :rows (loop for i below 10 collect (list i))
                          :box nil :show-header nil)))
    (ok (equal '(" 0" " 1" " 2") (lines tb 10 3)))
    (feed tb (key :arrow-down) (key :arrow-down))
    (ok (equal '(" 2" " 3" " 4") (lines tb 10 3)))
    (feed tb (key :end))
    (ok (equal '(" 7" " 8" " 9") (lines tb 10 3)))
    (feed tb (key :page-up))
    (ok (equal '(" 4" " 5" " 6") (lines tb 10 3)))
    (feed tb (key :home))
    (ok (= 0 (w:table-offset tb)))))

(deftest table-e2e
  (let ((tb (people)))
    (with-widget-tui (tui program tb :cols 20 :rows 4)
      (ok (screen-is tui '("╭───────┬─────╮" "│ Name  │ Age │" "├───────┼─────┤"
                           "│ Alice │  30 │")))
      (h:tui-press tui :arrow-down)
      (h:tui-press tui :arrow-down)
      (ok (screen-is tui '("├───────┼─────┤" "│ Alice │  30 │" "│ Bob   │   4 │"
                           "╰───────┴─────╯"))
          "keys scroll"))))
