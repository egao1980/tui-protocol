# tui-protocol

Full-screen terminal programs for [cl-stack](https://github.com/egao1980/cl-stack), in the Elm architecture (as in bubbletea / cl-tuition). `tui-update` takes a model and a message and returns a new model. `tui-view` draws the model on a **canvas** of [`terminal-protocol`](https://github.com/egao1980/terminal-protocol) cells. Brief: [`cl-stack/docs/capabilities/tui.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/tui.md) ([#274](https://github.com/egao1980/cl-stack/issues/274)).

```lisp
(defclass counter () ())
(defmethod stack-tui:tui-init ((p counter)) (values 0 nil))
(defmethod stack-tui:tui-update ((p counter) n (m stack-tui:key-message))
  (case (stack-tui:key-message-key m)
    (:equal (values (1+ n) nil))       ; "+"
    (:q (values n :quit))
    (t (values n nil))))
(defmethod stack-tui:tui-view ((p counter) n canvas)
  (stack-tui:draw-box canvas 0 0 (stack-tui:canvas-cols canvas) 3 :title "counter")
  (stack-tui:draw-text canvas 2 1 (format nil "count: ~D" n)))

(stack-tui:run-tui (make-instance 'counter) :backend …)
```

| Piece | What it does |
|-------|--------------|
| Canvas | `draw-text` handles wide characters, combining marks and clipping. Also `fill-rect`, `draw-box`, and `sub-canvas` (a clipped view). `text-width` says how many cells `draw-text` gives a string from a column. |
| Control characters | Never reach the terminal. A tab erases up to the next tab stop (`make-canvas … :tab-width`, default 8). Every other C0 control, DEL and C1 control (ESC, CR, BS, NEL, CSI, …) shows as U+FFFD (`+control-replacement+`), so text can't inject escape sequences. The class → action table is the policy-protocol policy `*control-char-policy*`; `control-char-action`, `control-class-decision` explain it. |
| `render-diff` / `render-full` | Canvas → VT bytes: only changed cells, minimal SGR and cursor moves, ECH for blank runs (spaces when inverse or underlined), OSC 8 links, optional DEC 2026 synchronized output |
| `decode-input` | Terminal bytes → `key-message` / `mouse-message` / `paste-message` / `focus-message`. Covers legacy and xterm-modified keys, SS3, CSI-u, `modifyOtherKeys`, SGR and X10 mouse, and bracketed paste. `key-message-char` names the character also when Ctrl keeps it from being text. Partial sequences are held across reads; `flush-input` releases a lone ESC. Bad UTF-8 becomes U+FFFD; no input ends the program. |
| `run-tui` | The loop: read, decode, update, and a new frame after messages. Commands are `:quit`, `(tick s :id id)`, `(task fn)` (runs off-thread, and its result comes back as a message; an error in it ends the loop like one in `tui-update`), `(suspend fn)` (gives the terminal to `fn`, e.g. to run `$EDITOR`, then redraws) and `(batch …)`. `tui-send` works from any thread and calls `backend-wake`, so a backend that implements it handles the message at once. The terminal is restored even when `tui-update` signals, then `tui-end` tells the program why the loop ended. |
| Logging | log-protocol: start, end, suspend and resume at `:debug`; a terminal reset that failed and an error in `tui-end` at `:error`. Never typed text. While a TUI runs, log to a file (`(stack-log:configure :file …)`): the default is standard error, which is the screen. |

Backends supply the bytes: `tui-backend-terminal` (headless, on any `terminal-protocol` emulator) and `tui-backend-tty` (a real terminal).

**How it's tested:**
- The renderer's output is fed through `terminal-backend-lisp`, and the emulator's screen must equal the canvas, cell for cell.
- Every byte sequence the emulator's `encode-key` / `encode-mouse` / `encode-paste` / `encode-focus` produce must decode back to the same event, fed whole and fed byte by byte.

## Widgets (`tui-protocol/widgets`)

Composable widgets for a coding-agent CLI. Each widget is its own model: `widget-update (w message) → (values w command event)` and `widget-view (w canvas)`. The widgets are `text-input` (multi-line, history, paste, wide characters, a completion hook for `@` mentions), `viewport` (wrap, paging, follow-tail), `select-list`, `confirm-dialog` (permission prompts), `spinner`, `status-line`, `progress-bar` / `progress-group` and `table`, plus styled `text-run`s. `wrap-runs … :words nil` breaks by cells only (code). `wrap-runs` / `truncate-runs` / `runs-width` count a tab as drawn from `:column` with `:tab-width`; `expand-tabs` turns tabs into spaces. `make-widget-program` runs one widget as a program. The locked contract is in the brief's "H1b — widgets, locked" section.

### Progress (tqdm's format)

```lisp
(stack-tui-widgets:do-progress (file files :description "copy")
  (copy file))
;; copy:  42%|████▏     | 42/100 [00:03<00:04, 12.50it/s]

(stack-tui-widgets:with-progress (p :total nil :unit "B" :unit-scale t :unit-divisor 1024)
  (loop for chunk = (read-chunk) while chunk
        do (stack-tui-widgets:progress-update p (length chunk))))
```

- `format-meter` is tqdm's `format_meter`: rate, ETA, n/total, unknown total, SI units, ASCII or Unicode bars, a fixed `:ncols`.
- `:bar-format` is tqdm's `bar_format`, for example `"{desc}: {percentage:3.0f}%|{bar:20}| {n_fmt}/{total_fmt} {rate_fmt}"`.
  - Fields: `desc`, `percentage`, `bar`, `l_bar`, `r_bar`, `n`, `n_fmt`, `total`, `total_fmt`, `elapsed`, `elapsed_s`, `remaining`, `remaining_s`, `rate`, `rate_fmt`, `rate_noinv`, `rate_noinv_fmt`, `rate_inv`, `rate_inv_fmt`, `unit`, `unit_divisor`, `postfix`, `ncols`.
  - Specs: `[<>][width][.digits][s|d|f]`. For the bar: a width (negative: less than the free width) and `a`, `u` or `b` for ASCII, Unicode or blank.
  - An unknown number shows as `?` (tqdm: `None`).
- Combining marks take no cell when `:ncols` cuts a line (tqdm counts them as one).
- On a TTY (`interactive-stream-p`, or `:tty t`) the line is rewritten with `\r`; `:position n` stacks bars. Other streams get plain lines, at most one a second. `:ncols` may be a function that returns the width, called at each redraw.
- Rate is tqdm's smoothed EMA (`:smoothing 0.3`). `:clock` takes a fake clock for tests.
- Widgets: `progress-bar` (one row at the canvas width, `:bar-style`, `:interval` redraw ticks) and `progress-group` (one row per bar). A worker sends `make-progress-message`.

### Table (rich.table layout)

```lisp
(stack-tui-widgets:print-table
 (stack-tui-widgets:make-table :columns '("Name" ("Age" :justify :right))
                               :rows '(("Alice" 30) ("Bob" 4)) :box :rounded))
;; ╭───────┬─────╮
;; │ Name  │ Age │
;; ├───────┼─────┤
;; │ Alice │  30 │
;; │ Bob   │   4 │
;; ╰───────┴─────╯
```

- Same column widths, word wrap and overflow (`:ellipsis` / `:fold` / `:crop`) as rich at a given width; wide characters count two cells.
- All 19 rich box styles (`table-box-names`), `:show-header`, `:show-edge`, `:show-lines`, `:padding`, `:pad-edge`, `:collapse-padding`, `:expand`, `:title`, `:caption`; per column `:width`, `:min-width`, `:max-width`, `:no-wrap`.
- `:footer` per column with `:show-footer t`, `:vertical` alignment, `:ratio` with `:expand t`.
- A cell is a string, anything `princ` shows, or styled runs. `:header-style`, `:footer-style`, `:border-style`, and `:row-styles` that the rows take in turn.
- `table` is also a widget: it draws the styles, Up / Down / Page keys scroll.
- Not covered: markup in cells, sections, `leading`.

**Parity:** `tests/widgets/fixtures/gen_parity.py` records tqdm 4.70.1 and rich 15.0.0 output (`uv run --with tqdm==4.70.1 --with rich==15.0.0 python gen_parity.py`); the tests compare 492 `format_meter`, 14 `format_interval`, 36 `format_sizeof` and 107 table layouts, all equal.

## Changes

### 0.12.0

- Backspace, Delete, the arrows, the word keys and the selection of `text-input` take a character of several code points as one: an emoji with a skin tone, a family, a flag, a letter with accents (#38). The cursor covers all of its cells. An edit that joins characters leaves the cursor after the joined one.
- Wrapping and cutting (`wrap-runs`, `truncate-runs`, tables) keep such a character whole. Its width is still the sum of its parts, which is what `draw-text` draws and what a terminal without mode 2027 shows: 4 cells for a thumb with a skin tone.
- **Load `tui-protocol/graphemes` for this**, or have `cl-stack-unicode` loaded already. It has no code, only the dependency: ICU is a package of 38 MB and took about 2 s of an 8 to 13 s load of the widgets (Windows, SBCL). Programs that show text only need not have it. Without a Unicode backend a character is a letter with its zero-width marks, as before.
- Cost of a key: 0.03 ms in a line of 80 characters, 1.5 to 2.5 ms in one line of 10,000 (Chinese, emoji); nothing for text below U+0300.

### 0.11.0

- An uncaught error is no longer lost with the alternate screen (#36). When the debugger is entered on the loop's thread, or `--disable-debugger` reports the error, `run-tui` gives the terminal back first. A restart that goes on with the program takes it again and draws the whole screen.

### 0.10.0

- `key-message-char`: the character the terminal named for a key, typed or not (#32). `Ctrl+é` (CSI-u or `modifyOtherKeys`) has the character `é` and no text: match shortcuts on it, never insert it. `NIL` for keys that are no character and for a legacy control byte, which has only its key.
- A key that arrives in two parts is no longer split when the read between them is cut short by a wake or a due tick (#33). A lone ESC is the Escape key 50 ms after it arrived, also while messages keep coming.
- When `backend-start` signals, `run-tui` writes nothing to the terminal and logs no error about its modes (#34). `backend-stop` is still called, for what the start had already set; if that fails too, it is logged and the caller gets the condition of the start.

### 0.9.0

- `text-input` has a selection and undo (#30).
  - `(text-input-selection input)` answers the anchor and the caret as character indices of the value, `(text-input-select input anchor &optional caret)` sets them. `text-input-undo` and `text-input-redo` take an edit back and do it again.
  - Shift with a motion key selects. Text, a paste and `text-input-insert` go in place of the selection. Ctrl+Z undoes, Ctrl+Y and Ctrl+Shift+Z redo. The selection is drawn inverse, the caret beside it underlined.
  - Before, Shift+arrows moved the cursor only, Shift+Up recalled history, and Ctrl+Z and Ctrl+Y did nothing.

### 0.8.0

- Blank cells keep inverse, underline, overline, strikethrough and links (#26): they are written as spaces. A status line fills its row on a real terminal.
- No half of a wide character is left at a sub-canvas edge or at X = -1; a sub-canvas with a negative origin loses the part outside (#22).
- Malformed UTF-8 and code points above U+10FFFF no longer end the program (#21): U+FFFD, or no key. Alt+[ and Alt+O arrive as such. UTF-8 goes through encoding-protocol.
- An error in a `task` function is signalled by `run-tui`, after the terminal is restored (#19). Handle it in the function to go on.
- `(tick s :id id)` and `tick-message-id` (#20). `spinner`, `progress-bar` and `progress-group` answer only ticks of their own, so a restart or a second widget no longer multiplies them. Start them with `widget-init` or `spinner-start`; a tick you make yourself does not drive them.
- `run-tui` draws after messages, no longer 20 times a second (#24). A model that another thread changes needs a `tui-send`, one that shows time a `tick`.
- `wrap-runs … :words nil` breaks by cells only (#23).
- `run-tui` logs through log-protocol (#25).

### 0.7.0

- `format-meter` and progress bars take `:bar-format`, tqdm's `bar_format` (#16). A wrong field signals `meter-format-error` with the restart `use-value`.

### 0.6.0

- Tables (#8): a `:footer` per column with `:show-footer`; `:ratio` columns share the width of an `:expand` table; `:vertical` alignment; `:row-styles` in turn; cells of styled runs keep their styles over wraps and cuts.
- `table-render` returns the lines as styled runs too (third value) and has the line kind `:footer`. The borders of the header row take the border style, as in rich.
- `:ncols` of a stream progress may be a function, called at each redraw.

### 0.5.0

- Widgets measure a tab as it is drawn (#14): `runs-width`, `wrap-runs` and `truncate-runs` take `:column` (default 0) and `:tab-width` (default 8). The viewport, lists, dialogs, text input, status line and table cells use them.
- `tui-end (program model reason)` is called once when `run-tui` is over (#13). `reason` is `:quit`, `:input-end` or `:error`. The terminal is already given back.
- `tui-send` wakes the loop through the new `backend-wake (backend)` (#12; default: nothing, the loop polls). A pending tick no longer delays sent messages or the Escape key past 50 ms.
- New command `(suspend fn)` (#3): the terminal is given back, `fn` runs (an editor, a pager), the terminal is taken again and drawn in full. A non-NIL value comes back as a message.
- `text-input-refresh-completion` asks the completion function again (#5), for candidates that arrive after the user typed.
- New: `text-width`; in the widgets `expand-tabs` and `widget-tab-width`.

### 0.4.0

- Control characters in drawn text (#4): a tab expands to the next tab stop; C0, DEL and C1 show as U+FFFD. Applies in `draw-text`, `fill-rect`, `(setf canvas-cell)`, and again in the renderer (cell text, OSC 8 targets). Screen and canvas now agree for `\t`, `\e[31m`, `\r`, `\b`, U+0085, DEL.
- New: `canvas-tab-width`, `make-canvas … :tab-width`, `+control-replacement+`, `*control-char-policy*`, `control-char-class`, `control-char-action`, `control-class-decision`.
- Depends on policy-protocol 0.6.0, logic-protocol 0.8.0, logic-backend-datalog 0.8.0.

## License

MIT
