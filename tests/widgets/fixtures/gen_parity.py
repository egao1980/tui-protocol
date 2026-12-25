"""Record tqdm format_meter and rich.table output as Lisp fixtures.

Run from this directory:
  uv run --with tqdm==4.70.1 --with rich==15.0.0 python gen_parity.py

Writes tqdm-meter.sexp and rich-table.sexp. Numbers go out as exact
ratios (Fraction), so the Lisp side reads the very same doubles.
"""

import io
from fractions import Fraction

import rich
import tqdm
from rich import box
from rich.console import Console
from rich.table import Table
from rich.text import Text
from tqdm import tqdm as T


def lisp(x):
    if x is None:
        return "nil"
    if x is True:
        return "t"
    if x is False:
        return "nil"
    if isinstance(x, str):
        return '"' + x.replace("\\", "\\\\").replace('"', '\\"') + '"'
    if isinstance(x, int):
        return str(x)
    if isinstance(x, float):
        f = Fraction(x)
        return str(f.numerator) if f.denominator == 1 else f"{f.numerator}/{f.denominator}"
    if isinstance(x, (list, tuple)):
        return "(" + " ".join(lisp(e) for e in x) + ")"
    if isinstance(x, dict):
        return "(" + " ".join(f":{k.replace('_', '-')} {lisp(v)}" for k, v in x.items()) + ")"
    raise TypeError(x)


# ---------------------------------------------------------------- tqdm

def meter_cases():
    cases = []
    # known total, default unit, a range of n / elapsed
    for total in (10, 100, 1000, 12345):
        for n in (0, 1, total // 3, total // 2, total - 1, total):
            for elapsed in (0, 0.5, 1, 3.3, 61, 3725.4):
                cases.append(dict(n=n, total=total, elapsed=float(elapsed)))
    # fixed ncols (bar fills the rest), ascii bars, prefix
    for ncols in (0, 20, 40, 60, 80):
        for n, total in ((0, 50), (7, 50), (25, 50), (49, 50), (50, 50), (33, 100)):
            cases.append(dict(n=n, total=total, elapsed=4.0, ncols=ncols))
            cases.append(dict(n=n, total=total, elapsed=4.0, ncols=ncols, ascii=True))
            cases.append(dict(n=n, total=total, elapsed=4.0, ncols=ncols, prefix="Download"))
    # unknown total
    for n in (0, 1, 42, 99999):
        for elapsed in (0, 0.25, 7, 4000):
            cases.append(dict(n=n, total=None, elapsed=float(elapsed)))
            cases.append(dict(n=n, total=None, elapsed=float(elapsed), prefix="scan", unit="file"))
    # slow rates → s/it
    for n, elapsed in ((1, 3.0), (2, 9.5), (5, 100.0)):
        cases.append(dict(n=n, total=10, elapsed=elapsed))
    # manual rate, postfix, initial
    cases.append(dict(n=30, total=100, elapsed=10.0, rate=2.5))
    cases.append(dict(n=30, total=100, elapsed=10.0, rate=0.25))
    cases.append(dict(n=30, total=100, elapsed=10.0, postfix="loss=0.25"))
    cases.append(dict(n=30, total=100, elapsed=10.0, initial=10))
    # unit_scale (SI prefixes, bytes with 1024)
    for n, total in ((0, 2_000_000), (123_456, 2_000_000), (1_999_999, 2_000_000), (5, 10)):
        for elapsed in (0.0, 1.5, 12.0):
            cases.append(dict(n=n, total=total, elapsed=elapsed, unit_scale=True))
            cases.append(dict(n=n, total=total, elapsed=elapsed, unit_scale=True,
                              unit="B", unit_divisor=1024))
    cases.append(dict(n=512, total=None, elapsed=2.0, unit_scale=True, unit="B", unit_divisor=1024))
    # wide characters in the prefix with a fixed width
    cases.append(dict(n=3, total=10, elapsed=1.0, ncols=40, prefix="下载"))
    # n past total → shown as unknown total
    cases.append(dict(n=11, total=10, elapsed=1.0))
    # bar_format
    for f in ("{desc}: {percentage:3.0f}%|{bar:20}| {n_fmt}/{total_fmt} {rate_fmt}{postfix}",
              "{l_bar}{bar}{r_bar}", "{l_bar}{bar:10}{r_bar}{bar:-10b}", "{l_bar}{bar:8a}|{bar:u}|",
              "{n}/{total} {unit} {{{elapsed}<{remaining}}}", "{desc:<12}[{bar}] {elapsed_s:7.2f}s",
              "{desc:>12}|{n:6d}|{n:<6}|{n_fmt:>6}|{rate_noinv_fmt} {rate_inv_fmt}",
              "{bar}", "no fields", "{percentage:.1f}% {remaining_s:.0f}s {rate:.3f}"):
        for ncols in (None, 0, 30, 70):
            for total in (40, None):
                if total is None and "{total}" in f:
                    continue            # tqdm shows None, we show ?
                for prefix in ("", "Copy"):
                    cases.append(dict(n=17, total=total, elapsed=8.0, bar_format=f, ncols=ncols,
                                      prefix=prefix))
            cases.append(dict(n=2, total=40, elapsed=8.0, bar_format=f, ncols=ncols, ascii=True,
                              postfix="x=1", unit="B", unit_scale=True))
    return cases


def meter_kwargs(c):
    return {k: v for k, v in c.items() if k not in ("n", "total", "elapsed")}


def write_meter(path):
    with open(path, "w", encoding="utf-8") as out:
        out.write(f";; tqdm {tqdm.__version__} format_meter, from gen_parity.py. Do not edit.\n")
        out.write("(:meter\n")
        for c in meter_cases():
            s = T.format_meter(c["n"], c["total"], c["elapsed"], **meter_kwargs(c))
            out.write(" " + lisp({**c, "expected": s}) + "\n")
        out.write(")\n(:interval\n")
        for t in (0, 1, 59, 59.9, 60, 61, 599, 3599, 3600, 3661, 86399, 360000, -5, -3700):
            out.write(" " + lisp([t, T.format_interval(t)]) + "\n")
        out.write(")\n(:sizeof\n")
        for x in (0, 1, 9.994, 9.995, 9.996, 99.94, 99.95, 999.4, 999.5, 1000, 1234,
                  999_499, 999_500, 12_345_678, 1e9, 1e15, 1e24, 1e27):
            for d in (1000, 1024):
                out.write(" " + lisp([float(x), d, T.format_sizeof(x, divisor=d)]) + "\n")
        out.write(")\n")


# ---------------------------------------------------------------- rich

BOXES = ["ASCII", "ASCII2", "ASCII_DOUBLE_HEAD", "SQUARE", "SQUARE_DOUBLE_HEAD", "MINIMAL",
         "MINIMAL_HEAVY_HEAD", "MINIMAL_DOUBLE_HEAD", "SIMPLE", "SIMPLE_HEAD", "SIMPLE_HEAVY",
         "HORIZONTALS", "ROUNDED", "HEAVY", "HEAVY_EDGE", "HEAVY_HEAD", "DOUBLE",
         "DOUBLE_EDGE", "MARKDOWN"]

PEOPLE = dict(columns=[dict(header="Name"), dict(header="Age", justify="right"),
                       dict(header="City", justify="center")],
              rows=[["Alice", "30", "Paris"], ["Bob", "4", "New York"],
                    ["Chandrasekhar", "101", "Rio"]])

LONG = dict(columns=[dict(header="Id"), dict(header="Description"), dict(header="Notes")],
            rows=[["1", "The quick brown fox jumps over the lazy dog", "ok"],
                  ["2", "Supercalifragilisticexpialidocious is a long word", "fine, really"],
                  ["3", "short", "a much longer note that needs wrapping too"]])

WIDE = dict(columns=[dict(header="名前"), dict(header="説明")],
            rows=[["東京", "日本の首都です"], ["Zürich", "éclair café"],
                  ["北京市", "中华人民共和国的首都城市"]])


def table_cases():
    cases = []
    for b in BOXES:
        cases.append(dict(PEOPLE, box=b, width=60))
    for b in ("HEAVY_HEAD", "SQUARE_DOUBLE_HEAD", "MINIMAL_HEAVY_HEAD", "ASCII_DOUBLE_HEAD"):
        cases.append(dict(PEOPLE, box=b, width=60, show_header=False))
    cases.append(dict(PEOPLE, box=None, width=60))
    cases.append(dict(PEOPLE, box="ROUNDED", width=60, show_lines=True))
    cases.append(dict(PEOPLE, box="SQUARE", width=60, show_edge=False))
    cases.append(dict(PEOPLE, box="SQUARE", width=60, padding=[0, 2]))
    cases.append(dict(PEOPLE, box="SQUARE", width=60, padding=[1, 1]))
    cases.append(dict(PEOPLE, box="SQUARE", width=60, pad_edge=False))
    cases.append(dict(PEOPLE, box="SQUARE", width=60, collapse_padding=True))
    cases.append(dict(PEOPLE, box="SQUARE", width=60, expand=True))
    cases.append(dict(PEOPLE, box="SQUARE", width=60, title="People", caption="3 rows"))
    cases.append(dict(PEOPLE, box="SQUARE", width=12, title="A long title that wraps"))
    for w in (80, 60, 40, 30, 24, 18, 12, 8):
        cases.append(dict(LONG, box="HEAVY_HEAD", width=w))
    for ov in ("ellipsis", "fold", "crop"):
        for w in (40, 24):
            cases.append(dict(columns=[dict(header="Id"),
                                       dict(header="Description", overflow=ov),
                                       dict(header="Notes", overflow=ov)],
                              rows=LONG["rows"], box="SQUARE", width=w))
    cases.append(dict(columns=[dict(header="Id"), dict(header="Description", no_wrap=True),
                               dict(header="Notes")],
                      rows=LONG["rows"], box="SQUARE", width=40))
    cases.append(dict(columns=[dict(header="Id", width=6), dict(header="Description", max_width=15),
                               dict(header="Notes", min_width=14)],
                      rows=LONG["rows"], box="SQUARE", width=60))
    cases.append(dict(columns=[dict(header="Id", justify="right"),
                               dict(header="Description", justify="center"),
                               dict(header="Notes", justify="right")],
                      rows=LONG["rows"], box="ROUNDED", width=36))
    for w in (40, 26, 20, 14):
        cases.append(dict(WIDE, box="SQUARE", width=w))
    cases.append(dict(columns=[dict(header="A"), dict(header="")],
                      rows=[["", "x"], ["multi\nline", "y"]], box="SQUARE", width=30))
    cases.append(dict(columns=[dict(header="Only")], rows=[], box="HEAVY_HEAD", width=30))
    # footers
    sums = dict(columns=[dict(header="Item", footer="Total"),
                         dict(header="Price", justify="right", footer="12.50"),
                         dict(header="Note")],
                rows=[["Tea", "3.50", "a long note that wraps"], ["Cake", "9.00", ""]],
                show_footer=True)
    for b in BOXES:
        cases.append(dict(sums, box=b, width=40))
    cases.append(dict(sums, box=None, width=40))
    cases.append(dict(sums, box="SQUARE", width=24, show_lines=True))
    cases.append(dict(sums, box="SQUARE", width=40, show_header=False, show_edge=False))
    cases.append(dict(sums, box="SQUARE", width=40, padding=[1, 1], collapse_padding=True))
    cases.append(dict(sums, box="SQUARE", width=40, padding=[1, 1], pad_edge=False))
    cases.append(dict(sums, box="SQUARE", width=40, rows=[]))
    # vertical alignment
    for v in ("top", "middle", "bottom"):
        for w in (40, 22):
            cases.append(dict(columns=[dict(header="Key and more", vertical=v), dict(header="Text"),
                                       dict(header="N", vertical=v, justify="right",
                                            footer="two\nlines")],
                              rows=[["a", "one two three four five six seven", "1"],
                                    ["b\nc", "x\ny\nz\nw", "2"]],
                              show_footer=True, box="SQUARE", width=w))
    # ratios: only with expand
    for ratios in ((1, 1, 1), (1, 2, 3), (None, 1, 3), (2, None, None), (0, 1, None), (0, 0, 0)):
        for w in (60, 31, 14):
            cases.append(dict(columns=[dict(header=h, ratio=r)
                                       for h, r in zip(("Id", "Description", "Notes"), ratios)],
                              rows=LONG["rows"], box="SQUARE", width=w, expand=True))
    cases.append(dict(columns=[dict(header="Id", ratio=1), dict(header="Notes", ratio=4)],
                      rows=[["1", "ok"]], box="SQUARE", width=40))
    cases.append(dict(columns=[dict(header="Id", ratio=1, width=9), dict(header="Notes", ratio=4)],
                      rows=[["1", "ok"]], box="SQUARE", width=20, expand=True))
    return cases


def build(c):
    t = Table(box=getattr(box, c["box"]) if c["box"] else None,
              show_header=c.get("show_header", True), show_edge=c.get("show_edge", True),
              show_lines=c.get("show_lines", False), padding=tuple(c.get("padding", (0, 1))),
              pad_edge=c.get("pad_edge", True), collapse_padding=c.get("collapse_padding", False),
              expand=c.get("expand", False), show_footer=c.get("show_footer", False),
              title=Text(c["title"]) if "title" in c else None,
              caption=Text(c["caption"]) if "caption" in c else None)
    for col in c["columns"]:
        t.add_column(Text(col["header"]), justify=col.get("justify", "left"),
                     no_wrap=col.get("no_wrap", False), overflow=col.get("overflow", "ellipsis"),
                     width=col.get("width"), min_width=col.get("min_width"),
                     max_width=col.get("max_width"), ratio=col.get("ratio"),
                     vertical=col.get("vertical", "top"), footer=Text(col.get("footer", "")))
    for row in c["rows"]:
        t.add_row(*[Text(x) for x in row])
    return t


def write_tables(path):
    with open(path, "w", encoding="utf-8") as out:
        out.write(f";; rich {rich_version()} Table, no colour, from gen_parity.py. Do not edit.\n")
        for c in table_cases():
            buf = io.StringIO()
            console = Console(file=buf, width=c["width"], color_system=None, legacy_windows=False,
                              force_terminal=False, emoji=False, highlight=False)
            console.print(build(c))
            lines = buf.getvalue().split("\n")
            assert lines[-1] == ""
            out.write(lisp({**c, "expected": lines[:-1]}) + "\n")


def rich_version():
    from importlib.metadata import version
    return version("rich")


if __name__ == "__main__":
    write_meter("tqdm-meter.sexp")
    write_tables("rich-table.sexp")
