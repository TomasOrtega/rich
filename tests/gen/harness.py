"""Golden-output harness: render cases with Python rich and save the exact output.

Each case is a function taking a Console and printing to it. Output goes to
tests/golden/<name>.txt. The Lean side (tests/Harness.lean) renders the same case
with identical console settings and compares byte-for-byte.

Usage in an area file (tests/gen/<area>.py):

    from harness import case, main
    @case("table_basic", width=60)
    def _(console):
        ...
    if __name__ == "__main__":
        main()
"""

import io
import os
import sys
from datetime import datetime

from rich.console import Console

GOLDEN = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "golden")
CASES = []

# Fixed clock for log/progress cases: 2026-01-02 03:04:05 and monotonic time 1000.0
FIXED_DATETIME = datetime(2026, 1, 2, 3, 4, 5)


def make_console(
    width=80,
    height=25,
    highlight=False,
    emoji=True,
    markup=True,
    color_system="truecolor",
    record=False,
    soft_wrap=False,
    tab_size=8,
    legacy_windows=False,
    safe_box=True,
    force_terminal=True,
    **extra,
):
    return Console(
        file=io.StringIO(),
        width=width,
        height=height,
        color_system=color_system,
        force_terminal=force_terminal,
        legacy_windows=legacy_windows,
        highlight=highlight,
        emoji=emoji,
        markup=markup,
        record=record,
        soft_wrap=soft_wrap,
        tab_size=tab_size,
        safe_box=safe_box,
        _environ={},
        get_datetime=lambda: FIXED_DATETIME,
        get_time=lambda: 1000.0,
        **extra,
    )


def case(name, **console_kwargs):
    def register(fn):
        CASES.append((name, console_kwargs, fn))
        return fn

    return register


def main():
    os.makedirs(GOLDEN, exist_ok=True)
    only = set(sys.argv[1:])
    count = 0
    for name, kwargs, fn in CASES:
        if only and name not in only:
            continue
        # Each case runs in a forked child: rich caches escape codes on Style objects
        # (lru_cache'd Style.parse, shared default theme), which would leak between
        # cases that use different color systems.
        pid = os.fork()
        if pid == 0:
            try:
                console = make_console(**kwargs)
                fn(console)
                out = console.file.getvalue()
                with open(
                    os.path.join(GOLDEN, name + ".txt"), "w", encoding="utf-8", newline=""
                ) as f:
                    f.write(out)
                os._exit(0)
            except BaseException:
                import traceback

                traceback.print_exc()
                os._exit(1)
        _, status = os.waitpid(pid, 0)
        if status != 0:
            print(f"case {name} failed", file=sys.stderr)
            sys.exit(1)
        count += 1
    print(f"wrote {count} golden files")
