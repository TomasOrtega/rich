"""Parity cases for rich.filesize (Lean: tests/Parity/FileSize.lean)."""

from harness import case, main
from rich import filesize
from rich.text import Text

SIZES = [
    0,
    1,
    2,
    999,
    1000,
    1001,
    1050,
    1250,
    1350,
    1450,
    1499,
    1500,
    1550,
    1949,
    1950,
    999949,
    999950,
    999999,
    1000000,
    123456789,
    10**9,
    10**12 - 1,
    10**15,
    10**18 + 5 * 10**16,
    10**21,
    10**24,
    10**27,
    10**30,
    2**64,
    2**100,
    -5,
    -1000000,
    7777777777777,
]


@case("filesize_decimal")
def _(c):
    for s in SIZES:
        c.print(Text(filesize.decimal(s)))


@case("filesize_options")
def _(c):
    for s in SIZES:
        c.print(
            Text(
                " | ".join(
                    [
                        filesize.decimal(s, precision=0),
                        filesize.decimal(s, precision=2),
                        filesize.decimal(s, precision=3, separator=""),
                        filesize.decimal(s, separator="_"),
                    ]
                )
            )
        )


@case("filesize_pick_unit")
def _(c):
    for s in SIZES:
        u1, s1 = filesize.pick_unit_and_suffix(s, ["bytes", "kB", "MB", "GB", "TB"], 1000)
        u2, s2 = filesize.pick_unit_and_suffix(s, ["bytes", "KiB", "MiB", "GiB"], 1024)
        c.print(Text(f"{s} {u1} {s1} {u2} {s2}"))
    c.print(Text(filesize._to_str(5000, ("KiB", "MiB"), 1024)))
    c.print(Text(filesize._to_str(5000000, ("KiB", "MiB"), 1024, precision=2)))
    c.print(Text(filesize._to_str(1023, ("KiB", "MiB"), 1024)))


if __name__ == "__main__":
    main()
