import datetime
import random
import sys

random.seed(5)
fmts = [
    "%a %A %b %B %d %H %I %j %m %M %p %S %U %w %W %y %Y %%",
    "%x %X",
    "[%x %X]",
    "%c",
    "%f %z %Z",
    "%e %k %l %-d %-m %-H %-I %-M %-S %-j %F %T %D %R %r %C %u %V %G %g %h %P",
    "[%X]",
    "%Y-%m-%dT%H:%M:%S.%f",
]
out = []
dts = [
    datetime.datetime(2026, 1, 2, 3, 4, 5),
    datetime.datetime(2000, 2, 29, 12, 0, 0, 123456),
    datetime.datetime(1999, 12, 31, 23, 59, 59),
    datetime.datetime(2021, 1, 3, 0, 0, 1),
    datetime.datetime(2020, 12, 31, 13, 30, 0),
    datetime.datetime(2024, 12, 30, 7, 7, 7),
]
for _ in range(300):
    dts.append(
        datetime.datetime(
            random.randint(1900, 2100),
            random.randint(1, 12),
            random.randint(1, 28),
            random.randint(0, 23),
            random.randint(0, 59),
            random.randint(0, 59),
            random.randint(0, 999999),
        )
    )
for d in dts:
    for f in fmts:
        r = (
            d.strftime(f)
            if "%s" not in f
            else d.replace(tzinfo=datetime.UTC).strftime(f).replace("+0000", "").replace("UTC", "")
        )
        out.append(
            "\t".join(
                map(
                    str,
                    [
                        d.year,
                        d.month,
                        d.day,
                        d.hour,
                        d.minute,
                        d.second,
                        d.microsecond,
                        f,
                        d.isoformat(),
                        r,
                    ],
                )
            )
        )
tds = [0, 5, 59, 3600, 86399, 86400, 90061, 172800, -1, -86401, 10**7]
for s in tds:
    out.append("TD\t" + str(s) + "\t" + str(datetime.timedelta(seconds=s)))
open(sys.argv[1], "w").write("\n".join(out) + "\n")
