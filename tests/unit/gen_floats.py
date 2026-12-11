import random
import struct
import sys

random.seed(7)
vals = [
    0.0,
    -0.0,
    1.0,
    -1.0,
    0.1,
    0.2,
    0.30000000000000004,
    1e16,
    1e15,
    123456789012345678.0,
    1e-4,
    1e-5,
    0.00012345,
    12.200000000000001,
    24.4,
    975.0000000000001,
    1.5,
    2.5,
    0.5,
    1e22,
    1e23,
    5e-324,
    2.2250738585072014e-308,
    1.7976931348623157e308,
    float("inf"),
    float("-inf"),
    3.14159,
    2.675,
    1.005,
    0.125,
    1234.5,
    99999.95,
    999999.5,
    9.5,
    0.000049999,
    100.0,
    1e100,
    123.456,
    8.0,
    1 / 3,
    2 / 3,
    4.35,
    0.045,
    1e6,
    999999.4999,
]
for _ in range(400):
    vals.append(struct.unpack("<d", struct.pack("<Q", random.getrandbits(64)))[0])
for _ in range(400):
    vals.append(random.uniform(-1e4, 1e4))
for _ in range(200):
    vals.append(round(random.uniform(0, 1000), random.randint(0, 4)))
out = []
for v in vals:
    if v != v:
        continue
    bits = struct.unpack("<Q", struct.pack("<d", v))[0]
    out.append(
        "\t".join(
            [
                str(bits),
                repr(v),
                format(v, "g"),
                format(v, ".3g"),
                format(v, ".2f"),
                format(v, ",.1f"),
                format(v, ".0f"),
                format(v, ".4e"),
                format(v, ".17g"),
            ]
        )
    )
open(sys.argv[1], "w").write("\n".join(out) + "\n")
