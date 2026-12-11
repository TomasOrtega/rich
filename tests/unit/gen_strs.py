import random, sys
random.seed(3)
pool = list("abc'\"\\\n\t\r \x00\x1b\x7f") + ["\x85", "\xa0", "\xad", "​", " ", "﻿", "é", "中", "😀", "\U000e0001", "͸", "\U0010ffff", "", "　", "·"]
out = []
for _ in range(2000):
    s = "".join(random.choice(pool) for _ in range(random.randint(0, 8)))
    out.append(s.encode("utf-8", "surrogatepass").hex() + "\t" + repr(s).encode("utf-8").hex())
for cp in range(0, 0x110000, 97):
    if 0xd800 <= cp < 0xe000: continue
    s = chr(cp)
    out.append(s.encode().hex() + "\t" + repr(s).encode().hex())
open(sys.argv[1], "w").write("\n".join(out) + "\n")
