#!/usr/bin/env python3
"""Module docstring."""
from __future__ import annotations
import os, sys as system
from typing import Optional

CONSTANT: int = 0x1F + 0o17 + 0b101 + 1_000_000 + 3.14e-2 + 2j

@dataclass(frozen=True)
class Point(Base, metaclass=Meta):
    '''Class docstring.'''
    x: float = 0.0
    y: float = 0.0

    def __repr__(self) -> str:
        return f"Point({self.x!r}, {self.y:.2f}) {{literal}} {'nested' + str(1)}"

    async def fetch(self, *args, **kwargs):
        async with lock:
            await asyncio.sleep(1)
        return [i ** 2 for i in range(10) if i % 2 == 0]

def gen(n: int) -> Optional[list[str]]:
    # a comment
    try:
        yield from (str(i) for i in range(n))
    except (ValueError, TypeError) as exc:
        raise RuntimeError("bad") from exc
    finally:
        pass
    lambda x: x @ x
    match command.split():
        case [action, obj]:
            print(rb'raw\bytes', b"\x00", u'unicode', r"\d+")
        case _:
            print(None, True, False, NotImplemented, ...)
    global counter
    nonlocal_var = __name__ == "__main__" and not del_x is None
    s = 'escape \n \t \' done' "implicit" """triple
    quoted"""
    print(len(s), __file__, self, cls)
