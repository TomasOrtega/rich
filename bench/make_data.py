"""Generate deterministic benchmark inputs in bench/data/."""

import json
import os
import random

random.seed(1234)
HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, "data")
os.makedirs(OUT, exist_ok=True)
WORDS = (
    "lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod tempor incididunt ut "
    "labore et dolore magna aliqua enim ad minim veniam quis nostrud exercitation ullamco laboris "
    "nisi aliquip ex ea commodo consequat duis aute irure in reprehenderit voluptate velit esse "
    "cillum fugiat nulla pariatur excepteur sint occaecat cupidatat non proident sunt culpa qui "
    "officia deserunt mollit anim id est laborum"
).split()


def sentence(n):
    s = " ".join(random.choice(WORDS) for _ in range(n))
    return s[0].upper() + s[1:] + "."


paragraph = " ".join(sentence(random.randint(6, 16)) for _ in range(30))[:2048]
open(os.path.join(OUT, "paragraph.txt"), "w").write(paragraph)

py = [
    '"""A sample module used for syntax highlighting benchmarks."""',
    "",
    "from __future__ import annotations",
    "",
    "import math",
    "from dataclasses import dataclass, field",
    "from typing import Iterable, Optional",
    "",
]
for i in range(8):
    py += [
        "@dataclass",
        f"class Shape{i}:",
        f'    """Shape number {i} with a few fields."""',
        "    name: str",
        f"    sides: int = {i + 3}",
        "    tags: list[str] = field(default_factory=list)",
        "",
        "    def area(self, scale: float = 1.0) -> float:",
        "        # compute a fake area",
        f"        return math.pi * scale ** 2 / {i + 1} + self.sides * 0.5",
        "",
        "    def describe(self, verbose: Optional[bool] = None) -> str:",
        "        if verbose:",
        '            return f"{self.name} has {self.sides} sides and area {self.area():.3f}"',
        "        return self.name",
        "",
    ]
py += [
    "",
    "def total_area(shapes: Iterable[Shape0]) -> float:",
    "    total = 0.0",
    "    for shape in shapes:",
    "        total += shape.area()",
    "    return total",
    "",
    'if __name__ == "__main__":',
    '    print(total_area([Shape0("a"), Shape0("b", 4)]))',
]
open(os.path.join(OUT, "sample.py"), "w").write("\n".join(py[:150]) + "\n")

md = ["# Sample Document", "", sentence(12), "", "## Features", ""]
for i in range(8):
    md.append(f"- **Feature {i}**: {sentence(8)} with `code {i}` and *emphasis*")
md += [
    "",
    "## Usage",
    "",
    "```python",
    "from rich import print",
    'print("[bold]hello[/bold]")',
    "```",
    "",
]
for i in range(6):
    md += [
        f"### Section {i}",
        "",
        sentence(20),
        sentence(14),
        "",
        f"> {sentence(10)}",
        "",
        f"1. {sentence(5)}",
        f"2. {sentence(6)}",
        f"3. {sentence(4)}",
        "",
    ]
md += ["| Name | Value | Notes |", "|------|------:|-------|"]
for i in range(8):
    md.append(f"| item{i} | {i * 7} | {sentence(3)} |")
md += ["", "---", "", "[A link](https://example.com) and the end."]
open(os.path.join(OUT, "sample.md"), "w").write("\n".join(md) + "\n")

data = {
    "name": "benchmark",
    "version": "1.2.3",
    "enabled": True,
    "ratio": 0.75,
    "missing": None,
    "items": [
        {
            "id": i,
            "label": f"item-{i}",
            "score": round(random.random() * 100, 3),
            "flags": [random.choice([True, False]) for _ in range(3)],
            "meta": {"created": f"2026-01-{i % 28 + 1:02d}", "owner": random.choice(WORDS)},
        }
        for i in range(20)
    ],
}
open(os.path.join(OUT, "sample.json"), "w").write(json.dumps(data))
print("ok", len(paragraph), len(py), len(md))
