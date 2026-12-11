#!/usr/bin/env python3
"""Combine bench JSON results into a Markdown table.

Usage: compare.py python.json lean.json [startup.txt] > report.md
"""

import json
import sys


def load(p):
    with open(p) as f:
        return json.load(f)["results"]


def fmt(t):
    if t >= 1e-3:
        return f"{t * 1e3:.3f} ms"
    return f"{t * 1e6:.1f} µs"


def main():
    py, lean = load(sys.argv[1]), load(sys.argv[2])
    print("| workload | Python rich | Lean rich | speedup |")
    print("|---|---:|---:|---:|")
    for k in py:
        if k in lean:
            print(f"| {k} | {fmt(py[k])} | {fmt(lean[k])} | {py[k] / lean[k]:.1f}× |")
        else:
            print(f"| {k} | {fmt(py[k])} | — | — |")
    if len(sys.argv) > 3:
        print()
        with open(sys.argv[3]) as f:
            print(f.read())


if __name__ == "__main__":
    main()
