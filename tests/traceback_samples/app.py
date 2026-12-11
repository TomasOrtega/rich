"""A small program used by the traceback parity tests."""
import json


def load_config(path):
    with open(path) as handle:
        return json.load(handle)


def compute(values, scale=2):
    total = 0
    for value in values:
        total += value * scale
    return total / len(values)


def main(argv):
    config = {"name": "demo", "values": [1, 2, 3], "verbose": True}
    result = compute(config["values"])
    if result > 3:
        raise ValueError(f"result too large: {result}")
    return load_config(argv[1])


class Worker:
    def __init__(self, name):
        self.name = name

    def run(self, items):
        return [self.process(item) for item in items]

    def process(self, item):
        return 100 // item


if __name__ == "__main__":
    main(["app", "config.json"])
