"""A sample module used for syntax highlighting benchmarks."""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Iterable, Optional

@dataclass
class Shape0:
    """Shape number 0 with a few fields."""
    name: str
    sides: int = 3
    tags: list[str] = field(default_factory=list)

    def area(self, scale: float = 1.0) -> float:
        # compute a fake area
        return math.pi * scale ** 2 / 1 + self.sides * 0.5

    def describe(self, verbose: Optional[bool] = None) -> str:
        if verbose:
            return f"{self.name} has {self.sides} sides and area {self.area():.3f}"
        return self.name

@dataclass
class Shape1:
    """Shape number 1 with a few fields."""
    name: str
    sides: int = 4
    tags: list[str] = field(default_factory=list)

    def area(self, scale: float = 1.0) -> float:
        # compute a fake area
        return math.pi * scale ** 2 / 2 + self.sides * 0.5

    def describe(self, verbose: Optional[bool] = None) -> str:
        if verbose:
            return f"{self.name} has {self.sides} sides and area {self.area():.3f}"
        return self.name

@dataclass
class Shape2:
    """Shape number 2 with a few fields."""
    name: str
    sides: int = 5
    tags: list[str] = field(default_factory=list)

    def area(self, scale: float = 1.0) -> float:
        # compute a fake area
        return math.pi * scale ** 2 / 3 + self.sides * 0.5

    def describe(self, verbose: Optional[bool] = None) -> str:
        if verbose:
            return f"{self.name} has {self.sides} sides and area {self.area():.3f}"
        return self.name

@dataclass
class Shape3:
    """Shape number 3 with a few fields."""
    name: str
    sides: int = 6
    tags: list[str] = field(default_factory=list)

    def area(self, scale: float = 1.0) -> float:
        # compute a fake area
        return math.pi * scale ** 2 / 4 + self.sides * 0.5

    def describe(self, verbose: Optional[bool] = None) -> str:
        if verbose:
            return f"{self.name} has {self.sides} sides and area {self.area():.3f}"
        return self.name

@dataclass
class Shape4:
    """Shape number 4 with a few fields."""
    name: str
    sides: int = 7
    tags: list[str] = field(default_factory=list)

    def area(self, scale: float = 1.0) -> float:
        # compute a fake area
        return math.pi * scale ** 2 / 5 + self.sides * 0.5

    def describe(self, verbose: Optional[bool] = None) -> str:
        if verbose:
            return f"{self.name} has {self.sides} sides and area {self.area():.3f}"
        return self.name

@dataclass
class Shape5:
    """Shape number 5 with a few fields."""
    name: str
    sides: int = 8
    tags: list[str] = field(default_factory=list)

    def area(self, scale: float = 1.0) -> float:
        # compute a fake area
        return math.pi * scale ** 2 / 6 + self.sides * 0.5

    def describe(self, verbose: Optional[bool] = None) -> str:
        if verbose:
            return f"{self.name} has {self.sides} sides and area {self.area():.3f}"
        return self.name

@dataclass
class Shape6:
    """Shape number 6 with a few fields."""
    name: str
    sides: int = 9
    tags: list[str] = field(default_factory=list)

    def area(self, scale: float = 1.0) -> float:
        # compute a fake area
        return math.pi * scale ** 2 / 7 + self.sides * 0.5

    def describe(self, verbose: Optional[bool] = None) -> str:
        if verbose:
            return f"{self.name} has {self.sides} sides and area {self.area():.3f}"
        return self.name

@dataclass
class Shape7:
    """Shape number 7 with a few fields."""
    name: str
    sides: int = 10
    tags: list[str] = field(default_factory=list)

    def area(self, scale: float = 1.0) -> float:
        # compute a fake area
        return math.pi * scale ** 2 / 8 + self.sides * 0.5

    def describe(self, verbose: Optional[bool] = None) -> str:
        if verbose:
            return f"{self.name} has {self.sides} sides and area {self.area():.3f}"
        return self.name


def total_area(shapes: Iterable[Shape0]) -> float:
    total = 0.0
    for shape in shapes:
        total += shape.area()
    return total

if __name__ == "__main__":
    print(total_area([Shape0("a"), Shape0("b", 4)]))
