# pylint: disable=missing-module-docstring, missing-function-docstring


import math
from typing import Any

type Coords = tuple[int, int]
type Region = tuple[frozenset[Coords], frozenset[Coords], frozenset[Coords]]


def solution(content: str) -> Any:
    regions = {parse_region(block) for block in content.split("\n\n")}
    return math.prod(evaluate(region) for region in regions)


def evaluate(region: Region) -> int:
    return sum(walk(region, robot) for robot in get_robots(region))


def walk(region: Region, robot: Coords) -> int:
    crystals = get_crystals(region)
    shelters = get_shelters(region)
    current = {robot}
    visited = set()
    steps = 0
    while not (current & shelters):
        neighbors = {
            n for n in get_neighbors(current) if n not in crystals and n not in visited
        }
        visited |= current
        current = neighbors
        steps += 1
    return steps


def get_neighbors(coords: set[Coords]) -> set[Coords]:
    return {
        c
        for row, col in coords
        for c in ((row - 1, col), (row + 1, col), (row, col - 1), (row, col + 1))
    }


def parse_region(block: str) -> Region:
    lines = block.split("\n")
    return (
        frozenset(
            (row_index, col_index)
            for row_index, row in enumerate(lines)
            for col_index, tile in enumerate(row)
            if tile == "#"
        ),
        frozenset(
            (row_index, col_index)
            for row_index, row in enumerate(lines)
            for col_index, tile in enumerate(row)
            if tile == "@"
        ),
        frozenset(
            (row_index, col_index)
            for row_index, row in enumerate(lines)
            for col_index, tile in enumerate(row)
            if tile == "S"
        ),
    )


def get_shelters(region: Region) -> frozenset[Coords]:
    _, _, shelters = region
    return shelters


def get_robots(region: Region) -> frozenset[Coords]:
    _, robots, _ = region
    return robots


def get_crystals(region: Region) -> frozenset[Coords]:
    crystals, _, _ = region
    return crystals


def main() -> None:
    with open("day10.dat", "r", encoding="utf8") as file:
        print(solution(file.read().strip()))


if __name__ == "__main__":
    main()
