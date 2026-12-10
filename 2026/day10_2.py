# pylint: disable=missing-module-docstring, missing-function-docstring


import math
from typing import Any

type Coords = tuple[int, int]
type Region = tuple[frozenset[Coords], tuple[Coords, ...], frozenset[Coords]]


def solution(content: str) -> Any:
    regions = [parse_region(block) for block in content.split("\n\n")]
    return math.prod(evaluate(region) for region in regions)


def evaluate(region: Region) -> int:
    return walk(region)


def pretty_print(region: Region, frontier: set[tuple[Coords, ...]]):
    crystals = get_crystals(region)
    shelters = get_shelters(region)

    for row in range(max(r for r, _ in crystals) + 1):
        for col in range(max(c for _, c in crystals) + 1):
            if any((row, col) in f for f in frontier):
                print("@", end="")
            elif (row, col) in crystals:
                print("#", end="")
            elif (row, col) in shelters:
                print("S", end="")
            else:
                print(" ", end="")
        print()
    print()


def walk(region: Region) -> int:
    robots = get_robots(region)
    crystals = get_crystals(region)
    currents: set[tuple[Coords, ...]] = {robots}
    visited: set[tuple[Coords, ...]] = set()
    steps = 0
    # while any(robot not in shelters for current in currents for robot in current):
    while not is_complete(region, currents):
        frontier: set[tuple[Coords, ...]] = set()
        for current in currents:
            neighbors = []
            for robot in current:
                top, bottom, left, right = get_neighbors(robot)
                neighbors.append(
                    (
                        robot if top in crystals else top,
                        robot if bottom in crystals else bottom,
                        robot if left in crystals else left,
                        robot if right in crystals else right,
                    )
                )
            frontier |= set(
                f for f in zip(*neighbors) if f not in visited and f not in currents
            )

        visited |= currents
        currents = frontier
        steps += 1
        print("Steps", steps)
        print("Frontier", len(frontier))
        # print("Visited", len(visited))
        # pretty_print(region, frontier)

        # input()

    return steps


def is_complete(region: Region, currents: set[tuple[Coords, ...]]) -> bool:
    shelters = get_shelters(region)
    for current in currents:
        if all(robot in shelters for robot in current):
            return True
    return False


def get_neighbors(coords: Coords) -> tuple[Coords, Coords, Coords, Coords]:
    row, col = coords
    return (((row - 1, col)), (row + 1, col), (row, col - 1), (row, col + 1))


def parse_region(block: str) -> Region:
    lines = block.split("\n")
    return (
        frozenset(
            (row_index, col_index)
            for row_index, row in enumerate(lines)
            for col_index, tile in enumerate(row)
            if tile == "#"
        ),
        tuple(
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


def get_robots(region: Region) -> tuple[Coords, ...]:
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
