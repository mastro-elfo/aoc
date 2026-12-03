# pylint: disable=missing-module-docstring, missing-function-docstring


from typing import Any

WAYPOINTS = "roygbv"
BEST = "rvbgyo"


def solution(content: str) -> Any:
    current = "r"
    distance = 0
    best = sorted(content, key=BEST.index)
    for wp in best:
        distance += DISTANCES[current + wp]
        current = wp
    return distance


def norm(start: int, end: int):
    if start == end:
        return 6
    if start > end:
        return 6 - start + end
    return end - start


DISTANCES = {
    x + y: norm(WAYPOINTS.index(x), WAYPOINTS.index(y))
    for x in WAYPOINTS
    for y in WAYPOINTS
}


def main() -> None:
    with open("day02.dat", "r", encoding="utf8") as file:
        print(solution(file.read().strip()))


if __name__ == "__main__":
    main()
