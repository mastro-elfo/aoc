# pylint: disable=missing-module-docstring, missing-function-docstring


from typing import Any

type Lights = dict[str, set[str]]


def solution(content: list[str]) -> Any:
    lights = parse(content)
    intersection = circle_intersection(
        "1", (47, 30), "2", (29, 59), "3", (56, 35), "2026", lights
    )
    for l in lights:
        unique = circle_intersection(
            "1", (47, 30), "2", (29, 59), "3", (56, 35), l, lights
        )
        if len(unique) == 1:
            p4 = unique.pop()
            d4 = distance(l, "2026", lights)
            c4 = circumference(p4, d4)
            intersection &= c4
            if len(intersection) == 1:
                print(p4)
                return intersection.pop()

    raise ValueError(f"Can't find a single solution: {intersection}")


def circle_intersection(
    id1: str,
    c1: tuple[int, int],
    id2: str,
    c2: tuple[int, int],
    id3: str,
    c3: tuple[int, int],
    target: str,
    lights: Lights,
):
    return (
        circumference(c1, distance(id1, target, lights))
        & circumference(c2, distance(id2, target, lights))
        & circumference(c3, distance(id3, target, lights))
    )


def circumference(center: tuple[int, int], dist: int) -> set[tuple[int, int]]:
    if dist == 0:
        return {center}

    row, col = center
    return (
        {(row - dist + d, col + d) for d in range(dist)}
        | {(row + d, col + dist - d) for d in range(dist)}
        | {(row + dist - d, col - d) for d in range(dist)}
        | {(row - d, col - dist + d) for d in range(dist)}
    )


def distance(start: str, target: str, lights: Lights) -> int:
    if start == target:
        return 0
    step = 1
    visited = {start}
    frontier = lights[start]
    while target not in frontier:
        if not frontier:
            raise ValueError(f"{target} is not reachable from {start}")

        step += 1
        visited |= frontier
        frontier = {x for f in frontier for x in lights[f] if x not in visited}
    return step


def parse(content: list[str]) -> Lights:
    output: Lights = {}

    for line in content:
        left, right = line.strip().split("-")
        rights = right.split(",")
        if left in output:
            output[left] |= set(rights)
        else:
            output[left] = set(rights)
        for r in rights:
            if r in output:
                output[r] |= {left}
            else:
                output[r] = {left}

    return output


def main() -> None:
    with open("day06.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
