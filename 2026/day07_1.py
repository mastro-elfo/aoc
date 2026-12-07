# pylint: disable=missing-module-docstring, missing-function-docstring


import re
from typing import Any, Literal

type Instruction = tuple[
    str,
    tuple[int, int] | None,
    Literal["at"] | Literal["diff"] | Literal["btw"],
    tuple[int, int] | None,
    str | None,
    str | None,
]
type Instructions = frozenset[Instruction]


def solution(content: list[str]) -> Any:
    instructions = frozenset(parse(line) for line in content)
    shovel = find_id(instructions, "SHOVEL")
    if shovel:
        return pretty_print(follow(instructions, shovel))
    raise ValueError("SHOVEL doesn't exist")


def follow(instructions: Instructions, instruction: Instruction) -> tuple[int, int]:
    _, coords, cmd, delta, btw1, btw2 = instruction

    if coords:
        return coords

    if cmd == "btw" and btw1 is not None and btw2 is not None:
        instruction1 = find_id(instructions, btw1)
        instruction2 = find_id(instructions, btw2)
        if instruction1 and instruction2:
            x1, y1 = follow(instructions, instruction1)
            x2, y2 = follow(instructions, instruction2)
            return ((x1 + x2) // 2, (y1 + y2) // 2)

    if cmd == "diff" and delta and btw1:
        other = find_id(instructions, btw1)
        if other:
            x, y = follow(instructions, other)
            dx, dy = delta
            return (x + dx, y + dy)

    raise ValueError(f"Can't follow instruction: '{instruction}'")


def parse(line: str) -> Instruction:
    match_between = re.match(r"(\w+) is between (\w+) and (\w+)", line)
    if match_between:
        return (
            match_between.group(1),
            None,
            "btw",
            None,
            match_between.group(2),
            match_between.group(3),
        )

    match_at = re.match(r"(\w+) is at (\d+),(\d+)", line)
    if match_at:
        return (
            match_at.group(1),
            (int(match_at.group(2)), int(match_at.group(3))),
            "at",
            None,
            None,
            None,
        )

    match_diff = re.match(r"(\w+) is ([-+]\d+),([-+]\d+) from (\w+)", line)
    if match_diff:
        return (
            match_diff.group(1),
            None,
            "diff",
            (int(match_diff.group(2)), int(match_diff.group(3))),
            match_diff.group(4),
            None,
        )

    raise ValueError(f"Invalid instruction: '{line}'")


def find_id(instructions: Instructions, target: str) -> Instruction | None:
    return next(i for i in instructions if get_id(i) == target)


def get_id(instruction: Instruction) -> str:
    item_id, _, _, _, _, _ = instruction
    return item_id


def pretty_print(coords: tuple[int, int]):
    x, y = coords
    return f"{x},{y}"


def main() -> None:
    with open("day07.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
