# pylint: disable=missing-module-docstring, missing-function-docstring


import itertools
from typing import Any

COLORS = "roygbv"


def solution(content: list[str]) -> Any:
    return sum(get_instruction(line.strip()) for line in content)


def get_instruction(line: str) -> int:
    colors = len({c for c in line if c != "?"})

    if colors < 2:
        return 1

    for l in range(colors, len(line)):
        for sequence in itertools.product(COLORS, repeat=l):
            if is_match(line, "".join(sequence)):
                return l
    return len(line)


def is_match(line: str, sequence: str):
    return all(a == "?" or a == b for a, b in zip(line, itertools.cycle(sequence)))


def main() -> None:
    with open("day04.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
