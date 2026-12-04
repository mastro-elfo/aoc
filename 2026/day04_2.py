# pylint: disable=missing-module-docstring, missing-function-docstring


import itertools
from typing import Any, Sequence

COLORS = "roygbv"


def solution(content: str) -> Any:
    return get_instruction(content.replace("\n", "").replace("\r", ""))


def get_instruction(line: str) -> int:
    colors = len({c for c in line if c != "?"})

    if colors < 2:
        return 1

    for l in range(colors, len(line)):
        base = to_filled(line, l)
        if not is_match(line, base):
            continue
        for sequence in itertools.product(
            COLORS, repeat=len([c for c in base if c == "?"])
        ):
            if is_match(line, create(base, sequence)):
                return l
    return len(line)


def is_match(line: str, sequence: str):
    return all(
        a == "?" or b == "?" or a == b for a, b in zip(line, itertools.cycle(sequence))
    )


def to_filled(line: str, length: int):
    output = list(line[:length])
    for index, char in enumerate(line):
        if output[index % length] == "?":
            output[index % length] = char
    return "".join(output)


def create(base: str, sequence: Sequence):
    output = ""
    index = 0
    for c in base:
        if c == "?":
            output += sequence[index]
            index += 1
        else:
            output += c
    return output


def main() -> None:
    with open("day04.dat", "r", encoding="utf8") as file:
        print(solution(file.read().strip()))


if __name__ == "__main__":
    main()
