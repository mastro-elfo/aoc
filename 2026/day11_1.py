# pylint: disable=missing-module-docstring, missing-function-docstring


import functools
from typing import Any


def solution(content: list[str]) -> Any:
    return functools.reduce(reducer, content, 2026)


def reducer(acc: int, line: str) -> int:
    if "if" in line:
        *_, comparison, value = line.split(" ")
        if (
            comparison == ">"
            and acc <= int(value)
            or comparison == "<"
            and acc >= int(value)
        ):
            return acc

    if "acc +" in line:
        _, _, _, _, value, *_ = line.split(" ")
        return acc + int(value)

    _, _, value, *_ = line.split(" ")
    return int(value) - acc


def main() -> None:
    with open("day11.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
