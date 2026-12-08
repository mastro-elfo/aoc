# pylint: disable=missing-module-docstring, missing-function-docstring


import math
from typing import Any


def solution(content: list[str]) -> Any:
    fst_line, snd_line, trd_line, *_ = content
    seed = fst_line.split(": ")[1].strip()
    start = int(snd_line.split(": ")[1]) + 100_000_000_000_000
    length = int(trd_line.split(": ")[1])
    return "".join(
        rollback(seed, position) for position in range(start, start + length)
    )


def rollback(seed: str, position: int) -> str:
    current = position
    while current > len(seed):
        interval_step = math.ceil(0.5 * (-1 + math.sqrt(1 + 8 * (current - len(seed)))))
        interval_length = len(seed) + interval_step * (interval_step + 1) // 2
        current = interval_step + interval_length - current
    return seed[current - 1]


def main() -> None:
    with open("day08.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
