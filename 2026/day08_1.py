# pylint: disable=missing-module-docstring, missing-function-docstring


from typing import Any


def solution(content: list[str]) -> Any:
    fst_line, snd_line, trd_line, *_ = content
    seed = fst_line.split(": ")[1].strip()
    start = int(snd_line.split(": ")[1])
    length = int(trd_line.split(": ")[1])

    step = 1
    while len(seed) < start + length:
        prefix = seed[step - 1 : 2 * step - 1]
        seed += prefix[::-1]
        step += 1

    return seed[start - 1 : start + length - 1]


def main() -> None:
    with open("day08.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
