# pylint: disable=missing-module-docstring, missing-function-docstring


from typing import Any


def solution(content: list[str]) -> Any:
    crates = {}
    for line in content:
        if line in crates:
            crates[line] += 1
        else:
            crates[line] = 1

    fst, snd, trd, *_ = sorted(
        ((key, count) for key, count in crates.items()),
        key=lambda item: item[1],
        reverse=True,
    )[:3]

    return int(fst[0]) * int(snd[0]) * int(trd[0])


def main() -> None:
    with open("day01.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
