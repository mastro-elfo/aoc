# pylint: disable=missing-module-docstring, missing-function-docstring


import functools
from typing import Any


def solution(content: list[str]) -> Any:
    fst, snd, trd, *_ = sorted(
        functools.reduce(parse, content, {}).items(), key=get_frequency, reverse=True
    )[:3]
    return get_id(fst) * get_id(snd) * get_id(trd)


def parse(acc: dict[int, int], cur: str) -> dict[int, int]:
    item_id = int(cur.strip())
    out = acc.copy()
    out.update({item_id: 1 + acc.get(item_id, 0)})
    return out


def get_id(item: tuple[int, int]) -> int:
    item_id, _ = item
    return item_id


def get_frequency(item: tuple[int, int]) -> int:
    _, count = item
    return count


def main() -> None:
    with open("day01.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
