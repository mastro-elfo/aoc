# pylint: disable=missing-module-docstring, missing-function-docstring


import re
from typing import Any


def solution(content: list[str]) -> Any:
    return sum(len(re.findall(r"\"|\\", line)) + 2 for line in content)


def main() -> None:
    with open("day08.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
