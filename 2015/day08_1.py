# pylint: disable=missing-module-docstring, missing-function-docstring


import re
from typing import Any


def solution(content: list[str]) -> Any:
    return sum(difference(line) for line in content) + 2 * len(content)


def difference(line: str) -> int:
    quote_and_slash = re.findall(r"\\\\|\\\"", line)
    hexadecimal = re.findall(r"\\x[0-9a-f]{2}", line)
    return len(quote_and_slash) + 3 * len(hexadecimal)


def main() -> None:
    with open("day08.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
