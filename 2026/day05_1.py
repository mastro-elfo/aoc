# pylint: disable=missing-module-docstring, missing-function-docstring


import itertools
from typing import Any, Literal, Sequence

type Button = tuple[
    Literal["int"]
    | Literal["*"]
    | Literal["/"]
    | Literal["->"]
    | Literal["oct"]
    | Literal["bksp"],
    int,
    int,
]


def solution(content: str) -> Any:
    return sum(
        {
            evaluate(0, b)
            for b in itertools.product(
                list(parse(item) for item in content.split(" ")), repeat=3
            )
        }
    )


def evaluate(current: int, sequence: Sequence[Button]) -> int:
    if len(sequence) == 0:
        return current
    first, *rest = sequence
    return evaluate(push(current, first), rest)


def push(current: int, button: Button) -> int:
    tp, left, right = button
    as_str = str(current)
    if tp == "bksp":
        return 0 if len(as_str) < 2 else int(as_str[:-1])
    if tp == "oct":
        return int(oct(current)[2:])
    if tp == "*":
        return current * left
    if tp == "/":
        return current // left
    if tp == "->":
        return int(as_str.replace(str(left), str(right)))
    return left if current == 0 else int(as_str + str(left))


def parse(item: str) -> Button:
    inner = item[1:-1]
    if inner == "bksp":
        return ("bksp", 0, 0)
    if inner == "oct":
        return ("oct", 0, 0)
    if inner.startswith("*"):
        return ("*", int(inner[1:]), 0)
    if inner.startswith("/"):
        return ("/", int(inner[1:]), 0)
    if "->" in inner:
        return ("->", int(inner.split("->")[0]), int(int(inner.split("->")[1])))
    return ("int", int(inner), 0)


def main() -> None:
    with open("day05.dat", "r", encoding="utf8") as file:
        print(solution(file.read().strip()))


if __name__ == "__main__":
    main()
