# pylint: disable=missing-module-docstring, missing-function-docstring


from typing import Any, Literal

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
    buttons = list(parse(item) for item in content.split(" "))
    results = {0}
    last = {0}
    while last:
        last = {
            item
            for item in (push(l, b) for l in last for b in buttons)
            if item not in results
        }
        results = results | last
    return sum(results)


def push(current: int, button: Button) -> int:
    tp, left, right = button
    as_str = str(current)
    output = ""

    if tp == "bksp":
        output = "0" if len(as_str) < 2 else (as_str[:-1])
    if tp == "oct":
        output = oct(current)[2:]
    if tp == "*":
        output = str(current * left)
    if tp == "/":
        output = str(current // left)
    if tp == "->":
        output = as_str.replace(str(left), str(right))
    if tp == "int":
        output = str(left) if current == 0 else (as_str + str(left))

    if len(output) > 4:
        return current
    return int(output)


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
