# pylint: disable=missing-module-docstring, missing-function-docstring


from typing import Any

type Lights = dict[str, set[str]]


def solution(content: list[str]) -> Any:
    lights = parse(content)

    to_remove = {k for k, l in lights.items() if len(l) == 2}
    while to_remove and len(lights) > 1:
        cache = set()
        for k in to_remove:
            cache |= lights.pop(k)
        lights = {k: {x for x in l if x not in to_remove} for k, l in lights.items()}
        to_remove = cache

    return lights.popitem()[0]


def parse(content: list[str]) -> Lights:
    output: Lights = {}

    for line in content:
        left, right = line.strip().split("-")
        rights = right.split(",")
        if left in output:
            output[left] |= set(rights)
        else:
            output[left] = set(rights)
        for r in rights:
            if r in output:
                output[r] |= {left}
            else:
                output[r] = {left}

    return output


def main() -> None:
    with open("day06.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
