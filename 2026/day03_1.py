# pylint: disable=missing-module-docstring, missing-function-docstring


from typing import Any

type Coords = tuple[int, int]


def solution(content: list[str]) -> Any:
    forest = {
        (row, col)
        for row, line in enumerate(content)
        for col, char in enumerate(line)
        if char == "#"
    }

    return len(
        {
            square
            for square in {
                create_square(tree1, tree2)
                for tree1 in forest
                for tree2 in forest
                if is_square(tree1, tree2)
            }
            if all(tree in forest for tree in square)
        }
    )


def is_square(tree1: Coords, tree2: Coords):
    if tree1 == tree2:
        return False
    row1, col1 = tree1
    row2, col2 = tree2
    return abs(row1 - row2) == abs(col1 - col2)


def create_square(tree1: Coords, tree2: Coords):
    row1, col1 = tree1
    row2, col2 = tree2
    return (
        (min(row1, row2), min(col1, col2)),
        (max(row1, row2), min(col1, col2)),
        (min(row1, row2), max(col1, col2)),
        (max(row1, row2), max(col1, col2)),
    )


def main() -> None:
    with open("day03.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
