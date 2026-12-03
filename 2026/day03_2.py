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
                if tree1 != tree2
            }
            if all(tree in forest for tree in square)
        }
    )


def create_square(tree1: Coords, tree2: Coords):
    row1, col1 = tree1
    row2, col2 = tree2

    mid_row = (row1 + row2) / 2
    mid_col = (col1 + col2) / 2
    dst_row = (row2 - row1) / 2
    dst_col = (col2 - col1) / 2

    return tuple(
        sorted(
            (
                tree1,
                tree2,
                (mid_row - dst_col, mid_col + dst_row),
                (mid_row + dst_col, mid_col - dst_row),
            )
        )
    )


def main() -> None:
    with open("day03.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
