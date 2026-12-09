# pylint: disable=missing-module-docstring, missing-function-docstring

from typing import Any


def solution(content: list[str]) -> Any:
    board = [list(line.strip()) for line in content]
    damaged = get_damaged(board)
    previous = len(damaged)
    while True:
        correct_all(board, damaged)
        damaged = get_damaged(board)
        current = len(damaged)
        if current == previous:
            break
        previous = current
    return get_print_time(board)


PRINT_TIMES = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13}


def get_print_time(board: list[list[str]]) -> int:
    return sum(
        PRINT_TIMES.get(tile, 0) * by_tile_position(row_index, col_index)
        for row_index, row in enumerate(board)
        for col_index, tile in enumerate(row)
    )


def by_tile_position(row: int, col: int) -> int:
    return 1 + row + 1000 * col


def correct_one(board: list[list[str]], damaged: tuple[int, int]) -> str:
    row, col = damaged
    top = board[row - 1][col] if row > 0 else "#"
    bot = board[row + 1][col] if row < len(board) - 1 else "#"
    lef = board[row][col - 1] if col > 0 else "#"
    rig = board[row][col + 1] if col < len(board[0]) - 1 else "#"

    if top in "#-JL" and lef in "#|J7":
        return "F"
    if top in "#-JL" and rig in "#|LF":
        return "7"
    if bot in "#-7F" and lef in "#|J7":
        return "L"
    if bot in "#-7F" and rig in "#|LF":
        return "J"
    if top in "#-JL" and bot in "#-7F":
        return "-"
    if lef in "#|J7" and rig in "#|LF":
        return "|"
    if top in "|7F" and bot in "|JL":
        return "|"
    if lef in "-LF" and rig in "-J7":
        return "-"
    if top in "|7F" and lef in "-LF":
        return "J"
    if top in "|7F" and rig in "-J7":
        return "L"
    if bot in "|JL" and lef in "-LF":
        return "7"
    if bot in "|JL" and rig in "-J7":
        return "F"

    return board[row][col]


def correct_all(board: list[list[str]], all_damaged: set[tuple[int, int]]):
    for damaged in all_damaged:
        row, col = damaged
        board[row][col] = correct_one(board, damaged)


def get_damaged(board: list[list[str]]):
    return {
        (row_index, col_index)
        for row_index, row in enumerate(board)
        for col_index, tile in enumerate(row)
        if tile == "."
    }


def main() -> None:
    with open("day09.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
