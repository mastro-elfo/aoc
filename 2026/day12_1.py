# pylint: disable=missing-module-docstring, missing-function-docstring


from typing import Any

type Room = tuple[str, list[list[str]], list[str], dict[str, int]]

RECURSIVE_EXPANSIONS = 8


def solution(content: str) -> Any:
    rooms = [solve_for(parse_room(block)) for block in content.split("\n\n\n")]
    # print([n for n, _, _, s in rooms if not s])
    # tuple.
    # return

    _, troom, _, _ = next(room for room in rooms if get_name(room) == "T")
    workshop = recursive_deployment(rooms, troom)
    large = get_large(len(workshop))

    return (
        min(
            s
            for s in (solve(rooms, workshop, row) for row in range(large))
            if s is not None
        )
        - 1
    )


def solve(rooms: list[Room], workshop: list[list[str]], row: int):
    large = get_large(len(workshop))
    print(f"{row} | {row/large:%}", end="\r")

    currents = {(row, 0, "l")}
    steps = {}
    while currents and max(col for _, col, _ in currents) < large:
        frontier = set()
        for current in currents:
            crow, ccol, cdir = current
            rname = get_tile(rooms, workshop, (crow, ccol))
            _, _, _, solutions = next(r for r in rooms if get_name(r) == rname)
            for k, ks in solutions.items():
                if k.startswith(cdir):
                    neighbor = get_neighbor(crow, ccol, k[-1])
                    nrow, ncol, _ = neighbor
                    if (0 <= nrow < large) and (0 <= ncol <= large):
                        frontier.add(neighbor)
                        steps[neighbor] = steps.get(current, 0) + ks + 1
        currents = frontier
    if currents:
        print()
        print(
            "Winner",
            steps.get(
                next(
                    (row, col, direction)
                    for row, col, direction in currents
                    if col >= len(workshop)
                )
            ),
        )
        return steps.get(
            next(
                (row, col, direction)
                for row, col, direction in currents
                if col >= len(workshop)
            )
        )
    return None


def get_neighbor(row: int, col: int, exit_to: str) -> tuple[int, int, str]:
    if exit_to == "t":
        return (row - 1, col, "b")
    if exit_to == "b":
        return (row + 1, col, "t")
    if exit_to == "l":
        return (row, col - 1, "r")
    if exit_to == "r":
        return (row, col + 1, "l")
    raise ValueError(f"Invalid direction: '{exit_to}'")


def get_tile(
    rooms: list[Room],
    workshop: list[list[str]],
    initial: tuple[int, int],
) -> str:
    def recursive(
        rooms: list[Room],
        workshop: list[list[str]],
        current: tuple[int, int],
        level: int,
    ) -> str:
        row, col = current
        if level == 0:
            return workshop[row][col]

        size = len(workshop)
        brow, bcol = row // size ** (level - 1), col // size ** (level - 1)
        _, room, _, _ = next(r for r in rooms if get_name(r) == workshop[brow][bcol])
        return recursive(rooms, room, (row // size, col // size), level - 1)

    return recursive(rooms, workshop, initial, RECURSIVE_EXPANSIONS)


def recursive_deployment(
    rooms: list[Room], recursive: list[list[str]]
) -> list[list[str]]:
    small = len(recursive)
    large = small * small
    output = []
    for row in range(large):
        for col in range(large):
            brow, bcol = row // small, col // small
            irow, icol = row % small, col % small
            oname = recursive[brow][bcol]
            other = next(r for r in rooms if get_name(r) == oname)
            _, orecursive, _, _ = other
            if len(output) <= row:
                output.append([])
            if len(output[row]) <= col:
                output[row].append("")
            output[row][col] = orecursive[irow][icol]
    return output


def get_name(room: Room):
    name, _, _, _ = room
    return name


def get_size(rooms: list[Room]) -> int:
    (_, room, _, _), *_ = rooms
    return len(room)


def get_large(size: int):
    return size ** (RECURSIVE_EXPANSIONS + 1)


def parse_room(block: str) -> Room:
    name_block, recursive_block, mundane_block, *_ = block.split("\n\n")
    return (
        name_block[6],
        [list(line) for line in recursive_block.split("\n")],
        mundane_block.split("\n"),
        {},
    )


def solve_for(room: Room) -> Room:
    name, recursive, mundane, _ = room
    size = len(recursive)

    solutions = {}
    enters = (
        ("t", (0, size // 2)),
        ("b", (size - 1, size // 2)),
        ("l", (size // 2, 0)),
        ("r", (size // 2, size - 1)),
    )
    for denter, enter in enters:
        for dexit, to_exit in enters:
            key = denter + dexit
            jey = dexit + denter
            if to_exit != enter and (
                solutions.get(key) is None or solutions.get(jey) is None
            ):
                steps = follow_for(mundane, to_exit, enter)
                if steps is not None:
                    solutions[denter + dexit] = steps
                    solutions[dexit + denter] = steps

    return name, recursive, mundane, solutions


def follow_for(room: list[str], to_exit: tuple[int, int], enter: tuple[int, int]):
    walls = {
        (row_index, col_index)
        for row_index, row in enumerate(room)
        for col_index, tile in enumerate(row)
        if tile == "#"
    }
    size = len(room)
    currents = {enter}
    visited = set()
    steps = 0
    while currents and to_exit not in currents:
        frontier = {
            c
            for row, col in currents
            for c in [(row - 1, col), (row + 1, col), (row, col - 1), (row, col + 1)]
            if c not in walls and c not in visited and is_inner(size, c)
        }
        visited |= currents
        currents = frontier
        steps += 1
    if currents:
        return steps
    return None


def is_inner(size: int, coords: tuple[int, int]):
    row, col = coords
    return 0 <= row < size and 0 <= col < size


def main() -> None:
    with open("day12.dat", "r", encoding="utf8") as file:
        print(solution(file.read().strip()))


if __name__ == "__main__":
    main()
