# pylint: disable=missing-module-docstring, missing-function-docstring


from typing import Any

type Interval = tuple[int, int]


def solution(content: list[str]) -> Any:
    return explode(inverter(content[::-1], {(2026, 2026)}))


def inverter(lines: list[str], intervals: set[Interval]) -> set[Interval]:
    if not lines:
        return intervals
    first, *rest = lines

    branches: set[Interval] = set()
    for interval in intervals:
        branches |= evaluate(first, interval)
    if len(branches) < 8:
        branches = merge(branches)
    return inverter(rest, branches)


def explode(intervals: set[Interval]) -> int:
    return sum(end - start + 1 for start, end in intervals)


def merge(intervals: set[Interval]) -> set[Interval]:
    output: set[Interval] = intervals.copy()
    while mergable := can_merge(output):
        (start1, end1), (start2, end2) = mergable
        output = {interval for interval in output if interval not in mergable} | {
            (min(start1, start2), max(end1, end2))
        }
    return output


def can_merge(intervals: set[Interval]) -> tuple[Interval, Interval] | None:
    interlist = list(intervals)
    for index, inter1 in enumerate(interlist):
        for inter2 in interlist[index + 1 :]:
            if inter1 == inter2:
                continue
            start1, end1 = inter1
            start2, end2 = inter2
            if (
                (start1 <= start2 <= end1)
                or (start2 <= start1 <= end2)
                or (start1 <= end2 <= end1)
                or (start2 <= end1 <= end2)
                or (end1 + 1 == start2 or end2 + 2 == start1)
            ):
                return inter1, inter2

    return None


def evaluate(line: str, interval: Interval) -> set[Interval]:
    if "if" in line:
        return split(line, interval)
    return {previous(line, interval)}


def split(line: str, interval: Interval) -> set[Interval]:
    start, end = interval
    *_, comparison, value = line.split(" ")
    value = int(value)

    if comparison == "<":
        right = max(start, value), end
        pstart, pend = previous(line, interval)
        pleft = pstart, min(value - 1, pend)
        return ({pleft} if not is_empty(pleft) else set()) | (
            {right} if not is_empty(right) else set()
        )

    left = start, min(end, value)
    pstart, pend = previous(line, interval)
    pright = max(pstart, value + 1), pend
    return ({pright} if not is_empty(pright) else set()) | (
        {left} if not is_empty(left) else set()
    )


def previous(line: str, interval: Interval) -> Interval:
    start, end = interval
    if end < start:
        return interval
    if "acc +" in line:
        _, _, _, _, value, *_ = line.split(" ")
        return (start - int(value), end - int(value))
    _, _, value, *_ = line.split(" ")
    return (int(value) - end, int(value) - start)


def is_empty(interval: Interval) -> bool:
    start, end = interval
    return end < start


def main() -> None:
    with open("day11.dat", "r", encoding="utf8") as file:
        print(solution(file.readlines()))


if __name__ == "__main__":
    main()
