from collections.abc import Iterable
from math import isqrt

START_OFFSET = 100_000_000_000_000


def parse_input(lines: Iterable[str]) -> tuple[str, int, int]:
    seed, start, length = (
        line.split(":", 1)[1].strip()
        for line in lines
    )  # fmt: skip
    return seed, int(start), int(length)


def steps(d: int) -> int:
    n = (isqrt(8 * d + 1) - 1) // 2
    return n + (n * (n + 1) // 2 < d)


def password(seed: str, start: int, length: int) -> str:
    m = len(seed)

    def char_at(p: int) -> str:
        if p <= m:
            return seed[p - 1]

        n = steps(p - m)
        r = p - m - n * (n - 1) // 2
        return char_at(2 * n - r)

    return "".join(
        map(
            char_at,
            range(start, start + length),
        )
    )


def part1(seed: str, start: int, length: int) -> str:
    return password(seed, start, length)


def part2(seed: str, start: int, length: int) -> str:
    return password(seed, start + START_OFFSET, length)


with open("input.txt") as f:
    args = parse_input(f)
    print(part1(*args))
    print(part2(*args))
