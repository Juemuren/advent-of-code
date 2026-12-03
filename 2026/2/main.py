from itertools import chain, pairwise

PATTERN = "roygbv"
START = "r"


def part1(program: str) -> int:
    return sum(
        (b - a - 1) % len(PATTERN) + 1
        for a, b in pairwise(
            map(
                PATTERN.index,
                chain(START, program.strip()),
            )
        )
    )


def part2(program: str) -> int:
    program = program.strip()
    return len(PATTERN) * len(program) - max(
        map(PATTERN.index, program),
        default=0,
    )


with open("input.txt") as f:
    program = f.read()
    print(part1(program))
    print(part2(program))
