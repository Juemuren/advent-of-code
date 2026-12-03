from itertools import chain, pairwise

PATTERN = "roygbv"
START = "r"


def solve(program: str) -> int:
    return sum(
        (b - a - 1) % len(PATTERN) + 1
        for a, b in pairwise(
            map(
                PATTERN.index,
                chain(START, program.strip())
            )
        )
    )


with open("input.txt") as f:
    print(solve(f.read()))
