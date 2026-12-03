from itertools import chain, pairwise


def solve(program: str) -> int:
    return sum(
        (b - a - 1) % 6 + 1
        for a, b in pairwise(
            map(
                "roygbv".index,
                chain("r", program.strip())
            )
        )
    )

with open("input.txt") as f:
    print(solve(f.read()))
