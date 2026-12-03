from collections import Counter
from collections.abc import Callable
from functools import partial
from heapq import nlargest, nsmallest
from math import prod
from operator import itemgetter

AMOUNT = 3


def solve(
    selector: Callable[..., list[tuple[int, int]]],
    data: str,
) -> int:
    return prod(
        map(
            itemgetter(0),
            selector(
                AMOUNT,
                Counter(map(int, data.split())).items(),
                key=itemgetter(1),
            ),
        )
    )


part1 = partial(solve, nlargest)
part2 = partial(solve, nsmallest)

with open("input.txt") as f:
    data = f.read()
    print(part1(data))
    print(part2(data))
