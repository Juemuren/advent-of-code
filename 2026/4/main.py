def valid(s: str, k: int) -> bool:
    return all(
        len(set(s[r::k]) - {"?"}) <= 1
        for r in range(k)
    )  # fmt: skip


def min_period(s: str) -> int:
    return next(
        filter(
            lambda k: valid(s, k),
            range(1, len(s) + 1),
        ),
    )


def part1(text: str) -> int:
    return sum(
        map(
            min_period,
            filter(None, text.splitlines()),
        )
    )


def part2(text: str) -> int:
    return min_period(
        "".join(text.splitlines()),
    )


with open("input.txt") as f:
    text = f.read()
    print(part1(text))
    print(part2(text))
