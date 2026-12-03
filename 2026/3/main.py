type Point = tuple[int, int]


def parse(text: str) -> set[Point]:
    return {
        (x, y)
        for y, line in enumerate(text.splitlines())
        for x, char in enumerate(line)
        if char == "#"
    }


def part1(trees: set[Point]) -> int:
    return sum(
        1
        for x, y in trees
        for u, v in trees
        if u - x == v - y > 0
        and (u, y) in trees
        and (x, v) in trees
    )  # fmt: skip


def part2(trees: set[Point]) -> int:
    return sum(
        1
        for x, y in trees
        for u, v in trees
        if (dx := u - x) > 0
        and (dy := v - y) >= 0
        and (x - dy, y + dx) in trees
        and (u - dy, v + dx) in trees
    )  # fmt: skip


with open("input.txt") as f:
    trees = parse(f.read())
    print(part1(trees))
    print(part2(trees))
