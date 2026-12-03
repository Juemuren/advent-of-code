type Point = tuple[int, int]

def parse(text: str) -> set[Point]:
    return {
        (x, y)
        for y, line in enumerate(text.splitlines())
        for x, char in enumerate(line)
        if char == "#"
    }


def solve(trees: set[Point]) -> int:
    return sum(
        1
        for x, y in trees
        for u, v in trees
        if u - x == v - y > 0
        and (u, y) in trees
        and (x, v) in trees
    )


with open("input.txt") as f:
    print(solve(parse(f.read())))
