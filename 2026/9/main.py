from collections.abc import Callable
from typing import Literal

type Board = tuple[str, ...]
type Direction = Literal["U", "D", "L", "R"]
type Shape = frozenset[Direction]
type Offset = tuple[int, int, Direction, Direction]


SHAPES: dict[str, Shape] = {
    "|": frozenset(("U", "D")),
    "-": frozenset(("L", "R")),
    "F": frozenset(("D", "R")),
    "7": frozenset(("D", "L")),
    "L": frozenset(("U", "R")),
    "J": frozenset(("U", "L")),
    "#": frozenset(),
}

COSTS: dict[str, int] = dict(
    zip(
        "|-F7LJ",
        (2, 3, 5, 7, 11, 13),
    )
)

DIRECTIONS: tuple[Offset, ...] = (
    (-1, 0, "U", "D"),
    (1, 0, "D", "U"),
    (0, -1, "L", "R"),
    (0, 1, "R", "L"),
)


def parse(text: str) -> Board:
    return tuple(text.strip().splitlines())


def get(board: Board, r: int, c: int) -> str:
    return board[r][c] if 0 <= r < len(board) and 0 <= c < len(board[0]) else "#"


def compatible(
    shape: Shape,
    neighbor: str,
    direction: Direction,
    opposite: Direction,
) -> bool:
    return neighbor == "." or (direction in shape) == (opposite in SHAPES[neighbor])


def candidates(
    board: Board,
    r: int,
    c: int,
) -> tuple[str, ...]:
    return tuple(
        tile
        for tile, shape in SHAPES.items()
        if tile != "#"
        and all(
            compatible(
                shape,
                get(board, r + dr, c + dc),
                direction,
                opposite,
            )
            for dr, dc, direction, opposite in DIRECTIONS
        )
    )


def deduce(board: Board, r: int, c: int) -> str:
    tile = board[r][c]

    if tile != ".":
        return tile

    possible = candidates(board, r, c)

    return possible[0] if len(possible) == 1 else "."


def step(board: Board) -> Board:
    return tuple(
        "".join(deduce(board, r, c)
        for c in range(len(row)))
        for r, row in enumerate(board)
    )  # fmt: skip


def fixed_point[T](f: Callable[[T], T], state: T) -> T:
    while True:
        next_state = f(state)

        if next_state == state:
            return state

        state = next_state


def print_time(board: Board) -> int:
    return sum(
        COSTS.get(tile, 0) * (1 + r + 1000 * c)
        for r, row in enumerate(board)
        for c, tile in enumerate(row)
    )


def part1(text: str) -> int:
    return print_time(fixed_point(step, parse(text)))


with open("input.txt") as f:
    text = f.read()
    print(part1(text))
