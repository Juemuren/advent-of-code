from collections import deque
from collections.abc import Callable
from typing import Literal

type Board = tuple[str, ...]
type Position = tuple[int, int]
type Direction = Literal["U", "D", "L", "R"]
type Shape = frozenset[Direction]
type Edge = tuple[Position, Position]
type Edges = frozenset[Edge]
type State = tuple[Edges, Edges]
type Graph = dict[Position, Edges]

SHAPES: dict[str, Shape] = {
    "|": frozenset(("U", "D")),
    "-": frozenset(("L", "R")),
    "F": frozenset(("D", "R")),
    "7": frozenset(("D", "L")),
    "L": frozenset(("U", "R")),
    "J": frozenset(("U", "L")),
    "#": frozenset(),
}

TILES = {
    shape: tile
    for tile, shape in SHAPES.items()
}  # fmt: skip
COSTS = dict(
    zip(
        "|-F7LJ",
        (2, 3, 5, 7, 11, 13),
    )
)

DIRECTIONS: tuple[tuple[int, int, Direction, Direction], ...] = (
    (-1, 0, "U", "D"),
    (1, 0, "D", "U"),
    (0, -1, "L", "R"),
    (0, 1, "R", "L"),
)


def parse(text: str) -> Board:
    return tuple(text.strip().splitlines())


def get(board: Board, r: int, c: int) -> str:
    return board[r][c] if 0 <= r < len(board) and 0 <= c < len(board[0]) else "#"


def candidates(board: Board, r: int, c: int) -> tuple[str, ...]:
    return tuple(
        tile
        for tile, shape in SHAPES.items()
        if tile != "#"
        and all(
            (neighbor := get(board, r + dr, c + dc)) == "."
            or (direction in shape) == (opposite in SHAPES[neighbor])
            for dr, dc, direction, opposite in DIRECTIONS
        )
    )


def deduce(board: Board, r: int, c: int) -> str:
    if board[r][c] != ".":
        return board[r][c]

    possible = candidates(board, r, c)
    return possible[0] if len(possible) == 1 else "."


def step(board: Board) -> Board:
    return tuple(
        "".join(deduce(board, r, c)
        for c in range(len(row)))
        for r, row in enumerate(board)
    )  # fmt: skip


def fixed_point[T](f: Callable[[T], T], state: T) -> T:
    while (result := f(state)) != state:
        state = result
    return state


def print_time(board: Board) -> int:
    return sum(
        COSTS.get(tile, 0) * (1 + r + 1000 * c)
        for r, row in enumerate(board)
        for c, tile in enumerate(row)
    )


def part1(text: str) -> int:
    return print_time(fixed_point(step, parse(text)))


# Part 2


def edge(a: Position, b: Position) -> Edge:
    return (a, b) if a < b else (b, a)


def other(e: Edge, p: Position) -> Position:
    return e[1] if e[0] == p else e[0]


def build_graph(board: Board) -> Graph:
    return {
        (r, c): frozenset(
            edge((r, c), (r + dr, c + dc))
            for dr, dc, _, _ in DIRECTIONS
            if get(board, r + dr, c + dc) != "#"
        )
        for r, row in enumerate(board)
        for c, tile in enumerate(row)
        if tile != "#"
    }


def initial_state(board: Board, graph: Graph) -> State:
    required = frozenset(
        edge((r, c), (r + dr, c + dc))
        for r, c in graph
        if board[r][c] != "."
        for dr, dc, direction, _ in DIRECTIONS
        if direction in SHAPES[board[r][c]]
    )

    possible = frozenset(
        e
        for p, edges in graph.items()
        for e in edges
        if all(
            board[r][c] == "."
            or any(
                edge((r, c), (r + dr, c + dc)) == e and direction in SHAPES[board[r][c]]
                for dr, dc, direction, _ in DIRECTIONS
            )
            for r, c in e
        )
    )

    return required, possible


def propagate(graph: Graph, state: State) -> State | None:
    required, possible = map(set, state)

    if not required <= possible:
        return None

    queue = deque(graph)

    while queue:
        p = queue.popleft()
        must = graph[p] & required
        may = graph[p] & possible

        if len(must) > 2 or len(may) < 2:
            return None

        if len(must) == 2:
            removed = may - must
            possible.difference_update(removed)
            queue.extend(other(e, p) for e in removed)

        elif len(may) == 2:
            added = may - must
            required.update(added)
            queue.extend(other(e, p) for e in added)

    return frozenset(required), frozenset(possible)


def walk(
    graph: Graph,
    required: Edges,
    start: Position,
) -> tuple[Position, ...]:
    path = [start]
    visited = {start}

    while True:
        following = next(
            (
                q
                for e in graph[path[-1]] & required
                if (q := other(e, path[-1])) not in visited
            ),
            None,
        )

        if following is None:
            return tuple(path)

        path.append(following)
        visited.add(following)


def prevent_subcycles(graph: Graph, state: State) -> State | None:
    required, possible = state
    remaining = set(graph)
    forbidden: set[Edge] = set()

    # First traverse open paths from their endpoints.
    for p in graph:
        if p not in remaining or len(graph[p] & required) != 1:
            continue

        path = walk(graph, required, p)
        remaining.difference_update(path)

        if len(path) < len(graph):
            closing = edge(path[0], path[-1])

            if closing not in required:
                forbidden.add(closing)

    # Remaining degree-two components are closed cycles.
    while remaining:
        p = next(iter(remaining))

        if not graph[p] & required:
            remaining.remove(p)
            continue

        path = walk(graph, required, p)

        if len(path) != len(graph):
            return None

        remaining.difference_update(path)

    return required, possible - forbidden


def reduce_state(graph: Graph, state: State) -> State | None:
    while True:
        propagated = propagate(graph, state)

        if propagated is None:
            return None

        reduced = prevent_subcycles(graph, propagated)

        if reduced is None or reduced == state:
            return reduced

        state = reduced


def select_edge(graph: Graph, state: State) -> Edge:
    required, possible = state
    unknown = possible - required

    p = min(
        (p for p in graph if graph[p] & unknown),
        key=lambda p: (
            len(graph[p] & unknown),
            -len(graph[p] & required),
            p,
        ),
    )

    return min(graph[p] & unknown)


def search(graph: Graph, initial: State) -> Edges:
    stack = [initial]

    while stack:
        state = reduce_state(graph, stack.pop())

        if state is None:
            continue

        required, possible = state

        if required == possible:
            return required

        e = select_edge(graph, state)

        stack.extend(
            (
                (required, possible - {e}),
                (required | {e}, possible),
            )
        )

    raise ValueError("No valid circuit found")


def restore(board: Board, required: Edges) -> Board:
    def tile(r: int, c: int) -> str:
        if board[r][c] == "#":
            return "#"

        shape: Shape = frozenset(
            direction
            for dr, dc, direction, _ in DIRECTIONS
            if edge((r, c), (r + dr, c + dc)) in required
        )

        return TILES[shape]

    return tuple(
        "".join(tile(r, c) for c in range(len(row))) for r, row in enumerate(board)
    )


def part2(text: str) -> int:
    board = fixed_point(step, parse(text))
    graph = build_graph(board)
    state = initial_state(board, graph)
    required = search(graph, state)

    return print_time(restore(board, required))


with open("input.txt") as f:
    text = f.read()
    print(part1(text))
    print(part2(text))
