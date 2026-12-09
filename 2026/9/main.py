from collections import deque
from collections.abc import Iterable, Sequence
from typing import Literal

# Domain types


type Board = tuple[str, ...]
type Grid = Sequence[Sequence[str]]
type Position = tuple[int, int]
type Direction = Literal["U", "D", "L", "R"]
type Shape = frozenset[Direction]
type Edge = tuple[Position, Position]
type Edges = frozenset[Edge]
type State = tuple[Edges, Edges]
type Graph = dict[Position, Edges]


# Constants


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
    (-1,  0, "U", "D"),
    ( 1,  0, "D", "U"),
    ( 0, -1, "L", "R"),
    ( 0,  1, "R", "L"),
)  # fmt: skip


# Board utilities


def parse(text: str) -> Board:
    return tuple(text.strip().splitlines())


def get(board: Grid, r: int, c: int) -> str:
    return (
        board[r][c]
        if 0 <= r < len(board) and 0 <= c < len(board[r])
        else "#"
    )  # fmt: skip


def print_time(board: Board) -> int:
    return sum(
        COSTS.get(tile, 0) * (1 + r + 1000 * c)
        for r, row in enumerate(board)
        for c, tile in enumerate(row)
    )


# Local deduction


def candidates(board: Grid, r: int, c: int) -> tuple[str, ...]:
    constraints = tuple(
        (direction, opposite in SHAPES[neighbor])
        for dr, dc, direction, opposite in DIRECTIONS
        if (neighbor := get(board, r + dr, c + dc)) != "."
    )

    return tuple(
        tile
        for tile, shape in SHAPES.items()
        if tile != "#"
        and all(
            (direction in shape) == connected
            for direction, connected in constraints
        )
    )  # fmt: skip


def solve_board(board: Board) -> Board:
    cells = [list(row) for row in board]

    queue = deque(
        (r, c)
        for r, row in enumerate(board)
        for c, tile in enumerate(row)
        if tile == "."
    )

    while queue:
        r, c = queue.popleft()

        if cells[r][c] != ".":
            continue

        possible = candidates(cells, r, c)

        if len(possible) != 1:
            continue

        cells[r][c] = possible[0]

        queue.extend(
            (r + dr, c + dc)
            for dr, dc, _, _ in DIRECTIONS
            if get(cells, r + dr, c + dc) == "."
        )

    return tuple(map("".join, cells))


# Graph construction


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


def tile_edges(p: Position, tile: str) -> Edges:
    r, c = p

    return frozenset(
        edge(p, (r + dr, c + dc))
        for dr, dc, direction, _ in DIRECTIONS
        if direction in SHAPES[tile]
    )


def initial_state(board: Board, graph: Graph) -> State:
    known = {
        (r, c): tile_edges((r, c), board[r][c])
        for r, c in graph
        if board[r][c] != "."
    }  # fmt: skip

    required = frozenset().union(*known.values())
    all_edges = frozenset().union(*graph.values())

    possible = frozenset(
        e
        for e in all_edges
        if all(
            p not in known or e in known[p]
            for p in e
        )
    )  # fmt: skip

    return required, possible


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
        "".join(tile(r, c) for c in range(len(row)))
        for r, row in enumerate(board)
    )  # fmt: skip


# Constraint propagation


def propagate(
    graph: Graph,
    state: State,
    seeds: Iterable[Position] | None = None,
) -> State | None:
    required, possible = map(set, state)

    if not required <= possible:
        return None

    queue = deque(graph if seeds is None else seeds)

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


# Cycle constraints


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

    # Traverse open paths from their endpoints.
    for p in graph:
        if p not in remaining or len(graph[p] & required) != 1:
            continue

        path = walk(graph, required, p)
        remaining.difference_update(path)

        if len(path) < len(graph):
            closing = edge(path[0], path[-1])

            if closing in possible and closing not in required:
                forbidden.add(closing)

    # Remaining nontrivial components are closed cycles.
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


def reduce_state(
    graph: Graph,
    state: State,
    seeds: Iterable[Position] | None = None,
) -> State | None:
    while True:
        propagated = propagate(graph, state, seeds)

        if propagated is None:
            return None

        reduced = prevent_subcycles(graph, propagated)

        if reduced is None or reduced == propagated:
            return reduced

        seeds = {
            p
            for e in propagated[1] - reduced[1]
            for p in e
        }  # fmt: skip

        state = reduced


# Backtracking search


def select_edge(graph: Graph, state: State) -> Edge:
    required, possible = state
    unknown = possible - required

    _, _, _, choices = min(
        (
            len(choices),
            -len(edges & required),
            p,
            choices,
        )
        for p, edges in graph.items()
        if (choices := edges & unknown)
    )

    return min(choices)


def search(graph: Graph, initial: State) -> Edges:
    stack: list[tuple[State, Iterable[Position] | None]] = [(initial, None)]

    while stack:
        current, seeds = stack.pop()
        state = reduce_state(graph, current, seeds)

        if state is None:
            continue

        required, possible = state

        if required == possible:
            return required

        e = select_edge(graph, state)

        stack.extend(
            (
                ((required, possible - {e}), e),
                ((required | {e}, possible), e),
            )
        )

    raise ValueError("No valid circuit found")


def solve_circuit(board: Board) -> Board:
    graph = build_graph(board)
    state = initial_state(board, graph)
    required = search(graph, state)

    return restore(board, required)


# Puzzle solutions


def part1(text: str) -> int:
    return print_time(solve_board(parse(text)))


def part2(text: str) -> int:
    return print_time(solve_circuit(parse(text)))


with open("input.txt") as f:
    text = f.read()
    print(part1(text))
    print(part2(text))
