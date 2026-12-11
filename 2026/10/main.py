from collections import deque
from collections.abc import Callable
from dataclasses import dataclass
from heapq import heappop, heappush
from operator import add as int_add

type Pos = tuple[int, int]
type Direction = tuple[int, int]
type State = tuple[Pos, ...]
type Distances = dict[Pos, int]
type DistanceMatrix = list[list[int | None]]
type DistanceTables = list[Distances]
type Combine = Callable[[int, int], int]


@dataclass
class Region:
    paths: set[Pos]
    robots: State
    shelters: set[Pos]


# Input parsing


def split_regions(text: str) -> list[list[str]]:
    regions: list[list[str]] = []
    rows: list[str] = []

    for line in text.splitlines():
        if line.strip():
            rows.append(line)
        elif rows:
            regions.append(rows)
            rows = []

    if rows:
        regions.append(rows)

    return regions


def parse_region(rows: list[str]) -> Region:
    cells: list[tuple[Pos, str]] = [
        ((x, y), c) for y, row in enumerate(rows) for x, c in enumerate(row)
    ]

    return Region(
        paths={p for p, c in cells if c in ".@S"},
        robots=tuple(sorted(p for p, c in cells if c == "@")),
        shelters={p for p, c in cells if c == "S"},
    )


def parse_input(text: str) -> list[Region]:
    return [parse_region(rows) for rows in split_regions(text)]


# Geometry


directions: tuple[Direction, ...] = (
    (0, -1),
    (0, 1),
    (-1, 0),
    (1, 0),
)


def add(p: Pos, direction: Direction) -> Pos:
    x, y = p
    dx, dy = direction
    return x + dx, y + dy


def neighbors(p: Pos) -> list[Pos]:
    return [add(p, direction) for direction in directions]


# BFS


def bfs(walkable: set[Pos], start: Pos) -> Distances:
    queue: deque[Pos] = deque([start])
    dist: Distances = {start: 0}

    while queue:
        p = queue.popleft()
        d = dist[p]

        for q in neighbors(p):
            if q in walkable and q not in dist:
                dist[q] = d + 1
                queue.append(q)

    return dist


# Precomputed distance tables


def distance_tables(region: Region) -> DistanceTables:
    return [bfs(region.paths, shelter) for shelter in sorted(region.shelters)]


def distance_matrix(
    tables: DistanceTables,
    state: State,
) -> DistanceMatrix:
    return [[table.get(p) for table in tables] for p in state]


# Generalized minimum-cost assignment
#
# int_add : minimum total distance
# max     : minimum bottleneck distance


def min_assignment(
    combine: Combine,
    matrix: DistanceMatrix,
) -> int | None:
    dp: dict[int, int] = {0: 0}

    for row in matrix:
        next_dp: dict[int, int] = {}

        for mask, cost in dp.items():
            for j, d in enumerate(row):
                if d is None or mask & (1 << j):
                    continue

                next_mask = mask | (1 << j)
                next_cost = combine(cost, d)

                old = next_dp.get(next_mask)

                if old is None or next_cost < old:
                    next_dp[next_mask] = next_cost

        if not next_dp:
            return None

        dp = next_dp

    return min(dp.values(), default=None)


def assignment(
    combine: Combine,
    tables: DistanceTables,
    state: State,
) -> int | None:
    return min_assignment(
        combine,
        distance_matrix(tables, state),
    )


# Broadcast movement


def broadcast(
    region: Region,
    direction: Direction,
    state: State,
) -> State:
    dx, dy = direction

    def projection(p: Pos) -> int:
        x, y = p
        return x * dx + y * dy

    occupied: set[Pos] = set(state)

    ordered: list[Pos] = sorted(
        occupied,
        key=lambda p: (projection(p), p),
        reverse=True,
    )

    for p in ordered:
        target = add(p, direction)

        if target in region.paths and target not in occupied:
            occupied.remove(p)
            occupied.add(target)

    return tuple(sorted(occupied))


def successors(region: Region, state: State) -> list[State]:
    result: list[State] = []

    for direction in directions:
        next_state = broadcast(region, direction, state)

        if next_state != state:
            result.append(next_state)

    return result


def is_goal(region: Region, state: State) -> bool:
    return all(p in region.shelters for p in state)


# Generic A* search


def a_star(
    next_states: Callable[[State], list[State]],
    heuristic: Callable[[State], int | None],
    goal: Callable[[State], bool],
    start: State,
) -> int | None:
    h = heuristic(start)

    if h is None:
        return None

    frontier: list[tuple[int, int, State]] = [(h, 0, start)]
    costs: dict[State, int] = {start: 0}

    while frontier:
        _, g, state = heappop(frontier)

        if costs.get(state) != g:
            continue

        if goal(state):
            return g

        next_g = g + 1

        for next_state in next_states(state):
            old = costs.get(next_state)

            if old is not None and old <= next_g:
                continue

            h = heuristic(next_state)

            if h is None:
                continue

            costs[next_state] = next_g

            heappush(
                frontier,
                (next_g + h, next_g, next_state),
            )

    return None


# Shared preprocessing


type PreparedRegion = tuple[Region, DistanceTables]


def prepare(region: Region) -> PreparedRegion:
    return region, distance_tables(region)


# Common solution combinator


def solve(
    solve_region: Callable[[PreparedRegion], int | None],
    regions: list[PreparedRegion],
) -> int | None:
    result: int = 1

    for region in regions:
        cost = solve_region(region)

        if cost is None:
            return None

        result *= cost

    return result


# Part 1: Min-plus assignment


def part1(regions: list[PreparedRegion]) -> int | None:
    def solve_region(prepared: PreparedRegion) -> int | None:
        region, tables = prepared
        return assignment(int_add, tables, region.robots)

    return solve(solve_region, regions)


# Part 2: A* with min-max assignment heuristic


def part2(regions: list[PreparedRegion]) -> int | None:
    def solve_region(prepared: PreparedRegion) -> int | None:
        region, tables = prepared

        return a_star(
            lambda state: successors(region, state),
            lambda state: assignment(max, tables, state),
            lambda state: is_goal(region, state),
            region.robots,
        )

    return solve(solve_region, regions)


# Main


def show_result(result: int | None) -> str:
    return "No solution" if result is None else str(result)


with open("input.txt") as f:
    regions = [prepare(region) for region in parse_input(f.read())]
    print(f"Part 1: {show_result(part1(regions))}")
    print(f"Part 2: {show_result(part2(regions))}")
