from collections import defaultdict
from functools import partial
from itertools import product
from math import isqrt

type Graph = dict[int, set[int]]
type Point = tuple[int, int]
type Positions = dict[int, Point]
type Distances = dict[int, int]

ANCHORS = {
    1: (47, 30),
    2: (29, 59),
    3: (56, 35),
}
ID = 2026


def parse(text: str) -> Graph:
    graph: Graph = defaultdict(set)

    for line in filter(str.strip, text.splitlines()):
        src, targets = line.split("-")
        a = int(src)

        for b in map(int, targets.split(",")):
            graph[a].add(b)
            graph[b].add(a)

    return dict(graph)


def bfs(graph: Graph, start: int) -> Distances:
    distances: Distances = {}
    frontier, depth = {start}, 0

    while frontier:
        distances.update(dict.fromkeys(frontier, depth))
        frontier = {
            v
            for u in frontier
            for v in graph[u]
        } - distances.keys()  # fmt: skip
        depth += 1

    return distances


def locate(graph: Graph) -> Positions:
    m = isqrt(len(graph)) - 1
    corners = [
        v
        for v, ns in graph.items()
        if len(ns) == 2
    ]  # fmt: skip

    da = bfs(graph, corners[0])
    db = bfs(graph, next(
        v
        for v in corners
        if da[v] == m)
    )  # fmt: skip

    return {
        v: ((a - db[v] + m) // 2, (a + db[v] - m) // 2)
        for v, a in da.items()
    }  # fmt: skip


def part1(text: str) -> int:
    positions = locate(parse(text))
    mid = isqrt(len(positions)) // 2

    return next(
        v
        for v, p in positions.items()
        if p == (mid, mid)
    )  # fmt: skip


def part2(text: str) -> Point:
    positions = locate(parse(text))
    ox, oy = positions[1]
    ax, ay = ANCHORS[1]

    def transform(p: Point, i: int, sx: int, sy: int) -> Point:
        d = p[0] - ox, p[1] - oy
        return ax + sx * d[i], ay + sy * d[1 - i]

    candidates = (
        partial(transform, i=i, sx=sx, sy=sy)
        for i, sx, sy in product((0, 1), (-1, 1), (-1, 1))
    )  # fmt: skip

    valid = next(
        f for f in candidates
        if all(f(positions[v]) == p for v, p in ANCHORS.items())
    )  # fmt: skip

    return valid(positions[ID])


with open("input.txt") as f:
    text = f.read()
    print(part1(text))
    print("{},{}".format(*part2(text)))
