from functools import reduce
from math import isqrt


def parse_line(line):
    src, targets = line.split("-")

    return tuple(
        (int(src), int(dst))
        for dst in targets.split(",")
    )


def parse(text):
    return tuple(
        edge
        for edges in map(parse_line, text.strip().splitlines())
        for edge in edges
    )

def add_edge(graph, edge):
    a, b = edge

    return {
        **graph,
        a: graph.get(a, frozenset()) | {b},
        b: graph.get(b, frozenset()) | {a}
    }


def build_graph(edges):
    return reduce(add_edge, edges, {})

def bfs(graph, start):

    def visit(frontier, distances, depth):
        if not frontier:
            return distances

        updated = {
            **distances,
            **dict.fromkeys(frontier, depth)
        }

        next_frontier = frozenset(
            neighbor
            for node in frontier
            for neighbor in graph[node]
            if neighbor not in updated
        )

        return visit(
            next_frontier,
            updated,
            depth + 1
        )

    return visit(frozenset({start}), {}, 0)

def find_center(graph):
    if len(graph) == 1:
        return next(iter(graph))

    n = isqrt(len(graph))

    corners = filter(
        lambda node: len(graph[node]) == 2,
        graph
    )

    distances = tuple(
        bfs(graph, node) for node in corners
    )

    return next(filter(
        lambda node: all(
            d[node] == n - 1
            for d in distances
        ),
        graph
    ))

def part1(text):
    return find_center(build_graph(parse(text)))

with open("input.txt") as f:
    text = f.read()
    print(part1(text))
    # print(part2(text))
