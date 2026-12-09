from fractions import Fraction
from typing import Final

# Domain types


type Name = str
type Point = tuple[Fraction, Fraction]
type Coefficients = dict[Name, Fraction]
type Equation = tuple[Coefficients, Point]
type Input = tuple[Equation, ...]
type Basis = dict[Name, Equation]
type Solution = dict[Name, Point]


# Constants


ZERO: Final[Fraction] = Fraction(0)
ONE: Final[Fraction] = Fraction(1)
TWO: Final[Fraction] = Fraction(2)

ORIGIN: Final[Point] = (ZERO, ZERO)

SHOVEL: Final[Name] = "SHOVEL"
TARGET: Final[Name] = "X"


# Point operations


def scale(k: Fraction, point: Point) -> Point:
    x, y = point
    return k * x, k * y


def sub(p: Point, q: Point) -> Point:
    x, y = p
    u, v = q
    return x - u, y - v


# Parsing


def parse_point(text: str) -> Point:
    x, y = text.split(",")
    return Fraction(x), Fraction(y)


def coefficients(
    *terms: tuple[Name, Fraction],
) -> Coefficients:
    result: Coefficients = {}

    for name, value in terms:
        result[name] = result.get(name, ZERO) + value

    return {
        name: value
        for name, value in result.items()
        if value != ZERO
    }  # fmt: skip


def parse_line(line: str) -> Equation:
    match line.split():
        case [a, "is", "at", p]:
            return (
                coefficients((a, ONE)),
                parse_point(p),
            )
        case [a, "is", d, "from", b]:
            return (
                coefficients((a, ONE), (b, -ONE)),
                parse_point(d),
            )
        case [a, "is", "between", b, "and", c]:
            return (
                coefficients(
                    (a, TWO),
                    (b, -ONE),
                    (c, -ONE),
                ),
                ORIGIN,
            )
        case _:
            raise ValueError(f"Invalid instruction: {line}")


def parse_input(text: str) -> Input:
    return tuple(
        map(
            parse_line,
            filter(
                str.strip,
                text.splitlines(),
            ),
        )
    )


# Equation operations


def normalize(k: Fraction, eq: Equation) -> Equation:
    cs, p = eq

    return (
        {name: value / k for name, value in cs.items()},
        scale(ONE / k, p),
    )


def subtract_scaled(
    k: Fraction,
    eq: Equation,
    row: Equation,
) -> Equation:
    cs, p = eq
    rs, q = row

    result = cs.copy()

    for name, coefficient in rs.items():
        value = result.get(name, ZERO) - k * coefficient

        if value != ZERO:
            result[name] = value
        else:
            result.pop(name, None)

    return result, sub(p, scale(k, q))


# Gaussian elimination


def eliminate(equations: Input) -> Basis:
    basis: Basis = {}

    for eq in equations:
        while eq[0]:
            cs, _ = eq

            pivot = min(cs)
            k = cs[pivot]

            if pivot not in basis:
                basis[pivot] = normalize(k, eq)
                break

            eq = subtract_scaled(k, eq, basis[pivot])

        else:
            if eq[1] != ORIGIN:
                raise ValueError("Inconsistent equations")

    return basis


# Back substitution


def back_substitute(basis: Basis) -> Solution:
    reduced: Basis = {}

    for pivot in sorted(basis, reverse=True):
        eq = basis[pivot]

        for name in tuple(eq[0]):
            if name in reduced:
                eq = subtract_scaled(
                    eq[0][name],
                    eq,
                    reduced[name],
                )

        reduced[pivot] = eq

    return {
        name: point
        for name, (cs, point) in reduced.items()
        if len(cs) == 1
    }  # fmt: skip


# Solver


def solve(equations: Input) -> Solution:
    return back_substitute(eliminate(equations))


def locate(solution: Solution, name: Name) -> Point:
    if name not in solution:
        raise ValueError(f"Undetermined location: {name}")

    return solution[name]


def part1(solution: Solution) -> Point:
    return locate(solution, SHOVEL)


def part2(solution: Solution) -> Point:
    return locate(solution, TARGET)


# Output


def format_point(point: Point) -> str:
    return ",".join(map(str, point))


with open("input.txt") as f:
    solution = solve(parse_input(f.read()))

    print(format_point(part1(solution)))
    print(format_point(part2(solution)))
