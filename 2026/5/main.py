import re
from collections.abc import Callable
from functools import partial, reduce
from itertools import accumulate, pairwise, repeat

LIMIT = 9999
MAX = 3

type Button = Callable[[int], int]
type Buttons = tuple[Button, ...]
type States = frozenset[int]


def parse_button(button: str) -> Button:
    match button:
        case "oct":
            return lambda x: int(format(x, "o"))
        case "bksp":
            return lambda x: x // 10
        case s if "->" in s:
            a, b = s.split("->")
            return lambda x: int(str(x).replace(a, b))
        case s if s.startswith("*"):
            return lambda x: x * int(s[1:])
        case s if s.startswith("/"):
            return lambda x: x // int(s[1:])
        case s if s.isdigit():
            return lambda x: int(str(x) + s)
        case _:
            raise ValueError(f"Unknown button: {button}")


def parse(text: str) -> Buttons:
    return tuple(
        map(
            parse_button,
            re.findall(r"\[(.*?)\]", text),
        )
    )


def bounded(f: Button) -> Button:
    def apply(x: int) -> int:
        y = f(x)
        return y if y <= LIMIT else x

    return apply


def expand(buttons: Buttons, states: States) -> States:
    return states | frozenset(
        f(x)
        for x in states
        for f in buttons
    )  # fmt: skip


def reachable(buttons: Buttons) -> States:
    return reduce(
        lambda states, _: expand(buttons, states),
        range(MAX),
        frozenset({0}),
    )


def fixed_point(f, initial):
    return next(
        a
        for a, b in pairwise(accumulate(
            repeat(None),
            lambda state, _: f(state),
            initial=initial,
        ))
        if a == b
    )  # fmt: skip


def part1(text: str) -> int:
    return sum(
        reachable(
            parse(text),
        )
    )


def part2(text: str) -> int:
    buttons = tuple(map(bounded, parse(text)))

    return sum(
        fixed_point(
            partial(expand, buttons),
            frozenset({0}),
        )
    )


with open("input.txt") as f:
    text = f.read()
    print(part1(text))
    print(part2(text))
