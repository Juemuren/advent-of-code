import re
from collections.abc import Callable
from functools import reduce

MAX = 3


def parse_button(button: str) -> Callable[[int], int]:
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


def reachable(buttons):
    return reduce(
        lambda states, _: states | frozenset(
            f(x)
            for x in states
            for f in buttons
        ),
        range(MAX),
        frozenset({0}),
    )  # fmt: skip


def part1(text):
    return sum(
        reachable(
            tuple(
                map(
                    parse_button,
                    re.findall(r"\[(.*?)\]", text),
                )
            )
        )
    )


with open("input.txt") as f:
    text = f.read()
    print(part1(text))
