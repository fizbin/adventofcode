import aoc_util
import re
from typing import Callable


def parse_data(data: str) -> list[Callable[[int], int]]:
    parser1 = re.compile(r"\[[^\]\[]*\]")
    parser2 = re.compile(r"\[(?:(\d)|(\*\d+)|(oct)|(bksp)|(/\d+)|(\d->\d))\]")
    ans: list[Callable[[int], int]] = []
    for button in parser1.findall(data):
        m = parser2.fullmatch(button)
        if m is None:
            raise ValueError(f"Bad button {button!r}")
        if m.group(1):

            def mbutton1(val):
                return lambda n: 10 * n + val

            ans.append(mbutton1(int(m.group(1))))
        if m.group(2):

            def mbutton2(val):
                return lambda n: n * val

            ans.append(mbutton2(int(m.group(2)[1:])))
        if m.group(3):
            ans.append(lambda n: int(oct(n)[2:]))
        if m.group(4):
            ans.append(lambda n: n // 10)
        if m.group(5):

            def mbutton5(val):
                return lambda n: n // val

            ans.append(mbutton5(int(m.group(5)[1:])))
        if m.group(6):
            lft, rgt = m.group(6).split("->")

            def mbutton6(von, zu):
                return lambda n: int(str(n).replace(von, zu))

            ans.append(mbutton6(lft, rgt))
    return ans


def part1(data):
    parsed = parse_data(data)
    reachable = set()
    for m1 in parsed:
        for m2 in parsed:
            for m3 in parsed:
                reachable.add(m1(m2(m3(0))))
    return sum(reachable)


def part2(data):
    parsed = parse_data(data)
    newly_reached = [0]
    reachable = {0}
    while newly_reached:
        border = newly_reached
        newly_reached = []
        for b in border:
            for move in parsed:
                n = move(b)
                if 0 <= n <= 9999:
                    if n not in reachable:
                        reachable.add(n)
                        newly_reached.append(n)
    return sum(reachable)


if __name__ == "__main__":
    data = aoc_util.get_data(5)
    print(part1(data))
    print(part2(data))
