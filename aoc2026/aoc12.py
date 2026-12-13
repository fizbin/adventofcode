from functools import cache
import re

import aoc_util


def init():
    pass


def parse_data(data: str) -> dict[str, tuple[tuple[str], tuple[str]]]:
    ret = {}
    rooms = data.strip().split("\n\n\n")
    for room in rooms:
        paras = room.strip().split("\n\n")
        if len(paras) != 3:
            assert False, repr(paras)
        m = re.search(r'"(\S)"', paras[0])
        assert m, f"Unparseable {paras[0]}"
        room_type = m.group(1)
        recursive = paras[1].strip().split("\n")
        mundane = paras[2].strip().split("\n")
        ret[room_type] = (tuple(recursive), tuple(mundane))
    return ret


BIG_ENOUGH = 10**18


def dist_func(parsed):

    def dests_level0(
        room_type: str,
    ) -> dict[tuple[int, int], dict[tuple[int, int], int]]:
        grid = {}
        starts: list[tuple[int, int]] = []
        width = len(parsed[room_type][1][0])
        height = len(parsed[room_type][1])
        for x, line in enumerate(parsed[room_type][1]):
            for y, ch in enumerate(line):
                if ch == ".":
                    grid[(x, y)] = ch
                    if y == width - 1 or x == height - 1 or y == 0 or x == 0:
                        starts.append((x, y))
        dists = {s: {s: 0} for s in starts}
        border = list(starts)
        ends: set[tuple[int, int]] = set()
        while len(border) > 0:
            working = border
            border = []
            for x, y in working:
                my_dists = dists[(x, y)]
                if x == 0 or y == 0 or x == height - 1 or y == height - 1:
                    ends.add((x, y))
                nbs = [
                    n
                    for n in [(x + 1, y), (x - 1, y), (x, y - 1), (x, y + 1)]
                    if n in grid
                ]
                for n in nbs:
                    nb_dists = dists.setdefault(n, {})
                    should_use = False
                    for start, dist in my_dists.items():
                        if dist + 1 < nb_dists.get(start, BIG_ENOUGH):
                            should_use = True
                            nb_dists[start] = min(
                                dist + 1, nb_dists.get(start, BIG_ENOUGH)
                            )
                    if should_use:
                        border.append(n)
        ret: dict[tuple[int, int], dict[tuple[int, int], int]] = {}
        for end in ends:
            for start, dist in dists[end].items():
                ret.setdefault(start, {})[end] = dist
        return ret

    @cache
    def dests(
        room_type: str, level: int
    ) -> dict[tuple[int, int], dict[tuple[int, int], int]]:
        if level == 0:
            return dests_level0(room_type)
        # recursive case...
        child_height = len(parsed[room_type][1]) * len(parsed[room_type][0]) ** (
            level - 1
        )
        child_width = len(parsed[room_type][1][0]) * len(parsed[room_type][0][0]) ** (
            level - 1
        )
        unexpanded_width = len(parsed[room_type][0][0])
        unexpanded_height = len(parsed[room_type][0])
        grid = {}
        unexpanded_starts: list[tuple[int, int]] = []
        for x, line in enumerate(parsed[room_type][0]):
            for y, ch in enumerate(line):
                grid[(x, y)] = ch
                if (
                    y == unexpanded_width - 1
                    or x == unexpanded_height - 1
                    or y == 0
                    or x == 0
                ):
                    unexpanded_starts.append((x, y))
        starts: list[tuple[tuple[int, int], tuple[int, int]]] = []
        for s in unexpanded_starts:
            child_dists = dests(grid[s], level - 1)
            for cs in child_dists:
                x, y = s
                cx, cy = cs
                if (
                    (x == 0 and cx == 0)
                    or (y == 0 and cy == 0)
                    or (x == unexpanded_height - 1 and cx == child_height - 1)
                    or (y == unexpanded_width - 1 and cy == child_width - 1)
                ):
                    starts.append((s, cs))
        dists = {s: {s: 0} for s in starts}
        border = list(starts)
        ends: set[tuple[tuple[int, int], tuple[int, int]]] = set()
        while len(border) > 0:
            working = border
            border = []
            for (x, y), (cx, cy) in working:
                if (
                    (x == 0 and cx == 0)
                    or (y == 0 and cy == 0)
                    or (x == unexpanded_height - 1 and cx == child_height - 1)
                    or (y == unexpanded_width - 1 and cy == child_width - 1)
                ):
                    ends.add(((x, y), (cx, cy)))
                nbs: dict[tuple[tuple[int, int], tuple[int, int]], int] = {}
                if cx == 0:
                    cwall = (-1, 0)
                elif cx == child_height - 1:
                    cwall = (1, 0)
                elif cy == 0:
                    cwall = (0, -1)
                elif cy == child_width - 1:
                    cwall = (0, 1)
                else:
                    assert (
                        False
                    ), f"Weird location at level {level}: {((x,y),(cx,cy))} with child dims {{child_height,child_width}}"
                child_dists = dests(grid[(x, y)], level - 1)
                for e, d in child_dists.get((cx, cy), {}).items():
                    nbs[((x, y), e)] = min(d, nbs.get(((x, y), e), BIG_ENOUGH))
                other_x, other_y = (x + cwall[0], y + cwall[1])
                if (other_x, other_y) in grid:
                    c_other_x, c_other_y = (
                        (cx + cwall[0]) % child_height,
                        (cy + cwall[1]) % child_width,
                    )
                    nbs[((other_x, other_y), (c_other_x, c_other_y))] = 1
                my_dists = dists[((x, y), (cx, cy))]
                for n, d_to_n in nbs.items():
                    nb_dists = dists.setdefault(n, {})
                    should_use = False
                    for start, dist in my_dists.items():
                        if dist + d_to_n < nb_dists.get(start, BIG_ENOUGH):
                            should_use = True
                            nb_dists[start] = dist + d_to_n
                    if should_use:
                        border.append(n)

        def xpand(c: tuple[tuple[int, int], tuple[int, int]]) -> tuple[int, int]:
            (x, y), (cx, cy) = c
            return (x * child_height + cx, y * child_width + cy)

        ret: dict[tuple[int, int], dict[tuple[int, int], int]] = {}
        for end in ends:
            for start, dist in dists.get(end, {}).items():
                if dist > 0:
                    ret.setdefault(xpand(start), {})[xpand(end)] = dist

        return ret

    return dests


def part1(data):
    parsed = parse_data(data)
    dfunc = dist_func(parsed)
    ans_dict = dfunc("T", 9)
    ans = BIG_ENOUGH
    for (s, sdict) in ans_dict.items():
        if s[1] == 0:
            for (e, d) in sdict.items():
                if e[0] > 0 and e[1] > 0:
                    ans = min(ans, d)
    return ans


if __name__ == "__main__":
    init()
    data = aoc_util.get_data(12)
    print(part1(data))
