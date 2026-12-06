from functools import cache
import itertools

import aoc_util
import re


def dist_from(graph: dict[int, set[int]]):

    @cache
    def dfunc(a: int) -> dict[int, int]:
        border = [a]
        dists = {a: 0}
        while border:
            working = border
            border = []
            for d in working:
                ddist = dists[d]
                for dN in graph[d]:
                    if dN not in dists or ddist < dists[dN] - 1:
                        dists[dN] = ddist + 1
                        border.append(dN)
        return dists

    return dfunc


def part1(data):
    graph: dict[int, set[int]] = {}
    for line in data:
        m = re.fullmatch(r"(\d+)-([\d,]+)", line)
        if m == None:
            raise ValueError(f"Unparseable: {line!r}")
        src = int(m.group(1))
        dests = list(map(int, m.group(2).split(",")))
        graph.setdefault(src, set()).update(dests)
        for dst in dests:
            graph.setdefault(dst, set()).update([src])
    corners = []
    for spot, spotN in graph.items():
        if len(spotN) == 2:
            corners.append(spot)
    if len(corners) != 4:
        raise ValueError(f"Found wrong number of corners: {len(corners)}")
    dfunc = dist_from(graph)
    corner_dists = list(map(dfunc, corners))
    for c in graph:
        d = corner_dists[0][c]
        if all(ddict[c] == d for ddict in corner_dists):
            return (c, dfunc, corners)
    raise ValueError("Center not found")


def circle(center: tuple[int, int], radius: int) -> set[tuple[int, int]]:
    retval = set()
    for i in range(radius + 1):
        retval.add((center[0] - radius + i, center[1] + i))
        retval.add((center[0] + radius - i, center[1] + i))
        retval.add((center[0] + radius - i, center[1] - i))
        retval.add((center[0] - radius + i, center[1] - i))
    return retval


def manhattan(x: tuple[int, int], y: tuple[int, int]) -> int:
    return abs(x[0] - y[0]) + abs(x[1] - y[1])


def part2(dfunc, corners):
    starts = [(47, 30), (29, 59), (56, 35)]
    working = list(corners) + [2026]
    working_dists = list(map((lambda x: dfunc(x)), working))

    possible_coords: dict[int, set[tuple[int, int]]] = {}
    for idx, start in enumerate(starts):
        possible_coords[idx + 1] = {start}
    for refspot, refspot_dist in zip(working, working_dists):
        coords = None
        for idx, start in enumerate(starts):
            dist_to_known = refspot_dist[idx + 1]
            my_circle = circle(start, dist_to_known)
            if coords is None:
                coords = my_circle
            else:
                coords &= my_circle
        assert coords is not None
        possible_coords[refspot] = coords

    done = False
    while not done:
        done = True
        for a, b in itertools.combinations(possible_coords, 2):
            d = dfunc(a)[b]
            for acoord in list(possible_coords[a]):
                if not any(
                    manhattan(bcoord, acoord) == d for bcoord in possible_coords[b]
                ):
                    possible_coords[a].discard(acoord)
                    done = False
                    break
            for bcoord in list(possible_coords[b]):
                if not any(
                    manhattan(bcoord, acoord) == d for acoord in possible_coords[a]
                ):
                    possible_coords[b].discard(bcoord)
                    done = False
                    break
    return list(possible_coords[2026])[0]


if __name__ == "__main__":
    data = aoc_util.get_data_lines(6)
    ans1, dfunc, corners = part1(data)
    print(ans1)
    ans2 = part2(dfunc, corners)
    print(f"{ans2[0]},{ans2[1]}")
