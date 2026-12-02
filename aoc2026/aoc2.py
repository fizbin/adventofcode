from collections import Counter

import aoc_util

COLORS = "roygbv"


def part1(data):
    idx = 0
    for c in data:
        idx += 1
        while idx % 6 != COLORS.index(c):
            idx += 1
    return idx


def dist(prog):
    idx = 0
    for c in data:
        idx += 1
        while idx % 6 != COLORS.index(c):
            idx += 1
    return idx


def part2(data):
    best_moves = {}
    for idx, c in enumerate(COLORS):
        bestorder = ""
        for behind in range(6):
            bestorder += COLORS[(idx - behind) % 6]
        best_moves[c] = bestorder
    remaining = dict(Counter(data).items())
    for c in COLORS:
        remaining.setdefault(c, 0)
    fdist = 0
    while sum(remaining.values()) > 0:
        best_list = best_moves[COLORS[fdist % 6]]
        while remaining[best_list[0]] == 0:
            best_list = best_list[1:]
        c = best_list[0]
        remaining[c] -= 1
        fdist += 1
        while fdist % 6 != COLORS.index(c):
            fdist += 1
    return fdist


if __name__ == "__main__":
    data = aoc_util.get_data(2).strip()
    print(part1(data))
    print(part2(data))
