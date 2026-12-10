import aoc_util
import heapq


def init():
    return


def nbs1(spot):
    x, y = spot
    return [(x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)]


def solve1(grid, robot_loc):
    border = [robot_loc]
    dists = {robot_loc: 0}
    while len(border) > 0:
        working = border
        border = []
        for spot in working:
            ch = grid[spot[0]][spot[1]]
            dist = dists[spot]
            if ch == "S":
                return dist
            if ch == "#":
                continue
            for nb in nbs1(spot):
                if nb not in dists:
                    dists[nb] = dist + 1
                    border.append(nb)


def solveregion1(region: str) -> int:
    grid = region.strip().split("\n")
    robot_locs = [
        (x, y)
        for (x, row) in enumerate(grid)
        for (y, ch) in enumerate(row)
        if ch == "@"
    ]
    move_total = 0
    for robot_loc in robot_locs:
        move1 = solve1(grid, robot_loc)
        assert move1
        move_total += move1
    return move_total


def nbs2(spots, grid) -> list[tuple[tuple[int, int], ...]]:
    nb_possibilities = []
    for spot in spots:
        x, y = spot
        testmoves = [(x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)]
        moves: list[tuple[int, int] | None] = [None] * 4
        for idx in range(len(testmoves)):
            if grid[testmoves[idx][0]][testmoves[idx][1]] != "#":
                moves[idx] = testmoves[idx]
        nb_possibilities.append(moves)
    ans_ = []
    for idx in range(len(nb_possibilities[0])):
        ans_.append([x[idx] for x in nb_possibilities])
    ans = []
    for pans in ans_:
        if all(x is None for x in pans):
            continue
        ans.append(tuple(x or y for (x, y) in zip(pans, spots)))
    return ans


def is_winner(spots, grid):
    for spot in spots:
        if grid[spot[0]][spot[1]] != "S":
            return False
    return True


def make_dist_map(grid, start_loc):
    border = [start_loc]
    dists = {start_loc: 0}
    while len(border) > 0:
        working = border
        border = []
        for spot in working:
            ch = grid[spot[0]][spot[1]]
            dist = dists[spot]
            if ch == "#":
                continue
            for nb in nbs1(spot):
                if nb not in dists:
                    dists[nb] = dist + 1
                    border.append(nb)
    return dists


def solveregion2(region):
    grid = region.strip().split("\n")
    s_locs = tuple(
        [
            (x, y)
            for (x, row) in enumerate(grid)
            for (y, ch) in enumerate(row)
            if ch == "S"
        ]
    )
    dist_map = {}
    for s_loc in s_locs:
        dist_map.update(make_dist_map(grid, s_loc))

    robot_locs = tuple(
        [
            (x, y)
            for (x, row) in enumerate(grid)
            for (y, ch) in enumerate(row)
            if ch == "@"
        ]
    )

    heap: list[tuple[int, tuple[tuple[int, int], ...]]] = [(0, robot_locs)]
    dists = {robot_locs: 0}
    while len(heap) > 0:
        _, spot = heapq.heappop(heap)
        dist = dists[spot]
        if is_winner(spot, grid):
            return dist
        for nb in nbs2(spot, grid):
            if dist + 1 < dists.get(nb, dist + 30):
                dists[nb] = dist + 1
                maxds = [dist_map[s] for s in nb]
                heapq.heappush(heap, (dists[nb] + max(maxds), nb))
    raise ValueError("Couldn't solve region")


def part1(data):
    ans = 1
    for para in data:
        ans *= solveregion1(para)
    return ans


def part2(data):
    ans = 1
    for para in data:
        p = solveregion2(para)
        # print(p)
        ans *= p
    return ans


if __name__ == "__main__":
    init()
    data = aoc_util.get_data_paras(10)
    print(part1(data))
    print(part2(data))
