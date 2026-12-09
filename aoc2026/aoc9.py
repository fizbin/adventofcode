import aoc_util

#
#    2
#   1.8
#    4
#
GRID_SHAPES_BY_OBSTRUCTION = {3: "F", 6: "-", 12: "J", 9: "|", 5: "L", 10: "7"}

GRID_SHAPES_BY_TRACE = {(x ^ 15): y for (x, y) in GRID_SHAPES_BY_OBSTRUCTION.items()}

OBSTRUCTION_BY_CHAR = {"7": 10, "F": 3, "-": 6, "J": 12, "|": 9, "L": 5, "#": 15}

COST_BY_CHAR = {"7": 7, "F": 5, "-": 3, "J": 13, "|": 2, "L": 11, "#": 0, ".": 0}


def part1(data):
    grid = [["#"] + list(line) + ["#"] for line in data]
    width = len(grid[0])
    grid = [["#"] * width] + grid + [["#"] * width]
    done = False
    while not done:
        done = True
        for x, row in enumerate(grid):
            for y, ch in enumerate(row):
                if ch == ".":
                    obs_total = 0
                    trace_total = 0
                    for weight, (xo, yo) in [
                        (1, (0, -1)),
                        (2, (-1, 0)),
                        (8, (0, 1)),
                        (4, (1, 0)),
                    ]:
                        ref = grid[x + xo][y + yo]
                        if ref == ".":
                            continue
                        obstructs = ((8 // weight) & OBSTRUCTION_BY_CHAR[ref]) != 0
                        traces = not obstructs
                        obs_total += int(obstructs) * weight
                        trace_total += int(traces) * weight
                    if obs_total in GRID_SHAPES_BY_OBSTRUCTION:
                        grid[x][y] = GRID_SHAPES_BY_OBSTRUCTION[obs_total]
                        done = False
                    elif trace_total in GRID_SHAPES_BY_TRACE:
                        grid[x][y] = GRID_SHAPES_BY_TRACE[trace_total]
                        done = False
    cost = 0
    for x, row in enumerate(grid):
        for y, ch in enumerate(row):
            cost += COST_BY_CHAR[ch] * (1 + (x - 1) + 1000 * (y - 1))
    return cost


def inc_dot(current):
    choices = [".", "-", "|", "L", "J", "7", "F"]
    cur_idx = choices.index(current)
    nxt_idx = cur_idx + 1
    if nxt_idx >= len(choices):
        return None
    return choices[nxt_idx]


def works_with_neighbors(grid, spot, ch):
    x, y = spot
    obs_total = 0
    trace_total = 0
    for weight, (xo, yo) in [
        (1, (0, -1)),
        (2, (-1, 0)),
        (8, (0, 1)),
        (4, (1, 0)),
    ]:
        ref = grid[x + xo][y + yo]
        if ref == ".":
            continue
        obstructs = ((8 // weight) & OBSTRUCTION_BY_CHAR[ref]) != 0
        traces = not obstructs
        obs_total += int(obstructs) * weight
        trace_total += int(traces) * weight
    ch_obs = OBSTRUCTION_BY_CHAR[ch]
    ch_trace = 15 ^ ch_obs

    obs_compat = obs_total == (obs_total & ch_obs)
    trace_compat = trace_total == (trace_total & ch_trace)

    return obs_compat and trace_compat


def is_one_loop(grid):
    graph = {}
    for x, row in enumerate(grid):
        for y, ch in enumerate(row):
            if ch != "#":
                assert ch != "."
                obs = OBSTRUCTION_BY_CHAR[ch]
                nbs = []
                for weight, (xo, yo) in [
                    (1, (0, -1)),
                    (2, (-1, 0)),
                    (8, (0, 1)),
                    (4, (1, 0)),
                ]:
                    if weight & obs == 0:
                        nbs.append(((x + xo), (y + yo)))
                graph[(x, y)] = nbs
    found = set()
    border = [min(d for d in graph)]
    while len(border) > 0:
        working = border
        border = []
        for dot in working:
            for nb in graph[dot]:
                if nb not in found:
                    found.add(nb)
                    border.append(nb)
    return len(found) == len(graph)


def isolated_loop_at(grid, start):
    found = set()
    border = [start]
    while len(border) > 0:
        working = border
        border = []
        for dot in working:
            x, y = dot
            ch = grid[x][y]
            assert ch != "#"
            if ch == ".":
                return False
            obs = OBSTRUCTION_BY_CHAR[ch]
            nbs = []
            for weight, (xo, yo) in [
                (1, (0, -1)),
                (2, (-1, 0)),
                (8, (0, 1)),
                (4, (1, 0)),
            ]:
                if weight & obs == 0:
                    nbs.append(((x + xo), (y + yo)))
            for nb in nbs:
                if nb not in found:
                    border.append(nb)
                    found.add(nb)
    return True


def part2(data):
    grid = [["#"] + list(line) + ["#"] for line in data]
    width = len(grid[0])
    grid = [["#"] * width] + grid + [["#"] * width]
    done = False
    while not done:
        done = True
        for x, row in enumerate(grid):
            for y, ch in enumerate(row):
                if ch == ".":
                    obs_total = 0
                    trace_total = 0
                    for weight, (xo, yo) in [
                        (1, (0, -1)),
                        (2, (-1, 0)),
                        (8, (0, 1)),
                        (4, (1, 0)),
                    ]:
                        ref = grid[x + xo][y + yo]
                        if ref == ".":
                            continue
                        obstructs = ((8 // weight) & OBSTRUCTION_BY_CHAR[ref]) != 0
                        traces = not obstructs
                        obs_total += int(obstructs) * weight
                        trace_total += int(traces) * weight
                    if obs_total in GRID_SHAPES_BY_OBSTRUCTION:
                        grid[x][y] = GRID_SHAPES_BY_OBSTRUCTION[obs_total]
                        done = False
                    elif trace_total in GRID_SHAPES_BY_TRACE:
                        grid[x][y] = GRID_SHAPES_BY_TRACE[trace_total]
                        done = False
    dotcount = 0
    dotspots = []
    for x, row in enumerate(grid):
        for y, ch in enumerate(row):
            if ch == ".":
                dotspots.append((x, y))
                dotcount += 1
    dotidx = 0
    while True:
        while dotidx < dotcount:
            assert dotidx >= 0

            dotspot = dotspots[dotidx]
            x, y = dotspot
            nxt_choice = inc_dot(grid[x][y])
            if nxt_choice is not None:
                grid[x][y] = nxt_choice
                if works_with_neighbors(grid, dotspot, nxt_choice):
                    dotidx += 1
                    if dotidx < dotcount and isolated_loop_at(grid, dotspot):
                        dotidx -= 1
                continue
            grid[x][y] = "."
            dotidx -= 1
        if is_one_loop(grid):
            break
        dotidx -= 1

    cost = 0
    for x, row in enumerate(grid):
        for y, ch in enumerate(row):
            # print(ch,end='')
            cost += COST_BY_CHAR[ch] * (1 + (x - 1) + 1000 * (y - 1))
        # print()
    return cost


if __name__ == "__main__":
    data = aoc_util.get_data_lines(9)
    print(part1(data))
    print(part2(data))
