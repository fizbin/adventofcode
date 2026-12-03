import aoc_util


def part1(grid):
    ans = 0
    for i, row in enumerate(grid):
        for j, ch in enumerate(row):
            if ch == "#":
                for side in range(1, min(i, j) + 1):
                    if (
                        "#"
                        == grid[i - side][j - side]
                        == grid[i][j - side]
                        == grid[i - side][j]
                    ):
                        ans += 1
    return ans


def part2(grid):
    width = len(grid[0])
    ans = 0
    for i, row in enumerate(grid):
        for j, ch in enumerate(row):
            if ch == "#":
                for sideleft in range(1, j + 1):
                    for sideup in range(0, i):
                        i1, j1 = i - sideup, j - sideleft
                        i2, j2 = i - sideup - sideleft, j - sideleft + sideup
                        i3, j3 = i - sideleft, j + sideup
                        if (
                            0 <= min(i1, i2, i3)
                            and 0 <= min(j1, j2, j3)
                            and width > max(j1, j2, j3)
                        ):
                            if "#" == grid[i1][j1] == grid[i2][j2] == grid[i3][j3]:
                                # print([(i,j),(i1,j1),(i2,j2),(i3,j3)])
                                ans += 1
    return ans


if __name__ == "__main__":
    data = aoc_util.get_data_lines(3)
    grid = [list(line) for line in data]
    print(part1(grid))
    print(part2(grid))
