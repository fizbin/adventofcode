import aoc_util
from collections import Counter


def part1(data):
    f = Counter(data)
    g = f.most_common(3)
    return int(g[0][0])*int(g[1][0])*int(g[2][0])


def part2(data):
    f = Counter(data)
    g = f.most_common()
    return int(g[-1][0])*int(g[-2][0])*int(g[-3][0])


if __name__ == "__main__":
    data = aoc_util.get_data_lines(1)
    print(part1(data))
    print(part2(data))
