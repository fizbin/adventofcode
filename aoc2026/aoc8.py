from functools import cache
import itertools
import math

import aoc_util
import re


def parse_input(data):
    m = re.match(r"Seed: (\S+)\nPassword start: (\d+)\nPassword length: (\d+)", data)
    assert m is not None
    return (m.group(1), int(m.group(2)), int(m.group(3)))

def part1(seed, pstart, plen):
    working = seed
    step = 0
    while len(working) < pstart + plen:
        step += 1
        addition = ''.join(reversed(working[step-1:2*step-1]))
        working += addition
    return working[pstart-1:pstart-1+plen]


def find_tri_base(target: int) -> int:
    """ans is smallest n s.t. n*(n+1)/2 >= target"""
    guesslo = max(0, int(math.sqrt(target*2)) - 10)
    guesshi = guesslo + 20
    assert ((guesslo*(guesslo+1))//2) < target <= ((guesshi*(guesshi+1))//2)
    while guesshi - guesslo > 1:
        mid = (guesshi + guesslo)//2
        if ((mid*(mid+1))//2) >= target:
            guesshi = mid
        else:
            guesslo = mid
    assert ((guesslo*(guesslo+1))//2) < target <= ((guesshi*(guesshi+1))//2)
    return guesshi


def part2(seed, pstart, plen):
    def findChar(loc):
        if loc < len(seed):
            return seed[loc]
        step = find_tri_base(loc+1-len(seed))
        step_end = len(seed) + (step*(step+1))//2
        return findChar(step+step_end-loc-2)
    return ''.join(findChar(x) for x in range(pstart-1,pstart-1+plen))

if __name__ == "__main__":
    data = aoc_util.get_data(8)
    (seed, pstart, plen) = parse_input(data)
    print(part1(seed, pstart, plen))
    print(part2(seed, 100000000000000 + pstart, plen))
