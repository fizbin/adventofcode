import re

import aoc_util


def init():
    return


def part1(data):
    acc = 2026
    parser = re.compile(
        r"acc = *(?:acc *\+ *(-?\d+)|(-?\d+) *- *acc) *(?:if acc *< *(-?\d+)|if acc *> *(-?\d+))?\s*"
    )
    for line in data:
        if line.startswith('#'):
            continue
        m = parser.fullmatch(line)
        if m is None:
            raise ValueError(f"Unparsable {line!r}")
        if m.group(3) and acc >= int(m.group(3)):
            continue
        if m.group(4) and acc <= int(m.group(4)):
            continue
        if m.group(1):
            acc += int(m.group(1))
        elif m.group(2):
            acc = int(m.group(2)) - acc
    return acc


# need a structure that I can initialize with one value,
# and say "give me two structures representing all values >=X and <X"
# and say "merge two structures"
# and say "give me a structure representing all values with X added"
# and say "give me a structure representing all values with (X - thing_in_struct)"
# and say "give me how many IDs you have"
class AccSet:
    count: int
    loVal: int
    hiVal: int
    left: "AccSet|None"
    right: "AccSet|None"
    left_negate: bool
    left_shift: int
    right_negate: bool
    right_shift: int

    def __init__(self, val) -> None:
        self.count = 1
        self.loVal = val
        self.hiVal = val
        self.left = None
        self.right = None
        self.left_negate = False
        self.right_negate = False
        self.left_shift = 0
        self.right_shift = 0

    @staticmethod
    def empty()->"AccSet":
        ret = AccSet(0)
        ret.count = 0
        return ret

    def merge(self, other: "AccSet") -> "AccSet":
        if self.count == 0:
            return other
        if other.count == 0:
            return self
        if other is self:
            return self
        if other.loVal < self.loVal:
            return other.merge(self)
        if self.hiVal < other.loVal:
            ret = AccSet(0)
            ret.left = self
            ret.right = other
            ret.count = self.count + other.count
            ret.loVal = self.loVal
            ret.hiVal = other.hiVal
            return ret
        if self.left is None:
            assert self.right is None
            if other.left is None:
                assert other.right is None
                assert self.count == 1
                assert other.count == 1
                assert self.loVal == self.hiVal == other.loVal == other.hiVal
                return self
            return other.merge(self)
        assert self.left is not None
        assert self.right is not None
        splitpoint = (self._left_hi() + self._right_lo() + 1) // 2
        (otherlo, otherhi) = other.split_at(splitpoint)
        if self.left_negate:
            newleft = self.left.merge(otherlo.negate_shift(self.left_shift))
        else:
            newleft = self.left.merge(otherlo.shift(-self.left_shift))
        if self.left_negate:
            newright = self.right.merge(otherhi.negate_shift(self.right_shift))
        else:
            newright = self.right.merge(otherhi.shift(-self.right_shift))
        ret = AccSet(0)
        ret.left_shift = self.left_shift
        ret.right_shift = self.right_shift
        ret.left_negate = self.left_negate
        ret.right_negate = self.right_negate
        ret.loVal = min(self.loVal, other.loVal)
        ret.hiVal = max(self.hiVal, other.hiVal)
        ret.count = newleft.count + newright.count
        ret.left = newleft
        ret.right = newright
        return ret
                

    # returns (<s, >=s)
    def split_at(self, s: int) -> "tuple[AccSet,AccSet]":
        if self.loVal >= s or  self.hiVal < s:
            empty = AccSet.empty()
            if self.loVal >= s:
                return (empty, self)
            return (self, empty)
        assert self.left is not None
        assert self.right is not None
        if self.right_negate:
            nr = self.right.negate_shift(self.right_shift)
        else:
            nr = self.right.shift(self.right_shift)
        if self.left_negate:
            nl = self.left.negate_shift(self.left_shift)
        else:
            nl = self.left.shift(self.left_shift)
        if self._left_hi() < s <= self._right_lo():
            return (nl, nr)
        if s <= self._left_hi():
            (nll, nlr) = nl.split_at(s)
            return (nll, nlr.merge(nr))
        (nrl, nrr) = nr.split_at(s)
        return (nl.merge(nrl), nrr)
        

    def negate_shift(self, val: int) -> "AccSet":
        ret = AccSet(0)
        ret.count = self.count
        ret.hiVal = val - self.loVal
        ret.loVal = val - self.hiVal
        ret.right = self.left
        ret.left = self.right
        ret.right_negate = not self.left_negate
        ret.left_negate = not self.right_negate
        ret.right_shift = val - self.left_shift
        ret.left_shift = val - self.right_shift
        return ret

    def shift(self, val: int) -> "AccSet":
        if val == 0:
            return self
        ret = AccSet(0)
        ret.count = self.count
        ret.hiVal = val + self.hiVal
        ret.loVal = val + self.loVal
        ret.right = self.right
        ret.left = self.left
        ret.right_negate = self.right_negate
        ret.left_negate = self.left_negate
        ret.right_shift = val + self.right_shift
        ret.left_shift = val + self.left_shift
        return ret


    def _left_hi(self) -> int:
        assert self.left is not None
        if self.left_negate:
            return self.left_shift - self.left.loVal
        return self.left.hiVal + self.left_shift

    def _right_lo(self) -> int:
        assert self.right is not None
        if self.right_negate:
            return self.right_shift - self.right.hiVal
        return self.right.loVal + self.right_shift

    def dump(self) -> str:
        if self.left is None:
            assert self.right is None
            assert self.count <= 1
            assert self.loVal == self.hiVal
            if self.count == 1:
                return f"Singleton {self.loVal}"
            return "Empty"
        assert self.right is not None
        return (f"#{self.count} ({self.loVal},{self.hiVal})"
                f" {'N' if self.left_negate else 'P'}({self.left_shift})[{self.left.dump()}]"
                f" {'N' if self.right_negate else 'P'}({self.right_shift})[{self.right.dump()}]")

def part2(data):
    acc:AccSet = AccSet(2026)
    parser = re.compile(
        r"acc = *(?:acc *\+ *(-?\d+)|(-?\d+) *- *acc) *(?:if acc *< *(-?\d+)|if acc *> *(-?\d+))?\s*"
    )
    # breakpoint()
    for line in reversed(data):
        if line.startswith('#'):
            continue
        m = parser.fullmatch(line)
        if m is None:
            raise ValueError(f"Unparsable {line!r}")
        if m.group(1):
            val = int(m.group(1))
            newacc = acc.shift(-val)
        else:
            val = int(m.group(2))
            newacc = acc.negate_shift(val)
        preserved = AccSet.empty()
        if m.group(3):
            val = int(m.group(3))
            (_, preserved) = acc.split_at(val) # {x for x in acc if x >= val}
            (newacc, _) = newacc.split_at(val) # {x for x in newacc if x < val}
        elif m.group(4):
            val = int(m.group(4))
            (preserved, _) = acc.split_at(val+1) # {x for x in acc if x <= val}
            (_, newacc) = newacc.split_at(val+1) # {x for x in newacc if x > val}
        acc = newacc.merge(preserved)
        # print(f"{line} => {acc.count}")
    # print(f"acc: {acc.count}, {acc.loVal} -> {acc.hiVal}")
    return acc.count


if __name__ == "__main__":
    init()
    data = aoc_util.get_data_lines(11)
    print(part1(data))
    print(part2(data))
