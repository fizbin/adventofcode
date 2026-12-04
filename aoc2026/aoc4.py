import aoc_util


def instructions_needed(barcode: str) -> int:
    ilen = 0
    while True:
        ilen += 1
        arr: list[str|None] = [None] * ilen
        for idx, color in enumerate(barcode):
            if color == '?':
                continue
            if arr[idx % ilen] is not None and arr[idx % ilen] != color:
                break
            arr[idx % ilen] = color
        else:
            return ilen


def part1(data):
    return sum(instructions_needed(line) for line in data)

def part2(data):
    return instructions_needed("".join(data))

if __name__ == "__main__":
    data = aoc_util.get_data_lines(4)
    print(part1(data))
    print(part2(data))
