from functools import cache
import itertools
import math
import re
import numpy as np
import aoc_util


def part1(parsed):
    world = {}
    while "SHOVEL" not in world:
        for f in parsed:
            try:
                run(world, f)
            except KeyError:
                pass
    return world["SHOVEL"]


def get_rel_from_path(
    type_2_graph: dict[str, dict[str, tuple[int, int]]], start: str, end: str
) -> tuple[int, int]:
    border = [start]
    rel_from_start = {start: (0, 0)}
    while len(border) > 0:
        working = border
        border = []
        for pt in working:
            myoff = rel_from_start[pt]
            if pt == end:
                return myoff
            for nextPt, nxoff in type_2_graph[pt].items():
                if nextPt not in rel_from_start:
                    rel_from_start[nextPt] = (myoff[0] + nxoff[0], myoff[1] + nxoff[1])
                    border.append(nextPt)
    raise ValueError(f"No path from {start} to {end}")


def mk_synthetic_type_2_rule(von, off, zu):
    return (
        "*synthetic*",
        None,
        None,
        None,
        von,
        off[0],
        off[1],
        zu,
        None,
        None,
        None,
    )


def part2(parsed):
    vars = set()
    for p in parsed:
        newvars = filter(None, [p[1], p[4], p[7], p[8], p[9], p[10]])
        vars.update(newvars)
    # print(len(vars))
    var2num = {v: idx for (idx, v) in enumerate(sorted(vars))}
    num2var: list[None | str] = [None] * len(var2num)
    for v, idx in var2num.items():
        assert isinstance(v, str)
        num2var[idx] = v
    world = {}
    while True:
        pworldlen = len(world)
        for f in parsed:
            try:
                run(world, f)
            except KeyError:
                pass
        if len(world) == pworldlen:
            break
    # print("world len", len(world))
    type_2_parsed = [
        x for x in parsed if x[4] is not None if not (x[4] in world and x[7] in world)
    ]
    type_3_parsed = [
        x
        for x in parsed
        if x[8] is not None
        if not (x[8] in world and x[9] in world and x[10] in world)
    ]
    while "X" not in world:
        # print(f"Type 2, 3 rulecount: ", (len(type_2_parsed), len(type_3_parsed)))
        min_world = min(world)
        min_world_loc = world[min_world]
        for oth in world:
            if oth != min_world:
                oth_loc = world[oth]
                type_2_parsed.append(
                    mk_synthetic_type_2_rule(
                        min_world,
                        (min_world_loc[0] - oth_loc[0], min_world_loc[1] - oth_loc[1]),
                        oth,
                    )
                )
        type_1_parsed = [
            (
                "*",
                min_world,
                min_world_loc[0],
                min_world_loc[1],
                None,
                None,
                None,
                None,
                None,
                None,
                None,
            )
        ]
        type_2_graph: dict[str, dict[str, tuple[int, int]]] = {}
        for p in type_2_parsed:
            type_2_graph.setdefault(p[4], {}).setdefault(p[7], (int(p[5]), int(p[6])))
            type_2_graph.setdefault(p[7], {}).setdefault(p[4], (-int(p[5]), -int(p[6])))
        type_2_class = {v: v for v in vars}
        type_2_class_inv = {v: [v] for v in vars}
        for p in type_2_parsed:
            if type_2_class[p[4]] != type_2_class[p[7]]:
                new_class = min(type_2_class[p[4]], type_2_class[p[7]])
                dead_class = max(type_2_class[p[4]], type_2_class[p[7]])
                for v in type_2_class_inv[dead_class]:
                    type_2_class[v] = new_class
                type_2_class_inv[new_class].extend(type_2_class_inv[dead_class])
                del type_2_class_inv[dead_class]
        t3_rules_to_drop = set()
        for pidx1, pidx2 in itertools.combinations(range(len(type_3_parsed)), 2):
            if pidx2 in t3_rules_to_drop or pidx1 in t3_rules_to_drop:
                continue
            p1, p2 = list(type_3_parsed[pidx1]), list(type_3_parsed[pidx2])
            # if p1[0].startswith("JD is between") and p2[0].startswith("JD is between"):
            #     breakpoint()
            if type_2_class[p1[8]] == type_2_class[p2[8]]:
                if type_2_class[p1[9]] == type_2_class[p2[9]]:
                    if type_2_class[p1[10]] == type_2_class[p2[10]]:
                        t3_rules_to_drop.add(pidx2)
                        continue
                    rel8 = get_rel_from_path(type_2_graph, p1[8], p2[8])
                    rel9 = get_rel_from_path(type_2_graph, p1[9], p2[9])
                    rel10 = (2 * rel8[0] - rel9[0], 2 * rel8[1] - rel9[1])
                    type_2_parsed.append(
                        mk_synthetic_type_2_rule(p1[10], rel10, p2[10])
                    )
                    t3_rules_to_drop.add(pidx2)
                    continue
                if type_2_class[p1[10]] == type_2_class[p2[10]]:
                    rel8 = get_rel_from_path(type_2_graph, p1[8], p2[8])
                    rel10 = get_rel_from_path(type_2_graph, p1[10], p2[10])
                    rel9 = (2 * rel8[0] - rel10[0], 2 * rel8[1] - rel10[1])
                    type_2_parsed.append(mk_synthetic_type_2_rule(p1[9], rel9, p2[9]))
                    t3_rules_to_drop.add(pidx2)
                    continue
                if type_2_class[p1[9]] == type_2_class[p2[10]]:
                    rel8 = get_rel_from_path(type_2_graph, p1[8], p2[8])
                    rel10 = get_rel_from_path(type_2_graph, p1[9], p2[10])
                    rel9 = (2 * rel8[0] - rel10[0], 2 * rel8[1] - rel10[1])
                    type_2_parsed.append(mk_synthetic_type_2_rule(p1[10], rel9, p2[9]))
                    t3_rules_to_drop.add(pidx2)
                    continue
                if type_2_class[p1[10]] == type_2_class[p2[9]]:
                    rel8 = get_rel_from_path(type_2_graph, p1[8], p2[8])
                    rel10 = get_rel_from_path(type_2_graph, p1[10], p2[9])
                    rel9 = (2 * rel8[0] - rel10[0], 2 * rel8[1] - rel10[1])
                    type_2_parsed.append(mk_synthetic_type_2_rule(p1[9], rel9, p2[10]))
                    t3_rules_to_drop.add(pidx2)
                    continue
            elif (
                type_2_class[p1[9]] == type_2_class[p2[9]]
                and type_2_class[p1[10]] == type_2_class[p2[10]]
            ):
                rel9 = get_rel_from_path(type_2_graph, p1[9], p2[9])
                rel10 = get_rel_from_path(type_2_graph, p1[10], p2[10])
                rel8 = ((rel9[0] + rel10[0]) // 2, (rel9[1] + rel10[1]) // 2)
                type_2_parsed.append(mk_synthetic_type_2_rule(p1[8], rel8, p2[8]))
                t3_rules_to_drop.add(pidx2)
            elif (
                type_2_class[p1[9]] == type_2_class[p2[10]]
                and type_2_class[p1[10]] == type_2_class[p2[9]]
            ):
                rel9 = get_rel_from_path(type_2_graph, p1[9], p2[10])
                rel10 = get_rel_from_path(type_2_graph, p1[10], p2[9])
                rel8 = ((rel9[0] + rel10[0]) // 2, (rel9[1] + rel10[1]) // 2)
                type_2_parsed.append(mk_synthetic_type_2_rule(p1[8], rel8, p2[8]))
                t3_rules_to_drop.add(pidx2)
        for t3idx in sorted(t3_rules_to_drop, reverse=True):
            del type_3_parsed[t3idx]
        # print(f"type 2 classes: {len(type_2_class_inv)}")
        world = {}
        while True:
            pworldlen = len(world)
            for f in type_1_parsed + type_2_parsed + type_3_parsed:
                try:
                    run(world, f)
                except KeyError:
                    pass
            if len(world) == pworldlen:
                break
        # print("world2 len ", len(world), " ", "X" in world)
        type_2_parsed = [
            x for x in type_2_parsed if not (x[4] in world and x[7] in world)
        ]
        type_3_parsed = [
            x
            for x in type_3_parsed
            if not (x[8] in world and x[9] in world and x[10] in world)
        ]
    return world["X"]


def run(world, instruction):
    if instruction[1] is not None:
        world[instruction[1]] = (int(instruction[2]), int(instruction[3]))
    elif instruction[4] is not None:
        if instruction[4] not in world and instruction[7] in world:
            refloc = world[instruction[7]]
            world[instruction[4]] = (
                refloc[0] + int(instruction[5]),
                refloc[1] + int(instruction[6]),
            )
        else:
            refloc = world[instruction[4]]
            world[instruction[7]] = (
                refloc[0] - int(instruction[5]),
                refloc[1] - int(instruction[6]),
            )
    else:
        if instruction[9] in world and instruction[10] in world:
            ref1 = world[instruction[9]]
            ref2 = world[instruction[10]]
            world[instruction[8]] = ((ref1[0] + ref2[0]) // 2, (ref1[1] + ref2[1]) // 2)
        elif instruction[8] in world and instruction[9] in world:
            ref1 = world[instruction[8]]
            ref2 = world[instruction[9]]
            world[instruction[10]] = (2 * ref1[0] - ref2[0], 2 * ref1[1] - ref2[1])
        else:
            ref1 = world[instruction[8]]
            ref2 = world[instruction[10]]
            world[instruction[9]] = (2 * ref1[0] - ref2[0], 2 * ref1[1] - ref2[1])


def parse_data(lines):
    parser = re.compile(
        r"(\w+) is at (-?\d+),(-?\d+)|(\w+) is ([-+]\d+),([-+]\d+) from (\w+)|(\w+) is between (\w+) and (\w+)"
    )
    parsed_instrs = []
    for line in lines:
        m = parser.fullmatch(line)
        if m is None:
            raise ValueError("Bad line " + repr(line))
        parsed_instrs.append((line, *(m.groups())))
    return parsed_instrs


if __name__ == "__main__":
    data = aoc_util.get_data_lines(7)

    parsed = parse_data(data)
    ans1 = part1(parsed)
    print(ans1)
    ans2 = part2(parsed)
    print(f"{ans2}")
