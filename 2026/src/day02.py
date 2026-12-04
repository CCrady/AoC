# day02.py

import itertools
from collections import Counter

cycle_length = len("roygbv")

def parse(input):
    return input.read().rstrip()

def part_a(data):
    as_indices = ["roygbv".index(c) for c in data]

    def distance(tup):
        oldPos, newPos = tup
        return (newPos - oldPos - 1) % cycle_length + 1
    position_pairs = itertools.pairwise([0] + as_indices)
    deltas = map(distance, position_pairs)
    return sum(deltas)

def part_b(data):
    counts = Counter(data)
    num_complete_cycle_jumps = sum(map(lambda x: x - 1, counts.values()))

    incomplete_cycle_colors = filter(lambda c: c in counts, "rvbgyo")
    return cycle_length * num_complete_cycle_jumps + part_a(incomplete_cycle_colors)

