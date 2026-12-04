# day01.py

from collections import Counter

def parse(input):
    return [int(line) for line in input]

def part_a(data):
    counts = Counter(data)
    most_common = counts.most_common(3)
    return most_common[0][0] * most_common[1][0] * most_common[2][0]

def part_b(data):
    counts = Counter(data)
    least_common = counts.most_common()[-3:]
    return least_common[0][0] * least_common[1][0] * least_common[2][0]

