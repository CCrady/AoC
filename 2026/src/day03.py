# day03.py

from src.common import Vec2, SparsePointGrid
import itertools

def parse(input):
    return SparsePointGrid(input)

def part_a(tree_map):
    square_count = 0
    for y0, row0 in tree_map.rows():
        for x0, x1 in itertools.combinations(row0, 2):
            side_length = x1 - x0
            y1 = y0 + side_length
            if Vec2(x0, y1) in tree_map and Vec2(x1, y1) in tree_map:
                square_count += 1
    return square_count

def part_b(tree_map):
    square_count = 0
    for tree00 in tree_map.points():
        for tree10 in tree_map.points_right_and_below(tree00):
            side = Vec2.delta(tree00, tree10).rot_right()
            tree01 = tree00 + side
            tree11 = tree10 + side
            if tree01 in tree_map and tree11 in tree_map:
                square_count += 1
    return square_count

