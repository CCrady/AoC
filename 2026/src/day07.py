# day07.py
#
# This problem asks us to find integer vectors which are defined in terms of other integer vectors.
# Part A is fairly straightforward, but part B requires us to treat the definitions as a set of
# constraints that we're solving. We can model each definition as a linear equation as follows:
#
#   A is at 10,15        => A = <+10, +15>
#   B is +18,-40 from A  => B = A + <+18, -40> => B - A = <+18, -40>
#   C is between A and B => C = (A + B) / 2    => 2C - A - B = <0, 0>
#
# Taking all the definitions together, the input forms a system of linear equations over integer
# vectors. Once we have the definitions in the form on the right, we can plug them into a linear
# equation solver.

from src.common import Vec2
import src.linearsolver as linearsolver
from collections import namedtuple
import functools
import re

def parse(input):
    instructions = []
    for line in input:
        name, details = line.split(" is ")
        details = parse_detail_string(details)
        instructions.append((name, details))
    return instructions

def parse_detail_string(details):
    details = details.rstrip("\n")
    if found := re.fullmatch(r'at (\d+),(\d+)', details):
        x_coord = int(found[1])
        y_coord = int(found[2])
        return Location.At(Vec2(x_coord, y_coord))
    elif found := re.fullmatch(r'([+-]?\d+),([+-]?\d+) from ([A-Z]+)', details):
        x_coord = int(found[1])
        y_coord = int(found[2])
        name = found[3]
        return Location.Offset(name, Vec2(x_coord, y_coord))
    elif found := re.fullmatch(r'between ([A-Z]+) and ([A-Z]+)', details):
        name0 = found[1]
        name1 = found[2]
        return Location.Between(name0, name1)

class Location:
    At = namedtuple('At', ['vec'])
    Offset = namedtuple('Offset', ['name', 'delta'])
    Between = namedtuple('Between', ['name0', 'name1'])


def part_a(instructions):
    dependencies = dict(instructions)

    @functools.lru_cache
    def find_location(name):
        match dependencies[name]:
            case Location.At(vec):
                return vec
            case Location.Offset(name0, delta):
                return delta + find_location(name0)
            case Location.Between(name0, name1):
                return (find_location(name0) + find_location(name1)) // 2

    return find_location("SHOVEL")


def part_b(instructions):
    equations = list(map(instruction_to_equation, instructions))
    solutions = linearsolver.solve(equations)
    return round(solutions["X"])

def instruction_to_equation(instruction):
    name, details = instruction
    match details:
        case Location.At(vec):
            return {name: 1}, vec
        case Location.Offset(name0, delta):
            return {name: 1, name0: -1}, delta
        case Location.Between(name0, name1):
            return {name: 2, name0: -1, name1: -1}, Vec2.Zero

