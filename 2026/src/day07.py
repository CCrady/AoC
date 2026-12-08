# day07.py

from src.common import Vec2
import src.linearsolver as linearsolver
from collections import namedtuple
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
    return CachePartA(dependencies)["SHOVEL"]

class CachePartA:
    def __init__(self, dependencies):
        self._dependencies = dependencies
        self._cache = dict()

    def __getitem__(self, name):
        if name in self._cache:
            return self._cache[name]

        result = None
        match self._dependencies[name]:
            case Location.At(vec):
                result = vec
            case Location.Offset(name0, delta):
                result = delta + self[name0]
            case Location.Between(name0, name1):
                result = (self[name0] + self[name1]) // 2
        self._cache[name] = result
        return result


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

