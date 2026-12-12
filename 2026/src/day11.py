# day11.py

from src.common import flat_map
import re
from collections import namedtuple, deque
import operator


def parse(input):
    commands = []

    for line in input:
        line = line.removeprefix("acc = ").rstrip()
        instruction = parse_instruction(line)
        condition = parse_condition(line)
        commands.append((instruction, condition))

    return commands

def parse_instruction(line):
    if found := re.search(r"acc \+ ([+-]?\d+)", line):
        constant = int(found[1])
        return Instruction('+', constant)

    if found := re.search(r"([+-]?\d+) - acc", line):
        constant = int(found[1])
        return Instruction('-', constant)

    raise ValueError(f"Ill-formed line: {line}")

Instruction = namedtuple('Instruction', ['operation', 'constant'])

def parse_condition(line):
    found = re.search(r"if acc ([><]) ([+-]?\d+)", line)
    if not found:
        return None

    comparison = found[1]
    constant = int(found[2])
    return Condition(comparison, constant)

Condition = namedtuple('Condition', ['comparison', 'constant'])


def part_a(commands):
    acc = 2026
    for command in commands:
        acc = interpret(command, acc)
    return acc

def interpret(command, acc):
    instruction, condition = command

    match condition:
        case Condition('>', constant) if acc <= constant:
            return acc
        case Condition('<', constant) if acc >= constant:
            return acc

    match instruction:
        case Instruction('+', constant):
            return acc + constant
        case Instruction('-', constant):
            return constant - acc


def part_b(commands):
    possible_accs = IntervalSet([Interval.singleton(2026)])
    for command in reversed(commands):
        possible_accs = reverse_interpret(command, possible_accs)
    return len(possible_accs)

def reverse_interpret(command, accs):
    instruction, condition = command

    reversed_accs = accs.copy()

    match instruction:
        case Instruction('+', constant):
            reversed_accs.add(-constant)
        case Instruction('-', constant):
            reversed_accs.negate()
            reversed_accs.add(constant)

    match condition:
        case Condition('>', constant):
            accs.filter_less_than(constant + 1)
            reversed_accs.filter_greater_or_equal(constant + 1)
            reversed_accs = IntervalSet.merge(accs, reversed_accs)
        case Condition('<', constant):
            accs.filter_greater_or_equal(constant)
            reversed_accs.filter_less_than(constant)
            reversed_accs = IntervalSet.merge(accs, reversed_accs)

    return reversed_accs

class IntervalSet:
    # Invariant: `self.intervals' must always be a sorted list of disjoint intervals.
    # This invariant must hold at method boundaries, but may be broken while a method is running.

    def __init__(self, intervals):
        self.intervals = intervals
    def copy(self):
        return IntervalSet(self.intervals.copy())

    def __len__(self):
        return sum(map(len, self.intervals))

    def add(self, amount):
        for i in range(len(self.intervals)):
            self.intervals[i] += amount
    def negate(self):
        self.intervals.reverse()
        for i in range(len(self.intervals)):
            self.intervals[i] = -self.intervals[i]

    def filter_greater_or_equal(self, cutoff):
        start_index = 0
        while (
            start_index < len(self.intervals) and
            self.intervals[start_index].end <= cutoff
        ):
            start_index += 1

        self.intervals = self.intervals[start_index:]

        if len(self.intervals) > 0:
            self.intervals[0] = Interval(
                max(self.intervals[0].start, cutoff),
                self.intervals[0].end,
            )

    def filter_less_than(self, cutoff):
        end_index = 0
        while (
            end_index < len(self.intervals) and
            self.intervals[end_index].start < cutoff
        ):
            end_index += 1

        self.intervals = self.intervals[:end_index]

        if len(self.intervals) > 0:
            self.intervals[-1] = Interval(
                self.intervals[-1].start,
                min(self.intervals[-1].end, cutoff),
            )

    @staticmethod
    def merge(lhs, rhs):
        if len(lhs.intervals) == 0:
            return rhs.copy()
        if len(rhs.intervals) == 0:
            return lhs.copy()

        lhs = deque(lhs.intervals)
        rhs = deque(rhs.intervals)
        def pop_min():
            if lhs[0] < rhs[0]:
                return lhs.popleft()
            else:
                return rhs.popleft()

        intervals = [pop_min()]

        def append(new_interval):
            if intervals[-1].end < new_interval.start:
                intervals.append(new_interval)
            else:
                old_interval = intervals.pop()
                merged_interval = Interval(
                    old_interval.start,
                    max(old_interval.end, new_interval.end),
                )
                intervals.append(merged_interval)

        while len(lhs) > 0 and len(rhs) > 0:
            append(pop_min())

        remaining_intervals = lhs if len(lhs) > 0 else rhs
        while len(remaining_intervals) > 0:
            append(remaining_intervals.popleft())

        return IntervalSet(intervals)

class Interval(namedtuple('Interval', ['start', 'end'])):
    "The integer interval from `start' to `end', inclusive of `start' and exclusive of `end'."

    __slots__ = ()

    @staticmethod
    def singleton(value):
        return Interval(value, value + 1)

    def __len__(self):
        return self.end - self.start

    def __contains__(self, item):
        return item >= self.start and item < self.end

    def __add__(self, rhs):
        return Interval(self.start + rhs, self.end + rhs)
    def __neg__(self):
        return Interval(1 - self.end, 1 - self.start)

