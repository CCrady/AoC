# common.py
# Utilities for AoC solutions

from collections import namedtuple, defaultdict
import itertools


def map_each(funcs, iterable):
    for item in iterable:
        for func in funcs:
            yield func(item)

def flat_map(func, iterable):
    return itertools.chain.from_iterable(map(func, iterable))


class Vec2(namedtuple('Vec2', ['x', 'y'])):
    __slots__ = ()

    @staticmethod
    def delta(start, end):
        return end - start

    def __neg__(self):
        return Vec2(-self.x, -self.y)
    def __add__(self, other):
        return Vec2(self.x + other.x, self.y + other.y)
    def __sub__(self, other):
        return Vec2(self.x - other.x, self.y - other.y)
    def __mul__(self, factor):
        return Vec2(self.x * factor, self.y * factor)
    def __truediv__(self, factor):
        return Vec2(self.x / factor, self.y / factor)
    def __floordiv__(self, factor):
        return Vec2(self.x // factor, self.y // factor)
    def __round__(self, ndigits=None):
        return Vec2(round(self.x, ndigits), round(self.y, ndigits))

    def rot_right(self):
        return Vec2(-self.y, self.x)
    def rot_left(self):
        return Vec2(self.y, -self.x)
    def transpose(self):
        return Vec2(self.y, self.x)
    def flip_x(self):
        return Vec2(-self.x, self.y)
    def flip_y(self):
        return Vec2(self.x, -self.y)

Vec2.Zero = Vec2(0, 0)


class SparsePointGrid:
    def __init__(self, input, marker="#"):
        backing = defaultdict(list)
        for y, line in enumerate(input):
            for x, character in enumerate(line):
                if character == marker:
                    backing[y].append(x)
        self._backing = backing

    def __contains__(self, point):
        return point.y in self._backing and point.x in self._backing[point.y]

    def rows(self):
        return self._backing.items()
    def points(self):
        for y, row in self.rows():
            for x in row:
                yield Vec2(x, y)

    def points_right_and_below(self, origin):
        ys = itertools.dropwhile(lambda y: y < origin.y, self._backing)
        for y in ys:
            row = self._backing[y]
            xs = itertools.dropwhile(lambda x: x <= origin.x, row)
            for x in xs:
                yield Vec2(x, y)

