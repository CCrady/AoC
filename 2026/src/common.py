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


class SliceableQueue:
    def __init__(self, items):
        self._poppable = []
        self._pushable = list(items)

    def __len__(self):
        return len(self._poppable) + len(self._pushable)

    def __repr__(self):
        return f"SliceableQueue(poppable: {self._poppable}, pushable: {self._pushable})"

    def extend(self, items):
        self._pushable.extend(items)

    def popleft(self):
        if len(self._poppable) == 0:
            self._poppable, self._pushable = self._pushable, self._poppable
            self._poppable.reverse()
        return self._poppable.pop()

    def slice(self, start, stop=None):
        if start < 0:
            start += len(self)
        if stop is None:
            stop = len(self)
        if stop < 0:
            stop += len(self)

        relative_start = start - len(self._poppable)
        relative_stop  = stop  - len(self._poppable)

        poppable_start = max(0, -relative_stop)
        poppable_stop = max(0, -relative_start)
        poppable_slice = self._poppable[poppable_start:poppable_stop]
        poppable_slice.reverse()

        pushable_start = max(0, relative_start)
        pushable_stop = max(0, relative_stop)
        pushable_slice = self._pushable[pushable_start:pushable_stop]

        if len(poppable_slice) == 0:
            return pushable_slice
        elif len(pushable_slice) == 0:
            return poppable_slice
        else:
            poppable_slice.extend(pushable_slice)
            return poppable_slice

    def slice_reverse(self, start, stop=None):
        if start < 0:
            start += len(self)
        if stop is None:
            stop = -1
        if stop < -1:
            stop += len(self)

        result = self.slice(stop + 1, start + 1)
        result.reverse()
        return result

