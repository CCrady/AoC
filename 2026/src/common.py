# common.py
# Utilities for AoC solutions

from collections import namedtuple, defaultdict, deque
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

Vec2.Zero  = Vec2(0, 0)
Vec2.North = Vec2(0, -1)
Vec2.East  = Vec2(1, 0)
Vec2.South = Vec2(0, 1)
Vec2.West  = Vec2(-1, 0)
Vec2.directions = (Vec2.North, Vec2.East, Vec2.South, Vec2.West)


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

class Matrix:
    def __init__(self, grid):
        self._grid = grid
        self.size = Vec2(len(grid[0]), len(grid))
    def copy(self):
        return Matrix([list(row) for row in self._grid])
    @staticmethod
    def from_lines(lines):
        grid = [list(line.rstrip("\n")) for line in lines]
        return Matrix(grid)
    @staticmethod
    def filled(size, value):
        size = Matrix.coerce_index(size)
        return Matrix([[value] * size.x for _ in range(size.y)])

    def __repr__(self):
        return "Matrix:\n" + "\n".join(["".join([str(item) for item in row]) for row in self._grid])

    def in_bounds(self, index):
        return index.x >= 0 and index.x < self.size.x and index.y >= 0 and index.y < self.size.y

    def __getitem__(self, pos):
        pos = Matrix.coerce_index(pos)
        if not self.in_bounds(pos):
            raise IndexError(
                f"Tried to index a matrix of size {self.size} with index ({pos.x},{pos.y})"
            )
        return self._grid[pos.y][pos.x]

    def __setitem__(self, pos, value):
        pos = Matrix.coerce_index(pos)
        if not self.in_bounds(pos):
            raise IndexError(
                f"Tried to index a matrix of size {self.size} with index ({pos.x},{pos.y})"
            )
        self._grid[pos.y][pos.x] = value

    def get(self, pos, default=None):
        pos = Matrix.coerce_index(pos)
        if not self.in_bounds(pos):
            return default
        return self._grid[pos.y][pos.x]

    @staticmethod
    def coerce_index(index):
        if not isinstance(index, Vec2):
            x, y = index
            index = Vec2(x, y)
        if not isinstance(index.x, int) or not isinstance(index.y, int):
            raise TypeError(
                f"Tried to index a matrix with non-integer vector ({index.x},{index.y})"
            )
        return index

    def indices(self, value):
        for y, row in enumerate(self._grid):
            for x, curr_value in enumerate(row):
                if curr_value == value:
                    yield Vec2(x, y)

    def map(self, func):
        return Matrix([[func(item) for item in row] for row in self._grid])

    def enumerated(self):
        for y, row in enumerate(self._grid):
            for x, item in enumerate(row):
                yield Vec2(x, y), item


class PoppingQueue:
    """
    A queue which will pop its items one at a time when you iterate over it.
    """

    def __init__(self, items):
        self._deque = deque(items)

    def __len__(self):
        return len(self._deque)

    def __repr__(self):
        return f"PoppingQueue(items={list(self._deque)})"

    def append(self, item):
        self._deque.append(item)
    def extend(self, items):
        self._deque.extend(items)

    def __iter__(self):
        return self
    def __next__(self):
        if len(self._deque) == 0:
            raise StopIteration
        return self._deque.popleft()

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

