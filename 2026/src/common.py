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

def shortest_num_steps(start, end, neighbors_func):
    num_steps = 0
    frontier = {start}
    visited = set(frontier)

    while end not in frontier:
        num_steps += 1
        frontier = {
            neighbor_state
            for frontier_state in frontier
            for neighbor_state in neighbors_func(frontier_state)
            if neighbor_state not in visited
        }
        visited |= frontier

    return num_steps


class Vec2(namedtuple('Vec2', ['x', 'y'])):
    __slots__ = ()

    @staticmethod
    def coerce(value):
        if isinstance(value, Vec2):
            return value
        x, y = value
        return Vec2(x, y)

    @staticmethod
    def delta(start, end):
        return end - start

    @staticmethod
    def range(*args):
        start = Vec2.Zero
        stop = None
        step = Vec2(1, 1)
        if len(args) == 1:
            stop, = args
        elif len(args) == 2:
            start, stop = args
        elif len(args) == 3:
            start, stop, step = args
        else:
            raise TypeError(f"Vec2.range() called with incorrect number of arguments ({len(args)})")

        for y in range(start.y, stop.y, step.y):
            for x in range(start.x, stop.x, step.x):
                yield Vec2(x, y)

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
        self.size = Vec2(len(self._grid[0]), len(self._grid))
    def copy(self):
        return Matrix([list(row) for row in self._grid])
    @staticmethod
    def from_lines(lines):
        grid = [list(line.rstrip("\n")) for line in lines]
        return Matrix(grid)
    @staticmethod
    def filled(size, value):
        size = Vec2.coerce(size)
        return Matrix([[value] * size.x for _ in range(size.y)])

    def __repr__(self):
        return "Matrix:\n" + "\n".join(["".join([str(item) for item in row]) for row in self._grid])

    def in_bounds(self, index):
        return index.x >= 0 and index.x < self.size.x and index.y >= 0 and index.y < self.size.y

    def __getitem__(self, pos):
        pos = Vec2.coerce(pos)
        if not self.in_bounds(pos):
            raise IndexError(
                f"Tried to index a matrix of size {self.size} with index ({pos.x},{pos.y})"
            )
        return self._grid[pos.y][pos.x]

    def __setitem__(self, pos, value):
        pos = Vec2.coerce(pos)
        if not self.in_bounds(pos):
            raise IndexError(
                f"Tried to index a matrix of size {self.size} with index ({pos.x},{pos.y})"
            )
        self._grid[pos.y][pos.x] = value

    def get(self, pos, default=None):
        pos = Vec2.coerce(pos)
        if not self.in_bounds(pos):
            return default
        return self._grid[pos.y][pos.x]

    def slice(self, start, stop):
        start = Vec2.coerce(start)
        stop  = Vec2.coerce(stop)
        return Matrix([
            row[start.x:stop.x]
            for row in self._grid[start.y:stop.y]
        ])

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

class GridConnections:
    """
    Container which stores an item for each connection between adjacent points on a grid. This can
    be used to represent e.g. a maze on a square grid, where each square has a connection or a wall
    between it and each of its neighbors.

    Because the items are associated with connections rather than grid points, they don't have grid
    coordinates per se. So in order to access them, index into the GridConnections object by grid
    point coordinates, then access a direction relative to that grid point. You can use the
    properties to both get and set.

        grid_connections is the following grid:
            *-*-*-*-*
            | | | | |
            *-*-*-*-*
            | | | | |
            *-*-*-*-*

        grid_connections.size is Vec2(5, 3)

        grid_connections[3, 1] is this position:
            *-*-*-*-*
            | | | | |
            *-*-*-X-*
            | | | | |
            *-*-*-*-*

        grid_connections[3, 1].north is this connection:
            *-*-*-*-*
            | | | X |
            *-*-*-*-*
            | | | | |
            *-*-*-*-*

        grid_connections[3, 1].all is the tuple (1, 2, 3, 4), where each number is a connection:
            *-*-*-*-*
            | | | 1 |
            *-*-*4*2*
            | | | 3 |
            *-*-*-*-*
    """

    def __init__(self, horz_connections, vert_connections, default=None):
        self._horz_connections = horz_connections
        self._vert_connections = vert_connections
        self.size = horz_connections.size + Vec2(1, 0)
        self.default = default
        if vert_connections.size + Vec2(0, 1) != self.size:
            raise ValueError("horizontal and vertical connection matrices are of incompatible size")
    def copy(self):
        return GridConnections(self._horz_connections.copy(), self._vert_connections.copy())
    @staticmethod
    def filled(size, value, default=None):
        horz_connections = Matrix.filled(size - Vec2(1, 0), value)
        vert_connections = Matrix.filled(size - Vec2(0, 1), value)
        return GridConnections(horz_connections, vert_connections, default)

    def __getitem__(self, pos):
        return IndexReference(self, Vec2.coerce(pos))

class IndexReference(namedtuple('IndexReference', ['grid', 'pos'])):
    @property
    def north(self):
        index = self.pos - Vec2(0, 1)
        matrix = self.grid._vert_connections
        return matrix.get(index, self.grid.default)
    @property
    def east(self):
        index = self.pos
        matrix = self.grid._horz_connections
        return matrix.get(index, self.grid.default)
    @property
    def south(self):
        index = self.pos
        matrix = self.grid._vert_connections
        return matrix.get(index, self.grid.default)
    @property
    def west(self):
        index = self.pos - Vec2(1, 0)
        matrix = self.grid._horz_connections
        return matrix.get(index, self.grid.default)
    @property
    def all(self):
        return (self.north, self.east, self.south, self.west)

    @north.setter
    def north(self, value):
        index = self.pos - Vec2(0, 1)
        matrix = self.grid._vert_connections
        matrix[index] = value
    @east.setter
    def east(self, value):
        index = self.pos
        matrix = self.grid._horz_connections
        matrix[index] = value
    @south.setter
    def south(self, value):
        index = self.pos
        matrix = self.grid._vert_connections
        matrix[index] = value
    @west.setter
    def west(self, value):
        index = self.pos - Vec2(1, 0)
        matrix = self.grid._horz_connections
        matrix[index] = value
    @all.setter
    def all(self, values):
        self.north, self.east, self.south, self.west = values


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

