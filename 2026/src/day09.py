# day09.py

from collections import deque
from src.common import Vec2, Matrix, GridConnections


def parse(input):
    return Matrix.from_lines(input)


def part_a(board_text):
    board = BoardSolver(board_text)
    board.solve()
    return board.evaluate_cost()

class BoardSolver:
    # This class keeps track of the connections between tiles on the board. A board is a square
    # grid, so the connections are the line segments connecting the adjacent grid points.
    # Each connection can take one of three states:
    #   * Connected: we know for sure that the traces should connect here. Represented by 'y'.
    #   * Disconnected: we know for sure that the traces should not connect here. Represented by
    #     'n'.
    #   * Unknown: we don't know whether the traces should connect here. Represented by '?'.

    def __init__(self, board_text):
        self.queue = deque([
            Vec2(0, 0),
            Vec2(0, board_text.size.y - 1),
            Vec2(board_text.size.x - 1, 0),
            Vec2(board_text.size.x - 1, board_text.size.y - 1),
        ])

        self.board = GridConnections.filled(board_text.size, '?', default='n')

        # For each tile, lists whether the tile connects to its north, east, south, and west,
        # respectively.
        tile_to_connections = {
            '#': ('n', 'n', 'n', 'n'),
            '|': ('y', 'n', 'y', 'n'),
            '-': ('n', 'y', 'n', 'y'),
            'F': ('n', 'y', 'y', 'n'),
            '7': ('n', 'n', 'y', 'y'),
            'L': ('y', 'y', 'n', 'n'),
            'J': ('y', 'n', 'n', 'y'),
        }
        # populate board
        for pos, tile in board_text.enumerated():
            if tile in tile_to_connections:
                self.add_connections(pos, tile_to_connections[tile])

    def solve(self):
        while len(self.queue) > 0:
            self.solve_step()

    def solve_step(self):
        pos = self.queue.popleft()
        connections = self.board[pos].all
        if '?' not in connections:
            return

        if connections.count('y') == 2:
            connections = [
                'y' if connection == 'y' else 'n'
                for connection in connections
            ]
        elif connections.count('n') == 2:
            connections = [
                'n' if connection == 'n' else 'y'
                for connection in connections
            ]

        self.add_connections(pos, connections)

    def add_connections(self, pos, new_connections):
        tile = self.board[pos]
        new_n, new_e, new_s, new_w = new_connections
        old_n, old_e, old_s, old_w = tile.all
        if new_n != old_n and pos.y > 0:
            tile.north = new_n
            self.queue.append(pos + Vec2.North)
        if new_e != old_e and pos.x < self.board.size.x - 1:
            tile.east = new_e
            self.queue.append(pos + Vec2.East)
        if new_s != old_s and pos.y < self.board.size.y - 1:
            tile.south = new_s
            self.queue.append(pos + Vec2.South)
        if new_w != old_w and pos.x > 0:
            tile.west = new_w
            self.queue.append(pos + Vec2.West)


    def evaluate_cost(self):
        connections_to_cost = {
            ('y', 'n', 'y', 'n'): 2,
            ('n', 'y', 'n', 'y'): 3,
            ('n', 'y', 'y', 'n'): 5,
            ('n', 'n', 'y', 'y'): 7,
            ('y', 'y', 'n', 'n'): 11,
            ('y', 'n', 'n', 'y'): 13,
        }

        total = 0
        for y in range(self.board.size.y):
            for x in range(self.board.size.x):
                connections = self.board[x, y].all
                total += connections_to_cost.get(connections, 0) * (x * 1000 + y + 1)
        return total

    def __str__(self):
        connections_to_pretty_tile = {
            ('?', '?', '?', '?'): ' ',
            ('n', 'n', 'n', 'n'): '#',
            ('y', 'n', 'y', 'n'): '\u2502',
            ('n', 'y', 'n', 'y'): '\u2500',
            ('n', 'y', 'y', 'n'): '\u250c',
            ('n', 'n', 'y', 'y'): '\u2510',
            ('y', 'y', 'n', 'n'): '\u2514',
            ('y', 'n', 'n', 'y'): '\u2518',
        }

        return "Board:\n" + "\n".join((
            "".join((
                connections_to_pretty_tile.get(self.board[x, y].all, '.')
                for x in range(self.board.size.x)
            ))
            for y in range(self.board.size.y)
        ))


def part_b(board_text):
    board = BoardSolverWithPaths(board_text)
    board.solve()
    return board.evaluate_cost()

class BoardSolverWithPaths(BoardSolver):
    # Like BoardSolver, but we also keep track of the paths defined by the traces, so that we can
    # avoid making loops.

    def __init__(self, board_text):
        # A dictionary that keeps track of all the paths that the traces form. Each key is the
        # position of one end of a path, and its value is the position of the other end. These
        # positions are grid points, rather than connections.
        self.paths = dict()

        # the change to .add_connections() will make this populate `self.paths'
        super().__init__(board_text)

    def solve_step(self):
        pos = self.queue.popleft()
        connections = list(self.board[pos].all)
        if '?' not in connections:
            return

        if pos in self.paths and len(self.paths) > 2:
            to_other_end = self.paths[pos] - pos
            if to_other_end in Vec2.directions:
                connections[Vec2.directions.index(to_other_end)] = 'n'

        if connections.count('y') == 2:
            connections = [
                'y' if connection == 'y' else 'n'
                for connection in connections
            ]
        elif connections.count('n') == 2:
            connections = [
                'n' if connection == 'n' else 'y'
                for connection in connections
            ]

        self.add_connections(pos, connections)

    def add_connections(self, pos, new_connections):
        old_connections = self.board[pos].all
        for new_value, old_value, direction in zip(
            new_connections,
            old_connections,
            Vec2.directions,
        ):
            if old_value != 'y' and new_value == 'y':
                self.add_path(pos, pos + direction)

        super().add_connections(pos, new_connections)

    def add_path(self, start_pos, end_pos):
        "Register a path in `self.paths', concatenating it with other paths if necessary."

        if start_pos in self.paths:
            new_start_pos = self.paths[start_pos]
            self.queue.append(new_start_pos)
            del self.paths[start_pos]
            del self.paths[new_start_pos]
            start_pos = new_start_pos
            modified_paths = True

        if end_pos in self.paths:
            new_end_pos = self.paths[end_pos]
            self.queue.append(new_end_pos)
            del self.paths[end_pos]
            del self.paths[new_end_pos]
            end_pos = new_end_pos
            modified_paths = True

        self.paths[start_pos] = end_pos
        self.paths[end_pos] = start_pos

