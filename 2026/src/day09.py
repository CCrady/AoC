# day09.py

from src.common import Vec2, Matrix, PoppingQueue


def parse(input):
    return Matrix.from_lines(input)


def part_a(board):
    board_connections = BoardConnections(board)

    queue = PoppingQueue(board.indices('.'))
    for pos in queue:
        if board_connections.is_solved_at(pos):
            continue

        connections = board_connections.get_connections(pos)
        found_new_connections = False
        if connections.count(True) == 2:
            board_connections.set_connections(pos, *(
                connection is True
                for connection in connections
            ))
            found_new_connections = True
        elif connections.count(False) == 2:
            board_connections.set_connections(pos, *(
                connection is not False
                for connection in connections
            ))
            found_new_connections = True

        if found_new_connections:
            queue.extend((
                pos + direction
                for direction, old_connection in zip(Vec2.directions, connections)
                if old_connection is None
            ))

    return board_connections.evaluate_cost()


class BoardConnections:
    def __init__(self, board):
        self.size = board.size
        # Whether the tile is horizontally connected to the tile to its right. `None' means that we
        # don't know.
        self.horz_connections = Matrix.filled(self.size - Vec2(1, 0), None)
        # Whether the tile is vertically connected to the tile beneath it. `None' means that we
        # don't know.
        self.vert_connections = Matrix.filled(self.size - Vec2(0, 1), None)

        # For each tile, list whether the tile connects to its north, east, south, and west,
        # respectively. `None' indicates that it's unspecified.
        tile_to_connections = {
            '#': (False, False, False, False),
            '.': (None,  None,  None,  None ),
            '|': (True,  False, True,  False),
            '-': (False, True,  False, True ),
            'F': (False, True,  True,  False),
            '7': (False, False, True,  True ),
            'L': (True,  True,  False, False),
            'J': (True,  False, False, True ),
        }
        # populate horz_connections and vert_connections
        for pos, tile in board.enumerated():
            self.set_connections(pos, *tile_to_connections[tile])

    def get_connections(self, pos):
        "Get the connections of the tile at the position, in north-east-south-west order."
        return (
            self.vert_connections.get(pos + Vec2.North, False),
            self.horz_connections.get(pos,              False),
            self.vert_connections.get(pos,              False),
            self.horz_connections.get(pos + Vec2.West,  False),
        )

    def set_connections(self, pos, n=None, e=None, s=None, w=None):
        if n is not None:
            if self.vert_connections.in_bounds(pos + Vec2.North):
                self.vert_connections[pos + Vec2.North] = n
            else:
                assert(n is False)
        if e is not None:
            if self.horz_connections.in_bounds(pos):
                self.horz_connections[pos] = e
            else:
                assert(e is False)
        if s is not None:
            if self.vert_connections.in_bounds(pos):
                self.vert_connections[pos] = s
            else:
                assert(s is False)
        if w is not None:
            if self.horz_connections.in_bounds(pos + Vec2.West):
                self.horz_connections[pos + Vec2.West] = w
            else:
                assert(w is False)

    def is_solved_at(self, pos):
        "Whether we can deduce the shape of the trace at the given position."
        return all([
            connection is not None
            for connection in self.get_connections(pos)
        ])

    def evaluate_cost(self):
        connections_to_cost = {
            (True,  False, True,  False): 2,
            (False, True,  False, True ): 3,
            (False, True,  True,  False): 5,
            (False, False, True,  True ): 7,
            (True,  True,  False, False): 11,
            (True,  False, False, True ): 13,
        }

        total = 0
        for y in range(self.size.y):
            for x in range(self.size.x):
                connections = self.get_connections(Vec2(x, y))
                total += connections_to_cost.get(connections, 0) * (x * 1000 + y + 1)
        return total

