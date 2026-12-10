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

        old_connections = board_connections.get_connections(pos)
        found_new_connection = False
        if old_connections.count('y') == 2:
            new_connections = old_connections.replace('?', 'n')
            board_connections.add_connections(pos, new_connections)
            found_new_connection = True
        elif old_connections.count('n') == 2:
            new_connections = old_connections.replace('?', 'y')
            board_connections.add_connections(pos, new_connections)
            found_new_connection = True

        if found_new_connection:
            for direction, old_connection in zip(Vec2.directions, old_connections):
                if old_connection == '?':
                    queue.append(pos + direction)

    return board_connections.evaluate_cost()


class BoardConnections:
    # This class keeps track of the connections between tiles on the board. A board is a square
    # grid, so the connections are the line segments connecting the adjacent grid points.
    # Each connection can take one of three states:
    #   * Connected: we know for sure that the traces should connect here. Represented by 'y'.
    #   * Disconnected: we know for sure that the traces should not connect here. Represented by
    #     'n'.
    #   * Unknown: we don't know whether the traces should connect here. Represented by '?'.

    def __init__(self, board):
        self.size = board.size
        # Whether the tile is horizontally connected to the tile to its right.
        self.horz_connections = Matrix.filled(self.size - Vec2(1, 0), '?')
        # Whether the tile is vertically connected to the tile beneath it.
        self.vert_connections = Matrix.filled(self.size - Vec2(0, 1), '?')

        # For each tile, list whether the tile connects to its north, east, south, and west,
        # respectively.
        tile_to_connections = {
            '#': 'nnnn',
            '.': '????',
            '|': 'ynyn',
            '-': 'nyny',
            'F': 'nyyn',
            '7': 'nnyy',
            'L': 'yynn',
            'J': 'ynny',
        }
        # populate horz_connections and vert_connections
        for pos, tile in board.enumerated():
            self.add_connections(pos, tile_to_connections[tile])

    def get_connections(self, pos):
        "Get the connections of the tile at the position, in north-east-south-west order."
        return (
            self.vert_connections.get(pos + Vec2.North, 'n') +
            self.horz_connections.get(pos,              'n') +
            self.vert_connections.get(pos,              'n') +
            self.horz_connections.get(pos + Vec2.West,  'n')
        )

    def add_connections(self, pos, connections):
        new_n, new_e, new_s, new_w = connections
        old_n, old_e, old_s, old_w = self.get_connections(pos)
        for  new_value, old_value, connection_pos,   connections_matrix in (
            (new_n,     old_n,     pos + Vec2.North, self.vert_connections),
            (new_e,     old_e,     pos,              self.horz_connections),
            (new_s,     old_s,     pos,              self.vert_connections),
            (new_w,     old_w,     pos + Vec2.West,  self.horz_connections),
        ):
            if new_value == '?':
                continue
            if old_value != '?' and new_value != old_value:
                raise ValueError("attempted to overwrite a known connection")
            if not connections_matrix.in_bounds(connection_pos):
                continue
            connections_matrix[connection_pos] = new_value

    def is_solved_at(self, pos):
        "Whether we've deduced the shape of the trace at the given position."
        return '?' not in self.get_connections(pos)

    def evaluate_cost(self):
        connections_to_cost = {
            'ynyn': 2,
            'nyny': 3,
            'nyyn': 5,
            'nnyy': 7,
            'yynn': 11,
            'ynny': 13,
        }

        total = 0
        for y in range(self.size.y):
            for x in range(self.size.x):
                connections = self.get_connections(Vec2(x, y))
                total += connections_to_cost.get(connections, 0) * (x * 1000 + y + 1)
        return total

