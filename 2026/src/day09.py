# day09.py

from src.common import Vec2, Matrix, PoppingQueue


def parse(input):
    return Matrix.from_lines(input)


def part_a(board_text):
    board = BoardConnections(board_text)

    queue = PoppingQueue(board_text.indices('.'))
    for pos in queue:
        if board.is_solved_at(pos):
            continue

        old_connections = board.get_connections(pos)
        new_connections = tiles_must_have_two_connections(old_connections)

        if new_connections != old_connections:
            board.add_connections(pos, new_connections)
            for direction, old_connection in zip(Vec2.directions, old_connections):
                if old_connection == '?':
                    queue.append(pos + direction)

    return board.evaluate_cost()

def tiles_must_have_two_connections(old_connections):
    if old_connections.count('y') == 2:
        return old_connections.replace('?', 'n')
    elif old_connections.count('n') == 2:
        return old_connections.replace('?', 'y')
    else:
        return old_connections

class BoardConnections:
    # This class keeps track of the connections between tiles on the board. A board is a square
    # grid, so the connections are the line segments connecting the adjacent grid points.
    # Each connection can take one of three states:
    #   * Connected: we know for sure that the traces should connect here. Represented by 'y'.
    #   * Disconnected: we know for sure that the traces should not connect here. Represented by
    #     'n'.
    #   * Unknown: we don't know whether the traces should connect here. Represented by '?'.

    def __init__(self, board_text):
        self.size = board_text.size
        # Whether the tile is horizontally connected to the tile to its right.
        self.horz_connections = Matrix.filled(self.size - Vec2(1, 0), '?')
        # Whether the tile is vertically connected to the tile beneath it.
        self.vert_connections = Matrix.filled(self.size - Vec2(0, 1), '?')

        # For each tile, lists whether the tile connects to its north, east, south, and west,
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
        for pos, tile in board_text.enumerated():
            self.add_connections(pos, tile_to_connections[tile])

    def get_connections(self, pos):
        "Get the connections of the tile at the position, in north-east-south-west order."
        return (
            self.vert_connections.get(pos + Vec2.North, 'n') +
            self.horz_connections.get(pos,              'n') +
            self.vert_connections.get(pos,              'n') +
            self.horz_connections.get(pos + Vec2.West,  'n')
        )

    def add_connections(self, pos, new_connections):
        new_n, new_e, new_s, new_w = new_connections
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

    def __str__(self):
        connections_to_pretty_tile = {
            '????': ' ',
            'nnnn': '#',
            'ynyn': '\u2502',
            'nyny': '\u2500',
            'nyyn': '\u250c',
            'nnyy': '\u2510',
            'yynn': '\u2514',
            'ynny': '\u2518',
        }

        return "Board:\n" + "\n".join((
            "".join((
                connections_to_pretty_tile.get(self.get_connections(Vec2(x, y)), '.')
                for x in range(self.size.x)
            ))
            for y in range(self.size.y)
        ))


# TODO: This doesn't work; It's not solving the whole board in the real input, and it makes wrong
#       deductions for the smaller example problem. paths_must_form_one_big_loop() is likely bugged.
#       We also need to consider that when we connect two paths together into a longer one, it may
#       cause the ends of the new path to be solvable.
def part_b(board_text):
    board = BoardConnectionsWithPaths(board_text)

    queue = PoppingQueue(board_text.indices('.'))
    for pos in queue:
        if board.is_solved_at(pos):
            continue

        old_connections = board.get_connections(pos)
        new_connections = paths_must_form_one_big_loop(board, pos, old_connections)
        new_connections = tiles_must_have_two_connections(new_connections)

        if new_connections != old_connections:
            board.add_connections(pos, new_connections)
            for direction, old_connection in zip(Vec2.directions, old_connections):
                if old_connection == '?':
                    queue.append(pos + direction)

    # TEST
    print(board.num_unknown_connections)
    print(board)

    return board.evaluate_cost()

def paths_must_form_one_big_loop(board, pos, old_connections):
    if pos not in board.paths:
        return old_connections
    to_other_end = board.paths[pos] - pos
    if to_other_end not in Vec2.directions:
        return old_connections
    if board.num_unknown_connections == 1:
        return old_connections

    new_connections = list(old_connections)
    new_connections[Vec2.directions.index(to_other_end)] = 'n'
    return "".join(new_connections)

class BoardConnectionsWithPaths(BoardConnections):
    # Like BoardConnections, but we also keep track of the paths defined by the traces, so that we
    # can avoid making loops.

    def __init__(self, board):
        # A dictionary that keeps track of all the paths that the traces form. Each key is the
        # position of one end of a path, and its value is the position of the other end. These
        # positions are grid points, rather than connections.
        self.paths = dict()

        num_horz_connections = (board.size.x - 1) * board.size.y
        num_vert_connections = board.size.x * (board.size.y - 1)
        self.num_unknown_connections = num_horz_connections + num_vert_connections

        # the change to .add_connections() will make this populate `self.paths'
        super().__init__(board)

    def add_connections(self, pos, new_connections):
        old_connections = self.get_connections(pos)
        for new_value, old_value, direction in zip(
            new_connections,
            old_connections,
            Vec2.directions,
        ):
            if old_value != 'y' and new_value == 'y':
                self.add_path(pos, pos + direction)
            if old_value == '?' and new_value != '?':
                self.num_unknown_connections -= 1

        super().add_connections(pos, new_connections)

    def add_path(self, start_pos, end_pos):
        "Register a path in `self.paths', concatenating it with other paths if necessary."

        if start_pos in self.paths:
            new_start_pos = self.paths[start_pos]
            del self.paths[start_pos]
            del self.paths[new_start_pos]
            start_pos = new_start_pos

        if end_pos in self.paths:
            new_end_pos = self.paths[end_pos]
            del self.paths[end_pos]
            del self.paths[new_end_pos]
            end_pos = new_end_pos

        self.paths[start_pos] = end_pos
        self.paths[end_pos] = start_pos

