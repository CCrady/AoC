# day09.py

from src.common import Vec2, Matrix, PoppingQueue


def parse(input):
    return Matrix.from_lines(input)


def part_a(board):
    board = board.copy()
    queue = PoppingQueue(board.indices('.'))
    for pos in queue:
        if board.get(pos) != '.':
            continue
        if found_character := try_fill(board, pos):
            board[pos] = found_character
            queue.extend([pos + direction for direction in Vec2.directions])
    return evaluate_cost(board)

def try_fill(board, pos):
    def connections(character_to_connections):
        for direction in Vec2.directions:
            adjacent_character = board.get(pos + direction, '#')
            if -direction in character_to_connections.get(adjacent_character, ()):
                yield direction

    connections_with_connectors = tuple(connections(connectors))
    assert(len(connections_with_connectors) <= 2)
    if len(connections_with_connectors) == 2:
        return get_key(connectors, connections_with_connectors)

    connections_with_blockers = tuple(connections(blockers))
    assert(len(connections_with_blockers) <= 2)
    if len(connections_with_blockers) == 2:
        return get_key(blockers, connections_with_blockers)

connectors = {
    '#': (),
    '.': (),
    '|': (Vec2.North, Vec2.South),
    '-': (Vec2.East,  Vec2.West ),
    'F': (Vec2.East,  Vec2.South),
    '7': (Vec2.South, Vec2.West ),
    'L': (Vec2.North, Vec2.East ),
    'J': (Vec2.North, Vec2.West ),
}
blockers = {
    '#': (Vec2.North, Vec2.East, Vec2.South, Vec2.West),
    '.': (),
    '|': (Vec2.East,  Vec2.West ),
    '-': (Vec2.North, Vec2.South),
    'F': (Vec2.North, Vec2.West ),
    '7': (Vec2.North, Vec2.East ),
    'L': (Vec2.South, Vec2.West ),
    'J': (Vec2.East,  Vec2.South),
}

def get_key(dictionary, target_value):
    for key, value in dictionary.items():
        if value == target_value:
            return key

def evaluate_cost(board):
    total = 0
    for y in range(board.size.y):
        for x in range(board.size.x):
            total += costs[board[x,y]] * (x * 1000 + y + 1)
    return total

costs = {
    '#': 0,
    '.': 0,
    '|': 2,
    '-': 3,
    'F': 5,
    '7': 7,
    'L': 11,
    'J': 13,
}

