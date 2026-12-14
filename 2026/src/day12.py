# day12.py
#
# This puzzle is trying to find the shortest path through a maze.
#
# It's clear just by looking at the problem input that each mundane-mode room connects to its
# neighbors only at the middles of its four sides. Note that, because we're solving a maze, we only
# care about entrances that allow us to exit in a different location than we entered; the other
# entrances are dead ends, and we can safely ignore them when solving the maze. It turns out that,
# if we ignore dead-end entrances, the recursive-mode rooms *also* only connect to their neighbors
# via the middles of their sides, no matter how deep our recursion is!
#
# To see this, you can run part B of this day. It'll print out a map of each room's mundane
# expansion and its first recursive expansion. Notice that each of the recursive expansions only
# connects at the middles of its sides. Also notice that the connectivity of each recursive
# expansion (i.e. which exits can be reached from which entrances) is always the same as the
# connectivity of its mundane mode expansion. The connectivity of a recursive expansion depends only
# on the connectivity of the previous expansion, so these connectivities must be fixed no matter how
# many times you recursively expand.
#
# Also notice that none of the mazes drawn contain any loops. This means that, to find the shortest
# path from point A to point B in the maze, we can do a simple depth-first search, rather than
# something more complicated like Dijkstra's algorithm.

from src.common import Vec2, Matrix
from collections import namedtuple


def parse(input):
    full_text = "".join(input).strip("\n")
    rooms = dict()

    for room_section in full_text.split("\n\n\n"):
        name_line, recursive_mode_lines, mundane_mode_lines = room_section.split("\n\n")

        room_name = name_line.removeprefix("Room \"").removesuffix("\":")
        recursive_mode = Matrix.from_lines(recursive_mode_lines.split("\n"))
        mundane_mode   = Matrix.from_lines(mundane_mode_lines.split("\n"))
        rooms[room_name] = recursive_mode, mundane_mode

    return rooms


def part_a(rooms):
    map_key = {
        room_name: find_path_costs(mundane_mode, mundane_map_key)
        for room_name, (_, mundane_mode) in rooms.items()
    }

    for _ in range(8):
        map_key = {
            room_name: find_path_costs(recursive_mode, map_key)
            for room_name, (recursive_mode, _) in rooms.items()
        }

    # Subtract 1 because we've found the number of tiles on the path, but the problem is asking for
    # the number of steps.
    return find_path_costs(rooms['T'][0], map_key)[Vec2.East, Vec2.East] - 1

mundane_map_key = {
    '#': dict(),
    '.': {
        (entrance_direction, exit_direction): 1
        for entrance_direction in Vec2.directions
        for exit_direction in Vec2.directions
        if exit_direction != -entrance_direction
    },
}

def find_path_costs(matrix, map_key):
    north_entrance = Vec2(matrix.size.x // 2, -1)
    east_entrance  = Vec2(matrix.size.x, matrix.size.y // 2)
    south_entrance = Vec2(matrix.size.x // 2, matrix.size.y)
    west_entrance  = Vec2(-1, matrix.size.y // 2)

    costs = (
        explore(matrix, map_key,
            north_entrance, Vec2.South,
            [east_entrance, south_entrance, west_entrance],
        ) |
        explore(matrix, map_key,
            east_entrance, Vec2.West,
            [south_entrance, west_entrance],
        ) |
        explore(matrix, map_key,
            south_entrance, Vec2.North,
            [west_entrance],
        )
    )
    for (entrance_direction, exit_direction), cost in list(costs.items()):
        costs[-exit_direction, -entrance_direction] = cost

    return costs

def explore(matrix, map_key, entrance_position, entrance_direction, exits):
    exits_to_find = set(exits)
    matrix_costs = dict()

    visited = {entrance_position}
    explore_stack = [(entrance_position, entrance_direction, 0)]

    while len(explore_stack) > 0 and len(exits_to_find) > 0:
        old_position, old_direction, old_cost = explore_stack.pop()
        new_position = old_position + old_direction

        if new_position in visited:
            continue
        visited.add(new_position)

        if new_position in exits_to_find:
            exits_to_find.remove(new_position)
            matrix_costs[entrance_direction, old_direction] = old_cost
            continue

        if not matrix.in_bounds(new_position):
            continue

        tile_costs = map_key[matrix[new_position]]
        for new_direction in Vec2.directions:
            if (old_direction, new_direction) not in tile_costs:
                continue
            new_cost = old_cost + tile_costs[old_direction, new_direction]
            explore_stack.append((new_position, new_direction, new_cost))

    return matrix_costs


def part_b(rooms):
    recursive_map_key = {
        room_name: find_path_costs(mundane_mode, mundane_map_key)
        for room_name, (_, mundane_mode) in rooms.items()
    }

    for room_name, (recursive_mode, mundane_mode) in rooms.items():
        recursive_connections = room_to_connectivity(recursive_mode, recursive_map_key)
        mundane_connections = room_to_connectivity(mundane_mode, mundane_map_key)
        print(f"Room {room_name}:")
        print("Recursive", recursive_connections)
        print("Mundane", mundane_connections)

def room_to_connectivity(matrix, map_key):
    n, e, s, w = Vec2.directions
    connectivity_to_character = {
        (): ' ',
        ((w,n), (s,e)): '└',
        ((n,n), (s,s)): '│',
        ((s,w), (e,n)): '┘',
        ((w,s), (n,e)): '┌',
        ((w,w), (e,e)): '─',
        ((n,w), (e,s)): '┐',
        ((w,n), (n,w), (s,e), (e,s)): '╲',
        ((w,s), (n,e), (s,w), (e,n)): '╱',
        ((w,n), (w,s), (n,n), (n,e), (s,s), (s,e)): '├',
        ((w,w), (w,n), (s,w), (s,e), (e,n), (e,e)): '┴',
        ((n,w), (n,n), (s,w), (s,s), (e,n), (e,s)): '┤',
        ((w,w), (w,s), (n,w), (n,e), (e,s), (e,e)): '┬',
        (
            (w,w), (w,n), (w,s),
            (n,w), (n,n), (n,e),
            (s,w), (s,s), (s,e),
            (e,n), (e,s), (e,e),
        ): '┼',
    }

    def find_connectivity(tile):
        connectivity = map_key[tile].keys()
        connectivity = tuple(sorted(connectivity))
        return connectivity_to_character[connectivity]

    return matrix.map(find_connectivity)

