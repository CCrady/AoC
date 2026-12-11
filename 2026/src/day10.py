# day10.py

from src.common import shortest_num_steps, Vec2, Matrix
import math



def parse(input):
    """
    Parse the input into a list of regions, each one a list of mazes. Each maze consists of a
    dictionary (`maze_map'), a starting position, and an ending position.

    `maze_map' has a key for each passable position in the maze. The position's corresponding value
    is another dictionary which matches a cardinal direction (one of 'n', 'e', 's', 'w') with the
    position that's connected to this one in that direction. If there is no connected position, i.e.
    the position in that direction is impassable, then the direction doesn't show up in the
    dictionary.
    """

    region_matrices = []
    curr_region = []
    for line in input:
        if line == "\n":
            region_matrices.append(Matrix.from_lines(curr_region))
            curr_region = []
        else:
            curr_region.append(line)
    if curr_region != []:
        region_matrices.append(Matrix.from_lines(curr_region))

    regions = []
    for region_matrix in region_matrices:
        start_positions = region_matrix.indices('@')
        side_length = region_matrix.size.y - 2
        size = Vec2(side_length, side_length)
        regions.append([
            parse_maze(region_matrix, start_pos, size)
            for start_pos in start_positions
        ])
    return regions

def parse_maze(region_matrix, start_pos, size):
    end_pos = start_pos + size - Vec2(1, 1)

    maze_map = dict()
    for pos in Vec2.range(start_pos, start_pos + size):
        if region_matrix[pos] == '#':
            continue

        connections = dict()
        for dir_name, dir_vector in zip("nesw", Vec2.directions):
            other_pos = pos + dir_vector
            if region_matrix[other_pos] != '#':
                connections[dir_name] = other_pos
        maze_map[pos] = connections

    return maze_map, start_pos, end_pos

def pretty_maze(maze):
    connections_to_character = {
        (False, False, False, False): '#',
        (True,  False, False, False): '╵',
        (False, True,  False, False): '╶',
        (False, False, True,  False): '╷',
        (False, False, False, True ): '╴',
        (True,  True,  False, False): '└',
        (True,  False, True,  False): '│',
        (True,  False, False, True ): '┘',
        (False, True,  True,  False): '┌',
        (False, True,  False, True ): '─',
        (False, False, True,  True ): '┐',
        (True,  True,  True,  False): '├',
        (True,  True,  False, True ): '┴',
        (True,  False, True,  True ): '┤',
        (False, True,  True,  True ): '┬',
        (True,  True,  True,  True ): '┼',
    }

    maze_map, start_pos, end_pos = maze
    def character_at(x, y):
        pos = Vec2(x, y)
        if pos not in maze_map:
            return ' '

        connections = maze_map[pos]
        return connections_to_character[tuple((
            direction in connections
            for direction in "nesw"
        ))]

    return "\n".join([
        "".join([
            character_at(x, y)
            for x in range(start_pos.x, end_pos.x + 1)
        ])
        for y in range(start_pos.y, end_pos.y + 1)
    ])


def part_a(regions):
    result = 1
    for region in regions:
        min_instructions = sum(map(shortest_path_length, region))
        result *= min_instructions
    return result

def shortest_path_length(maze):
    maze_map, start_pos, end_pos = maze
    return shortest_num_steps(
        start_pos, end_pos,
        lambda pos: maze_map[pos].values()
    )


def part_b(regions):
    result = 1
    for region in regions:
        min_instructions = shortest_broadcast_length(region)
        result *= min_instructions
    return result

def shortest_broadcast_length(region):
    start_positions = tuple([start_pos for _, start_pos, _       in region])
    end_positions   = tuple([end_pos   for _, _,         end_pos in region])
    return shortest_num_steps(
        start_positions, end_positions,
        lambda positions: (
            broadcast(region, direction, positions)
            for direction in "nesw"
        )
    )

def broadcast(region, direction, positions):
    """
    Given a region and a direction, broadcast that direction to robots at each of the positions,
    and return their resulting positions.
    """
    return tuple([
        maze_map[pos].get(direction, pos)
        for (maze_map, _, _), pos in zip(region, positions)
    ])

