# day10.py

from src.common import Vec2, Matrix
import heapq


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
    """
    Stringify the maze into a format that's nice for printing. This is useful to visualize the maze.
    I used it to debug the parsing code.
    """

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
        min_instructions = sum(
            shortest_path_length(maze)
            for maze in region
        )
        result *= min_instructions
    return result

def shortest_path_length(maze):
    _, start_pos, _ = maze
    return make_distance_to_end_map(maze)[start_pos]


def part_b(regions):
    result = 1
    for region in regions:
        min_instructions = shortest_broadcast_length(region)
        result *= min_instructions
    return result

def shortest_broadcast_length(region):
    """
    Use A* to find the smallest number of broadcasts required to move all the robots to their goals.
    The states that the algorithm considers are states of the entire region, modeled as tuples of
    robot positions.
    """

    start_state = tuple(start_pos for _, start_pos, _       in region)
    end_state   = tuple(end_pos   for _, _,         end_pos in region)

    heuristic = make_heuristic(region)

    # The set of states we've visited so far.
    visited_states = set()
    # A min heap. It consists of triples of the form:
    #   (estimated_total_distance, distance_so_far, state)
    heap = []
    def enqueue(distance_so_far, state):
        if state in visited_states:
            return
        visited_states.add(state)

        estimated_distance_to_end = heuristic(state)
        heapq.heappush(heap, (
            distance_so_far + estimated_distance_to_end,
            distance_so_far,
            state,
        ))
    enqueue(0, start_state)

    while True:
        _, distance_so_far, curr_state = heapq.heappop(heap)
        distance_so_far += 1

        for direction in "nesw":
            next_state = broadcast(region, direction, curr_state)
            if next_state == end_state:
                return distance_so_far
            enqueue(distance_so_far, next_state)

def make_heuristic(region):
    """
    Given the map of a region, return a heuristic function which takes the state of the robots in
    the region and estimates the number of broadcasts it'll take to get them to the goal. The
    heuristic is the maximum distance that any robot is from its goal.

    The heuristic is consistent. Each broadcast can move each robot at most one step towards its
    goal, which means that the maximum of the distances can also decrease by at most one each time.
    The cost of getting from one state to an adjacent state is always one.

    This function precomputes a lookup table for the distance that a given robot is from its goal.
    The heuristic function can then use this lookup table instead of recalculating the distances
    each time it's called.
    """

    # Precompute the distances.
    distance_maps = [make_distance_to_end_map(maze) for maze in region]

    def heuristic(state):
        return max(
            distance_map[pos]
            for distance_map, pos in zip(distance_maps, state)
        )
    return heuristic

def make_distance_to_end_map(maze):
    """
    Given a maze, generate a dictionary that maps each position within the maze to its distance from
    the ending position.
    """

    maze_map, start_pos, end_pos = maze

    path_length = 0
    frontier = {end_pos}
    distances = {end_pos: 0}
    unexplored = set(maze_map.keys()) - frontier

    while len(unexplored) > 0:
        path_length += 1
        frontier = {
            neighbor_pos
            for frontier_pos in frontier
            for neighbor_pos in maze_map[frontier_pos].values()
            if neighbor_pos not in distances
        }
        unexplored -= frontier
        distances |= {
            frontier_pos: path_length
            for frontier_pos in frontier
        }

    return distances

def broadcast(region, direction, state):
    """
    Given a region and a direction, broadcast that direction to robots at each of the positions,
    and return their resulting positions.
    """
    return tuple(
        maze_map[pos].get(direction, pos)
        for (maze_map, _, _), pos in zip(region, state)
    )

