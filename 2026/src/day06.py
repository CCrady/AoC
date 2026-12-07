# day06.py

from src.common import flat_map, Vec2
from collections import defaultdict, deque
from math import isqrt

def parse(input):
    graph = defaultdict(set)
    for line in input:
        this_light, rest_lights = line.split("-")
        this_light = int(this_light)
        rest_lights = set(map(int, rest_lights.split(",")))
        graph[this_light] |= rest_lights
        for rest_light in rest_lights:
            graph[rest_light].add(this_light)
    return graph


def part_a(graph):
    visited = set()
    frontier = find_corners(graph)
    while len(frontier) > 1:
        visited |= frontier
        frontier = all_neighbors(graph, frontier) - visited
    return frontier.pop()


def part_b(graph):
    matrix = construct_matrix(graph)
    coords = find_coords_of_each(matrix, [1, 2, 3, 2026])
    v1, v2, v3, v_result = map(coords.__getitem__, [1, 2, 3, 2026])
    v1, v2, v3, v_result = map(lambda v: v - v1, [v1, v2, v3, v_result])
    if abs(v2.x) == 29:
        v1, v2, v3, v_result = map(Vec2.transpose, [v1, v2, v3, v_result])
    if v2.x > 0:
        v1, v2, v3, v_result = map(Vec2.flip_x, [v1, v2, v3, v_result])
    if v2.y < 0:
        v1, v2, v3, v_result = map(Vec2.flip_y, [v1, v2, v3, v_result])
    v1, v2, v3, v_result = map(lambda v: v + Vec2(47, 30), [v1, v2, v3, v_result])
    assert(v1 == Vec2(47, 30))
    assert(v2 == Vec2(29, 59))
    assert(v3 == Vec2(56, 35))
    return v_result


def all_neighbors(graph, vertices):
    return frozenset(flat_map(graph.__getitem__, vertices))

def find_corners(graph):
    def has_two_neighbors(vertex):
        return len(graph[vertex]) == 2
    corners = frozenset(filter(has_two_neighbors, graph))
    assert(len(corners) == 4)
    return corners

def shortest_path(graph, start, end):
    directions_back = {start: None}
    def explore():
        exploration_queue = deque([start])
        while True:
            vertex = exploration_queue.popleft()
            for neighbor in graph[vertex]:
                if neighbor not in directions_back:
                    directions_back[neighbor] = vertex
                    exploration_queue.append(neighbor)
                    if neighbor == end:
                        return
    explore()
    path = [end]
    while path[-1] != start:
        path.append(directions_back[path[-1]])
    path.reverse()
    return path

def find_side(graph):
    # Because the grid is a square, we can calculate the number of vertices in each side (i.e. its
    # length) by taking the square root of the total number of vertices in the grid (i.e. its area).
    side_length = isqrt(len(graph))
    corner0, corner1, corner2, corner3 = find_corners(graph)
    # Of the three paths corner0 -> corner1, corner0 -> corner2, and corner0 -> corner3, one of them
    # is a diagonal and the other two are sides. We can tell which is which by looking at their
    # lengths; the diagonal will be twice as long as each side (in Manhattan distance).
    path01 = shortest_path(graph, corner0, corner1)
    if len(path01) == side_length:
        return path01
    path02 = shortest_path(graph, corner0, corner2)
    assert(len(path02) == side_length)
    return path02

def construct_matrix(graph):
    x_axis = find_side(graph)
    side_length = len(x_axis)
    rows = [x_axis]
    for _ in range(side_length - 1):
        prev_row = rows[-2] if len(rows) > 1 else []
        curr_row = rows[-1]
        next_row = []
        for x_coord, vertex in enumerate(curr_row):
            possible_next_vertices = graph[vertex]
            next_vertex, = possible_next_vertices - {
                try_index(curr_row, x_coord - 1),
                try_index(curr_row, x_coord + 1),
                try_index(prev_row, x_coord),
            }
            next_row.append(next_vertex)
        rows.append(next_row)
    return rows

def try_index(sequence, index):
    try:
        return sequence[index]
    except:
        return None

def find_coords_of_each(matrix, vertices_to_find):
    found_vertices = dict()
    for y_coord, row in enumerate(matrix):
        for x_coord, vertex in enumerate(row):
            if vertex in vertices_to_find:
                assert(vertex not in found_vertices)
                found_vertices[vertex] = Vec2(x_coord, y_coord)
    return found_vertices


