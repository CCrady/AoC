# day08.py

from src.common import SliceableQueue
from itertools import count
from math import isqrt

def parse(input):
    lines = iter(input)
    seed = next(lines).removeprefix("Seed:").strip()
    password_start = int(next(lines).removeprefix("Password start:"))
    # input is 1-indexed, but python uses 0-indexing
    password_start -= 1
    password_len = int(next(lines).removeprefix("Password length:"))
    return seed, password_start, password_len

def part_a(data):
    seed, password_start, password_len = data

    queue = SliceableQueue(seed)
    for step in count(0):
        password_end = password_start + password_len
        if len(queue) >= password_end:
            return "".join(queue.slice(password_start, password_end))

        queue.extend(queue.slice_reverse(step))
        queue.popleft()
        password_start -= 1


def part_b(data):
    seed, password_start, password_len = data
    password_start += 100000000000000
    password_end = password_start + password_len
    password = [character_at(seed, i) for i in range(password_start, password_end)]
    return "".join(password)

def character_at(seed, index):
    while index >= len(seed):
        index = reduce_index(len(seed), index)
    return seed[index]

def reduce_index(seed_len, index):
    """
    Find the index within the stream whose character was copied to populate `index'.
    """
    # The index if we ignore the first part of the stream that contains the key, i.e. the index
    # within just the generated part of the stream.
    index_within_generated = index - seed_len
    # The 0-indexed step on which the index was added to the stream. This is N-1 rather than N,
    # since the problem description uses 1-indexed step numbers.
    generated_on_step = inv_tri(index_within_generated)
    # The index within the segment that was generated on this step.
    index_within_step = index_within_generated - tri(generated_on_step)
    # The index that was copied from to populate this index.
    return generated_on_step * 2 - index_within_step

def tri(n):
    """
    Triangular number function.
    Equivalent to the following recurrence relation:
      tri(0) = 0
      tri(n) = tri(n-1) + n
    """
    return n * (n + 1) // 2

def inv_tri(n):
    """
    Integer inverse of the triangular number function.
    Finds the largest integer m such that tri(m) <= n.
    """
    return (isqrt(1 + 8 * n) - 1) // 2

