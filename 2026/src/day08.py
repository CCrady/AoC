# day08.py

#from collections import deque
from itertools import count

def parse(input):
    lines = iter(input)
    seed = next(lines).removeprefix("Seed:").strip()
    password_start = int(next(lines).removeprefix("Password start:"))
    password_len = int(next(lines).removeprefix("Password length:"))
    return seed, password_start, password_len

def part_a(data):
    seed, password_start, password_len = data

    queue = SliceableQueue(seed)
    for step in count(0):
        password_start -= 1
        password_end = password_start + password_len
        if len(queue) >= password_end:
            return "".join(queue.slice(password_start, password_end))

        queue.extend(queue.slice_reverse(step))
        queue.popleft()

class SliceableQueue:
    def __init__(self, items):
        self._poppable = []
        self._pushable = list(items)

    def __len__(self):
        return len(self._poppable) + len(self._pushable)

    def __repr__(self):
        return f"SliceableQueue(poppable: {self._poppable}, pushable: {self._pushable})"

    def extend(self, items):
        self._pushable.extend(items)

    def popleft(self):
        if len(self._poppable) == 0:
            self._poppable, self._pushable = self._pushable, self._poppable
            self._poppable.reverse()
        return self._poppable.pop()

    def slice(self, start, stop=None):
        if start < 0:
            start += len(self)
        if stop is None:
            stop = len(self)
        if stop < 0:
            stop += len(self)

        relative_start = start - len(self._poppable)
        relative_stop  = stop  - len(self._poppable)

        poppable_start = max(0, -relative_stop)
        poppable_stop = max(0, -relative_start)
        poppable_slice = self._poppable[poppable_start:poppable_stop]
        poppable_slice.reverse()

        pushable_start = max(0, relative_start)
        pushable_stop = max(0, relative_stop)
        pushable_slice = self._pushable[pushable_start:pushable_stop]

        if len(poppable_slice) == 0:
            return pushable_slice
        elif len(pushable_slice) == 0:
            return poppable_slice
        else:
            poppable_slice.extend(pushable_slice)
            return poppable_slice

    def slice_reverse(self, start, stop=None):
        if start < 0:
            start += len(self)
        if stop is None:
            stop = -1
        if stop < -1:
            stop += len(self)

        result = self.slice(stop + 1, start + 1)
        result.reverse()
        return result

