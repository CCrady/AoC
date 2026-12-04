# day04.py

import itertools
import functools

def parse(input):
    return [line.strip("\n") for line in input]

def part_a(barcodes):
    total = 0
    for barcode in barcodes:
        # Leading and trailing unknowns won't affect the number of instructions needed
        barcode = barcode.strip("?")
        if barcode == "":
            total += 1
            continue

        for cycle_length in itertools.count(1):
            cycles = itertools.batched(barcode, cycle_length)
            instructions = list(next(cycles))
            instructions = functools.reduce(fit_instructions, cycles, instructions)
            if instructions is not None:
                total += cycle_length
                break

    return total

def fit_instructions(cycle0, cycle1):
    if cycle0 is None:
        return None
    for i, color1 in enumerate(cycle1):
        if color1 == "?":
            pass
        elif cycle0[i] == "?":
            cycle0[i] = color1
        elif cycle0[i] != color1:
            return None

    return cycle0

def part_b(barcodes):
    barcodes = "".join(barcodes)
    return part_a([barcodes])

