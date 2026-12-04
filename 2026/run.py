#!/usr/bin/env python3
# run.py
# Run a solution for a particular day

import sys
from pathlib import Path
from importlib import import_module


args = " ".join(sys.argv[1:]).lower()
# TODO: if no day number is given, choose the latest day with a source file
day_number = args.rstrip(" abt").lstrip(" abt")
if len(day_number) == 1 and day_number in "0123456789":
    day_number = "0" + day_number
use_test_input = "t" in args
day_parts = ""
if "a" in args and "b" in args:
    day_parts = "ab"
elif "a" in args:
    day_parts = "a"
elif "b" in args:
    day_parts = "b"


directory = Path(__file__).parent
solution_file = directory / 'src' / f'day{day_number}.py'
if not solution_file.is_file():
    print(f"{sys.argv[0]}: no file found matching {solution_file} (did you mistype the argument?)",
        file=sys.stderr)
    sys.exit(1)
input_file = directory / ('test_input' if use_test_input else 'input') / f'{day_number}.txt'
if not input_file.is_file():
    input_file = None


solution = import_module(f'src.day{day_number}')
if day_parts == "":
    part_a = "a" if hasattr(solution, 'part_a') else ""
    part_b = "b" if hasattr(solution, 'part_b') else ""
    day_parts = part_a + part_b
if "a" in day_parts and not hasattr(solution, 'part_a'):
    print(f"{sys.argv[0]}: day {day_number} has no part a", file=sys.stderr)
    sys.exit(1)
if "b" in day_parts and not hasattr(solution, 'part_b'):
    print(f"{sys.argv[0]}: day {day_number} has no part b", file=sys.stderr)
    sys.exit(1)

def default_parser(input):
    return input.read().rstrip()
parse = solution.parse if hasattr(solution, 'parse') else default_parser

input_data = None
if input_file is None:
    input_data = parse(sys.stdin)
else:
    with open(input_file) as input_file_contents:
        input_data = parse(input_file_contents)

if use_test_input:
    print(f"Testing day {day_number}")
else:
    print(f"Running day {day_number}")

if "a" in day_parts:
    answer = solution.part_a(input_data)
    print("Part A:", answer)
if "b" in day_parts:
    answer = solution.part_b(input_data)
    print("Part B:", answer)

