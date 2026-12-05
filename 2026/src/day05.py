# day05.py

from src.common import map_each
from functools import partial

def parse(input):
    button_strings = input.read().strip().split()
    return list(map(parse_button_string, button_strings))

def parse_button_string(string):
    string = string[1:-1] # get rid of the surrounding brackets
    if string == "oct":
        return button_octal
    elif string == "bksp":
        # Deleting the last decimal digit is equivalent to a floor division by 10.
        return partial(button_divide, 10)
    elif string[0] == "*":
        return partial(button_multiply, int(string[1:]))
    elif string[0] == "/":
        return partial(button_divide, int(string[1:]))
    elif "->" in string:
        start_digit, end_digit = string.split("->")
        return partial(button_replace_digits, start_digit, end_digit)
    else:
        return partial(button_append, int(string))

def button_append(n, time):
    return time * 10 + n

def button_multiply(n, time):
    return time * n

def button_divide(n, time):
    return time // n

def button_replace_digits(start_digit, end_digit, time):
    return int(str(time).replace(start_digit, end_digit))

def button_octal(time):
    return int(oct(time)[2:])


def part_a(buttons):
    reachable = {0}
    for _ in range(3):
        reachable |= set(map_each(buttons, reachable))
    return sum(reachable)


def part_b(buttons):
    buttons = list(map(limit_digits, buttons))
    reachable = {0}
    # loop until `reachable' stops growing
    prev_reachable_size = 0
    while prev_reachable_size < len(reachable):
        prev_reachable_size = len(reachable)
        reachable |= set(map_each(buttons, reachable))
    return sum(reachable)

def limit_digits(button):
    """
    Higher-order function to make a button do nothing if it would bring the time above four digits.
    """
    def curried(time):
        press_result = button(time)
        if press_result <= 9999:
            return press_result
        else:
            return time

    return curried

