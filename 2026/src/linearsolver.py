# linearsolver.py
#
# Solve a system of linear equations over a real vector space.
#
# This solver assumes that the variables involved are elements of a real vector space, represented
# by a datatype that implements addition, subtraction, negation, multiplication by a real number,
# and division by a real number.

from fractions import Fraction

def solve(equations):
    # Convert the coefficients into Fractions for exact multiplication and division
    for coefficients, _ in equations:
        for variable, coefficient in coefficients.items():
            coefficients[variable] = Fraction(coefficient)

    system = LinearSystem(equations)
    system.solve()

    result = dict()
    for equation in system.equations:
        solution = equation.solution()
        if solution is None:
            continue
        variable, value = solution
        assert(variable not in result)
        result[variable] = value
    return result

class LinearSystem:
    def __init__(self, equations):
        self.equations = [
            Equation(coefficients, constant)
            for coefficients, constant in equations
        ]
        self.isolated_variables = set()

    def solve(self):
        #breakpoint()
        for equation in self.equations:
            unisolated_variables = set(equation.variables()) - self.isolated_variables
            if len(unisolated_variables) == 0:
                continue
            variable_to_isolate = unisolated_variables.pop()
            self.isolate_variable(equation, variable_to_isolate)
            self.isolated_variables.add(variable_to_isolate)

    def isolate_variable(self, equation, variable):
        if equation[variable] != 1:
            equation /= equation[variable]
        for other_equation in self.equations:
            if other_equation is equation or variable not in other_equation:
                continue
            other_equation -= equation * other_equation[variable]

class Equation:
    __slots__ = ('coefficients', 'constant')
    def __init__(self, coefficients, constant):
        self.coefficients = dict(coefficients)
        self.constant = constant

    def solution(self):
        if len(self) != 1:
            return None
        variable = next(iter(self.variables()))
        assert(self[variable] == 1)
        return variable, self.constant

    def __getitem__(self, variable):
        return self.coefficients[variable]
    def __contains__(self, variable):
        return variable in self.coefficients
    def __len__(self):
        return len(self.coefficients)
    def variables(self):
        return self.coefficients.keys()

    def __mul__(self, factor):
        def multiplied():
            for key, value in self.coefficients.items():
                yield key, value * factor
        return Equation(
            multiplied(),
            self.constant * factor,
        )
    def __itruediv__(self, factor):
        for variable in self.coefficients:
            self.coefficients[variable] /= factor
        self.constant /= factor
        return self
    def __isub__(self, other):
        for variable, other_coefficient in other.coefficients.items():
            new_coefficient = self.coefficients.pop(variable, Fraction(0)) - other_coefficient
            if new_coefficient != 0:
                self.coefficients[variable] = new_coefficient
        self.constant -= other.constant
        return self

