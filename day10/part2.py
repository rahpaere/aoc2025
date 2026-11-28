import sympy as sp
import itertools

def is_natural(n):
    return n >= 0 and (n % 1).is_zero

def parse_numbers(s):
    return list(map(int, s[1:-1].split(',')))

def parse_machine(s):
    words = s.split()[1:]
    joltages = parse_numbers(words[-1])
    indicators = []
    for button in map(parse_numbers, words[:-1]):
        schematic = [0] * len(joltages)
        for wire in button:
            schematic[wire] = 1
        indicators.append(schematic)
    return indicators, joltages

def solve_machine(indicators, joltages):
    indicators = sp.Matrix(indicators).transpose()
    joltages = sp.Matrix(joltages)

    reduced, pivots = sp.Matrix.hstack(indicators, joltages).rref()
    free = list(set(range(indicators.cols)) - set(pivots))
    free.sort()

    free_rows = -sp.eye(len(free))
    answer_mat = reduced.col(free)
    for i, var in enumerate(free):
        answer_mat = answer_mat.row_insert(var, free_rows.row(i))

    zero = sp.zeros(1, 1)
    const_mat = reduced.col(-1)
    for i in free:
        const_mat = const_mat.row_insert(i, zero)

    ranges = []
    for i in free:
        relevant = sp.matrix_multiply_elementwise(indicators.col(i), joltages)
        ranges.append(range(0, min(x for x in relevant if x > 0) + 1))

    best = float('inf')
    for soln in itertools.product(*ranges):
        presses = const_mat - answer_mat * sp.Matrix(len(soln), 1, soln)
        if any(not is_natural(n) for n in presses):
            continue
        total = sum(presses)
        if total < best:
            best = total

    return best

if __name__ == '__main__':
    import fileinput
    answer = 0
    for line in fileinput.input(encoding="utf-8"):
        presses = solve_machine(*parse_machine(line))
        print(presses)
        answer += presses
    print(answer)
