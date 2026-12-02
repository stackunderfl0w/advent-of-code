import re
from ortools.linear_solver import pywraplp

# ------------------------------
# Parsing
# ------------------------------

def parse_line(line):
    """
    Expected format:
        [pattern] (button1) (button2) ... {t0,t1,t2,...}
    """

    # ---- Extract target inside { } ----
    m = re.search(r'\{([^}]*)\}', line)
    if not m:
        raise ValueError(f"No target block {{}} found in line: {line}")

    target = [int(x) for x in m.group(1).split(",") if x.strip()]

    # ---- Extract buttons inside ( ) ----
    groups = re.findall(r'\(([^)]*)\)', line)
    buttons = []
    for g in groups:
        if g.strip() == "":
            buttons.append([])
        else:
            buttons.append([int(x) for x in g.split(",") if x.strip()])

    return target, buttons



# ------------------------------
# ILP Solver (very fast)
# ------------------------------

def solve_joltage(target, buttons):
    """
    Solve:
        start = [0,...,0]
        each button adds +1 to selected indices
        want to reach target
        minimize number of presses
    """

    n = len(target)
    m = len(buttons)

    solver = pywraplp.Solver.CreateSolver("SCIP")
    x = [solver.IntVar(0, solver.infinity(), f'x{j}') for j in range(m)]

    # Build effect matrix A
    A = [[1 if i in buttons[j] else 0 for j in range(m)] for i in range(n)]

    # Constraints: sum_j A[i][j] * x_j = target[i]
    for i in range(n):
        solver.Add(sum(A[i][j] * x[j] for j in range(m)) == target[i])

    # Minimize sum of presses
    solver.Minimize(sum(x[j] for j in range(m)))

    result = solver.Solve()
    if result != pywraplp.Solver.OPTIMAL:
        return None

    return int(sum(x[j].solution_value() for j in range(m)))



def solve_file(filename):
    outputs = []
    sum=0
    with open("input", "r", newline="") as f:
        for line in f:
            line = line.strip()
            if not line:
                continue  # skip blank lines

            target, buttons = parse_line(line)
            print("target:", target)
            print("buttons:", buttons)

            presses = solve_joltage(target, buttons)
            print("minimum presses:", presses)
            print()
            sum+=presses


            outputs.append((target, buttons, presses))
    print(sum)

if __name__ == "__main__":
    results = solve_file("input")
