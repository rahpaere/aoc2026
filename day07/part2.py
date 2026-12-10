import sympy as sp
import re

class AtInstr:
    def __init__(self, name, coords):
        self.name = name
        self.coords = coords

    def names(self):
        return {self.name}

    def asRow(self, nameIdxs):
        row = [0] * len(nameIdxs)
        i = nameIdxs[self.name]
        row[i] = 1
        row.extend(self.coords)
        return row

class FromInstr:
    def __init__(self, name, delta, other):
        self.name = name
        self.delta = delta
        self.other = other

    def names(self):
        return {self.name, self.other}

    def asRow(self, nameIdxs):
        row = [0] * len(nameIdxs)
        i = nameIdxs[self.name]
        j = nameIdxs[self.other]
        row[i] = 1
        row[j] = -1
        row.extend(self.delta)
        return row

class BetweenInstr:
    def __init__(self, name, others):
        self.name = name
        self.others = others

    def names(self):
        return {self.name, *self.others}

    def asRow(self, nameIdxs):
        row = [0] * (len(nameIdxs) + 2)
        i = nameIdxs[self.name]
        j = nameIdxs[self.others[0]]
        k = nameIdxs[self.others[1]]
        row[i] = 2
        row[j] = -1
        row[k] = -1
        return row

def parseInstr(s):
    if m := re.match(r"([A-Z]+) is at (\d+),(\d+)", s):
        return AtInstr(m[1], (float(m[2]), float(m[3])))
    if m := re.match(r"([A-Z]+) is ([-+]?\d+),([-+]?\d+) from ([A-Z]+)", s):
        return FromInstr(m[1], (float(m[2]), float(m[3])), m[4])
    if m := re.match(r"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)", s):
        return BetweenInstr(m[1], (m[2], m[3]))

def parseInstrs(s):
    return [parseInstr(line) for line in s.rstrip().split('\n')]

def locate(goal):
    import fileinput
    names = set()
    instrs = []
    for line in fileinput.input(encoding="utf-8"):
        instr = parseInstr(line)
        names.update(instr.names())
        instrs.append(instr)
    size = len(names)
    nameIdxs = {name: idx for (idx, name) in enumerate(sorted(names))}
    #print(nameIdxs)
    mat = sp.Matrix([instr.asRow(nameIdxs) for instr in instrs])
    reduced, pivots = mat.rref()
    #sp.pprint(mat)
    #sp.pprint(reduced)
    #print(pivots)
    goalCol = nameIdxs[goal]
    try:
        goalRow = pivots.index(goalCol)
    except ValueError:
        print(goal, 'not determined')
        print(len(nameIdxs) - len(pivots), 'free parameters')
        import sys
        sys.exit(1)
    x = reduced[goalRow,-2]
    y = reduced[goalRow,-1]
    # what if this row depends on free parameters, i.e. is not just a 1 with 0s?
    print(f'{x},{y}')

if __name__ == '__main__':
    #locate('SHOVEL')
    locate('X')
