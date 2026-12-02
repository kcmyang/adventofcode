import re
import sys
import numpy as np


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()

NUM_SHAPES = 6
SIZE = 3

shapes = [list(map(list, lines[(SIZE + 2) * i + 1:(SIZE + 2) * i + 1 + SIZE])) for i in range(NUM_SHAPES)]
weights = [sum(row.count('#') for row in shape) for shape in shapes]
total = 0

for line in lines[(SIZE + 2) * NUM_SHAPES:]:
    w, h, counts = re.fullmatch(r'(\d+)x(\d+): (.*)', line).groups()
    w = int(w)
    h = int(h)
    counts = list(map(int, counts.split()))
    area = w * h
    dot = np.dot(weights, counts)
    if dot <= area:
        total += 1

print(total)
