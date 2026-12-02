import itertools
import sys


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


MAP = dict(zip('roygbv', itertools.count()))
n = len(MAP)

line = get_lines()[0]

pos = 'r'
dist = 0

for ch in line:
    d = (MAP[ch] - MAP[pos]) % n
    if d == 0:
        d = n
    dist += d
    pos = ch

print(dist)
