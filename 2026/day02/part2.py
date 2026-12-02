import itertools
import sys
from collections import Counter


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


MAP = dict(zip('roygbv', itertools.count()))
n = len(MAP)

line = get_lines()[0]

pos = 'r'
dist = 0
counter = Counter(line)


def d(pos, ch):
    x = (MAP[ch] - MAP[pos]) % n
    if x == 0:
        x = n
    return x


while counter:
    _, ch = max((d(pos, k), k) for k in counter.keys())
    dist += d(pos, ch)
    pos = ch
    dist += d(pos, ch) * (counter[ch] - 1)
    del counter[ch]

print(dist)
