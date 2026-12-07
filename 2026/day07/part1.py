import functools
import itertools
import math
import re
import sys
from collections import Counter, defaultdict, deque


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()
nodes = dict()  # u -> (x, y)
offsets = dict()  # u -> (v, dx, dy) -- u = v plus offset
halves = dict()  # u -> (v, w) -- u is halfway between v and w

for line in lines:
    if m := re.fullmatch(r'(.+) is at (\d+),(\d+)', line):
        u, x, y = list(m.groups())
        nodes[u] = (int(x), int(y))
    elif m := re.fullmatch(r'(.+) is ([+-]\d+),([+-]\d+) from (.+)', line):
        u, dx, dy, v = list(m.groups())
        offsets[u] = (v, int(dx), int(dy))
    elif m := re.fullmatch(r'(.+) is between (.+) and (.+)', line):
        u, v, w = list(m.groups())
        halves[u] = (v, w)

print(nodes)
print(offsets)
print(halves)

known = set(nodes.keys())
stack = ['SHOVEL']


def dig(u: str):
    global nodes, offsets, halves
    if u in nodes:
        return
    if u in offsets:
        v, dx, dy = offsets[u]
        dig(v)
        x, y = nodes[v]
        nodes[u] = x + dx, y + dy
    elif u in halves:
        v, w = halves[u]
        dig(v)
        dig(w)
        x0, y0 = nodes[v]
        x1, y1 = nodes[w]
        nodes[u] = (x0 + x1) // 2, (y0 + y1) // 2
    else:
        raise Exception("we're cooked")


dig('SHOVEL')
print(nodes['SHOVEL'])
