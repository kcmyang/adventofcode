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
halves = dict()  # u/v/w -> [u, v, w] -- u is halfway between v and w

for line in lines:
    if m := re.fullmatch(r'(.+) is at (\d+),(\d+)', line):
        u, x, y = list(m.groups())
        nodes[u] = (int(x), int(y))
    elif m := re.fullmatch(r'(.+) is ([+-]\d+),([+-]\d+) from (.+)', line):
        u, dx, dy, v = list(m.groups())
        offsets[u] = (v, int(dx), int(dy))
        offsets[v] = (u, -int(dx), -int(dy))
    elif m := re.fullmatch(r'(.+) is between (.+) and (.+)', line):
        l = list(m.groups())
        u, v, w = l
        halves[u] = l
        halves[v] = l
        halves[w] = l

seen = set(nodes.keys())


def dig(u: str):
    global nodes, offsets, halves, seen
    print('dig', u)
    if u in seen:
        print('  seen', u, 'is known?', u in nodes)
        return
    seen.add(u)
    if u in offsets:
        v, dx, dy = offsets[u]
        if v not in seen: dig(v)
        x, y = nodes[v]
        nodes[u] = x + dx, y + dy
        print('  calculated', u, 'from offset from', v)
    elif u in halves:
        t, v, w = halves[u]
        if u == t:
            if v not in seen: dig(v)
            if w not in seen: dig(w)
            x0, y0 = nodes[v]
            x1, y1 = nodes[w]
            nodes[u] = (x0 + x1) // 2, (y0 + y1) // 2
            print('  calculated', u, 'from', v, 'and', w)
        elif u == v:
            if t not in seen: dig(t)
            if w not in seen: dig(w)
            x0, y0 = nodes[t]
            x1, y1 = nodes[w]
            nodes[u] = x0 - (x1 - x0), y0 - (y1 - y0)
            print('  calculated', u, 'from', t, 'and', w)
        elif u == w:
            if t not in seen: dig(t)
            if v not in seen: dig(v)
            x0, y0 = nodes[t]
            x1, y1 = nodes[v]
            nodes[u] = x0 - (x1 - x0), y0 - (y1 - y0)
            print('  calculated', u, 'from', t, 'and', v)
    else:
        raise Exception("we're cooked")


dig('X')
print(nodes['X'])
