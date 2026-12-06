import sys
import networkx as nx
import cv2
import numpy as np
from collections import deque

is_input = len(sys.argv) <= 1

anchors = ['1', '2', '3']
anchor_coords = [(11, 20), (10, 22), (12, 20)] if not is_input else [(47, 30), (29, 59), (56, 35)]
target = '7' if not is_input else '2026'


def get_lines() -> list[str]:
    filename = sys.argv[1] if not is_input else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


# build graph
lines = get_lines()
g = nx.Graph()

for line in lines:
    l, rr = line.split('-')
    for r in rr.split(','):
        g.add_edge(l, r)

# abuse library: compute center and corners of graph
[center] = nx.center(g)
sp = dict(nx.all_pairs_shortest_path_length(g))
ecc = nx.eccentricity(g, sp=sp)
e_max = max(ecc.values())
corners = [k for k, v in ecc.items() if v == e_max]

# arbitrarily arrange corners clockwise
nw = corners[0]
_, se = max((sp[nw][c], c) for c in corners[1:])
ne, sw = set(corners) - set([nw, se])
corners = [nw, ne, se, sw]

# embed the graph in the plane with center at (0, 0)
embedding = dict.fromkeys(g.nodes)
embedding[center] = (0, 0)

seen = set([center])
queue = deque([center])
while queue:
    u = queue.popleft()
    d0 = [sp[u][c] for c in corners]
    x0, y0 = embedding[u]
    for v in g.neighbors(u):
        if v in seen:
            continue
        # check which corners v is closer to than u is
        d = [sp[v][c] for c in corners]
        closer = [dd < dd0 for dd, dd0 in zip(d, d0)]
        match closer:
            case True, True, False, False:  # up
                embedding[v] = (x0, y0 + 1)
            case False, True, True, False:  # right
                embedding[v] = (x0 + 1, y0)
            case False, False, True, True:  # down
                embedding[v] = (x0, y0 - 1)
            case True, False, False, True:  # left
                embedding[v] = (x0 - 1, y0)
            case _:
                print("we're cooked")
        seen.add(v)
        queue.append(v)

# abuse a second library: compute the affine transformation from our embedding to the
# desired coordinates, then apply it to the target point
src = np.float32([embedding[a] for a in anchors])
dst = np.float32(anchor_coords)
transform = cv2.getAffineTransform(src, dst)
out = transform @ np.float32([*embedding[target], 1])
print(f'{int(out[0])},{int(out[1])}')
