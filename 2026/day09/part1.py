import sys
from typing import Dict, List, Set, Tuple


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


grid = [list(row) for row in get_lines()]
h = len(grid)
w = len(grid[0])

dir_l = (0, -1)
dir_r = (0, 1)
dir_u = (-1, 0)
dir_d = (1, 0)
dirs = [dir_l, dir_r, dir_u, dir_d]

# map from cell type to connecting directions
connecting = {
    '#': [],
    'F': [dir_r, dir_d],
    '7': [dir_l, dir_d],
    'L': [dir_r, dir_u],
    'J': [dir_l, dir_u],
    '-': [dir_l, dir_r],
    '|': [dir_u, dir_d],
    '.': dirs,
}
connecting_reverse = dict((frozenset(v), k) for k, v in connecting.items())

queue: Set[Tuple[int, int]] = set()
# state[r][c] = (dir -> v) where v is 0 if blocked, 1 if connected to a damaged trace, 2 if connected to a full trace
state: List[List[Dict[Tuple[int, int], int]]] = [[dict.fromkeys(dirs, 0) for _ in range(w)] for _ in range(h)]

# initialize queue: all non-# edges, and all . neighbours of non-. cells
# also initialize state for . cells since we're scanning the entire grid
for r in range(h):
    if grid[r][0] == '.':
        queue.add((r, 0))
    if grid[r][w - 1] == '.':
        queue.add((r, w - 1))

for c in range(w):
    if grid[0][c] == '.':
        queue.add((0, c))
    if grid[h - 1][c] == '.':
        queue.add((h - 1, c))

for r, row in enumerate(grid):
    for c, cell in enumerate(row):
        for d in dirs:
            dr, dc = d
            rr = r + dr
            cc = c + dc
            if 0 <= rr < h and 0 <= cc < w:
                cell2 = grid[rr][cc]
                if cell == '.':
                    state[r][c][d] = 0 if (-dr, -dc) not in connecting[cell2] else 1 if cell2 == '.' else 2
                elif cell2 == '.':
                    queue.add((rr, cc))


def print_grid():
    global grid
    for row in grid:
        print(''.join(row))


# work through the queue
while queue:
    worked = False
    queue_next = set()
    # print('* start iter')
    # print_grid()

    for r, c in queue:
        # print('processing', r, c)
        # we can deduce this trace's state if either is true:
        # 1. two known traces connect
        # 2. exactly two neighbours of any type connect
        s = state[r][c]
        known = [d for d in dirs if s[d] == 2]
        damaged = [d for d in dirs if s[d] == 1]
        if len(known) == 2 or len(known) + len(damaged) == 2:
            d1, d2, *_ = known + damaged
            grid[r][c] = connecting_reverse[frozenset({d1, d2})]
            # print('  found neighbours:', d1, grid[r + d1[0]][c + d1[1]], d2, grid[r + d2[0]][c + d2[1]],
            #       '- overwrote to', grid[r][c])
            # push any . neighbours to the queue and update their state
            for dr, dc in dirs:
                rr = r + dr
                cc = c + dc
                if 0 <= rr < h and 0 <= cc < w and grid[rr][cc] == '.':
                    # print('  push next', (rr, cc))
                    queue_next.add((rr, cc))
                    state[rr][cc][(-dr, -dc)] = 0 if (dr, dc) not in connecting[grid[r][c]] else 2
            worked = True
        # if we can't deduce this trace's state, re-queue it
        else:
            # print('  unprocessed')
            queue_next.add((r, c))

    if not worked:
        # print('* no more updates')
        break

    # print('* end iter')
    queue = queue_next

print_grid()

# get printing cost
cost = {'|': 2, '-': 3, 'F': 5, '7': 7, 'L': 11, 'J': 13, '#': 0, '.': 0}
total = 0
for r, row in enumerate(grid):
    for c, cell in enumerate(row):
        total += cost[cell] * (1 + r + 1000 * c)
print(total)
