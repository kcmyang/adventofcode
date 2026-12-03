import sys


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


grid = get_lines()
n = len(grid)

count = 0

for r, row in enumerate(grid):
    for c, cell in enumerate(row):
        if grid[r][c] != '#':
            continue
        for c2 in range(c + 1, n):
            if grid[r][c2] != '#':
                continue
            d = c2 - c
            if r + d < n and grid[r + d][c] == '#' and grid[r + d][c2] == '#':
                count += 1

print(count)
