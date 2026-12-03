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
        # Let d = dr + dc = grid distance from one corner to the next.
        # The corner offsets are (clockwise): (0, 0), (dr, dc), (dr + dc, dc - dr), (dc, -dr).
        # So d <= n - 1 - r.
        maxd = n - 1 - r
        for d in range(1, maxd + 1):
            # normal square
            if all(0 <= r + t0 < n and 0 <= c + t1 < n and grid[r + t0][c + t1] == '#'
                   for t0, t1 in [(0, d), (d, d), (d, 0)]):
                # print(r, c, d)
                count += 1
            # rotated squares
            for dc in range(min(d - 1, n - c - 1), 0, -1):
                dr = d - dc
                offsets = [(dr, dc), (dr + dc, dc - dr), (dc, -dr)]
                # print(r, c, 'd', d, 'dc', dc, offsets)
                if all(0 <= r + t0 < n and 0 <= c + t1 < n and grid[r + t0][c + t1] == '#' for t0, t1 in offsets):
                    # print('+')
                    count += 1

print(count)
