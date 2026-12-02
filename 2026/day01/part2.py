import math
import sys
from collections import Counter


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()
items = Counter(lines)
for x in items:
    items[x] *= -1
three = [x for x, _ in items.most_common(3)]
print(math.prod(int(x) for x in three))
