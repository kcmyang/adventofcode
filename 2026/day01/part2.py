import math
import sys
import heapq
from collections import Counter


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()
items = Counter(lines)
minheap = [(count, x) for x, count in items.items()]
heapq.heapify(minheap)
three = heapq.nsmallest(3, minheap)
print(math.prod(int(x) for _, x in three))
