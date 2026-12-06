import sys
import networkx as nx


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()
g = nx.Graph()

for line in lines:
    l, rr = line.split('-')
    for r in rr.split(','):
        g.add_edge(l, r)

# abuse library
print(g)
print(nx.center(g))
