import sys


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()

acc = 2026
for line in lines:
    if 'if' in line:
        line += ' else acc'
    exec(line)

print(acc)
