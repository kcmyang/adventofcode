import sys


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()
s = lines[0].split()[-1]
pstart = int(lines[1].split()[-1])
plen = int(lines[2].split()[-1])

i = 1
while len(s) < pstart + 1 + plen:
    s += s[i - 1:i - 1 + i][::-1]
    i += 1

print(s[pstart - 1:pstart - 1 + plen])
