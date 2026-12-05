import itertools
import sys


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()


def check(line, ins):
    return all(ch == '?' or ch == ins[i % len(ins)] for i, ch in enumerate(line))


total = 0

for line in lines:
    print('start', line)
    keys = set(line)
    keys.discard('?')

    if not keys:
        total += 1
        continue

    shortest = len(line)
    found = False
    for l in range(len(keys), len(line)):
        seen = set()
        combs = itertools.combinations_with_replacement(keys, l)
        for c in combs:
            if not keys <= set(c):
                continue
            for p in itertools.permutations(c):
                if p in seen:
                    continue
                seen.add(p)
                s = ''.join(p)
                if check(line, s):
                    shortest = l
                    found = True
                    print('+', line, s)
                    break
            if found:
                break
        if found:
            break

    total += shortest

print(total)
