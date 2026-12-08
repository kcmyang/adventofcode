import sys


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()
s = lines[0].split()[-1]
pstart = int(lines[1].split()[-1]) + 100000000000000
plen = int(lines[2].split()[-1])

target = pstart + 1 + plen
# check how many iters we need
i = 0
l = len(s)
while l < target:
    i += 1
    l += i

print('need iters:', i)

# build the string until we have the chunk we need.
# we're assuming the password is completely contained within one chunk
chunk_end = 2 * i - 1  # exclusive
j = 0
while len(s) < chunk_end:
    j += 1
    s += s[j - 1:j - 1 + j][::-1]
    if j & 0xff == 0xa0:
        print('computing iter', j)

# extract the chunk, then extract the password from the flipped chunk
chunk = s[i - 1:i - 1 + i][::-1]
offset = l - i
print(chunk[pstart - 1 - offset:pstart - 1 + plen - offset])
