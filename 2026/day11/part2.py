import re
import sys


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()


def get_f(ins):
    '''
    f: apply instruction to entire segment
    '''
    if m := re.match(r'acc = acc \+ ([\d-]+)', ins):
        return lambda seg, k=int(m.group(1)): (seg[0] - k, seg[1] - k)
    if m := re.match(r'acc = ([\d-]+) \- acc', ins):
        return lambda seg, k=int(m.group(1)): (k - seg[1], k - seg[0])
    raise Exception('bruh ' + ins)


def get_c(cond):
    '''
    c: partition segment by condition (true, false)
    '''
    k = int(cond.split()[-1])

    def c(segment):
        l, r = segment
        if '>' in cond:
            if l > k:
                return segment, None
            if r <= k:
                return None, segment
            return (k + 1, r), (l, k)
        elif '<' in cond:
            if r < k:
                return segment, None
            if l >= k:
                return None, segment
            return (l, k - 1), (k, r)
        else:
            raise Exception('bruh 2')

    return c


def simplify_segments(segments):
    out = segments[:1]
    for segment in segments[1:]:
        if segment[0] == out[-1][1] + 1:
            out[-1] = (out[-1][0], segment[1])
        else:
            out.append(segment)
    return out


def sum_segment_length(segments):
    return sum(r - l + 1 for l, r in segments)


segments = [(2026, 2026)]

for line in lines[::-1]:
    print(line, '->', sum_segment_length(segments))
    ins, *rest = line.split(' if ')
    f = get_f(ins)

    if not rest:
        segments = simplify_segments(sorted(map(f, segments)))
        continue

    c = get_c(rest[0])
    skip = [p2 for _, p2 in map(c, segments)]  # if we skip this instruction
    apply = [p1 for p1, _ in map(c, map(f, segments))]  # if we apply this instruction
    segments = simplify_segments(sorted(filter(None, skip + apply)))

print(sum_segment_length(segments))
