import sys


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()
barcode = ''.join(lines)
n = len(barcode)


def check(p):
    '''
    Check a prefix of length p as a possible cover of the barcode.
    '''
    global barcode
    global n
    for i in range(p):
        last = ''
        for j in range(i, n, p):
            if barcode[j] == '?':
                continue
            if last and barcode[j] != last:
                print(f'mismatch p {p} i {i} ({barcode[i]}) j {j} ({barcode[j]})')
                return False
            last = barcode[j]
    return True


start = len(set(barcode) - set('?'))
for p in range(start, len(barcode)):
    if check(p):
        print(p)
        break
