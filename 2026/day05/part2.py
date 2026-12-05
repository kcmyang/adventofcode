import sys


def get_lines() -> list[str]:
    filename = sys.argv[1] if len(sys.argv) > 1 else 'input.txt'
    with open(filename) as f:
        return [line.strip() for line in f]


lines = get_lines()
funcs = []

for button in lines[0].split():
    x = button.strip('[]')
    if x == 'bksp':
        funcs.append(lambda n: n // 10)
    elif x == 'oct':
        funcs.append(lambda n: int(oct(n)[2:]))
    elif x.isdigit():
        # https://docs.python.org/3/faq/programming.html#why-do-lambdas-defined-in-a-loop-with-different-values-all-return-the-same-result
        k = int(x)
        funcs.append(lambda n, k=k: n * 10 + k)
    elif x[0] == '*':
        k = int(x[1:])
        funcs.append(lambda n, k=k: n * k)
    elif x[0] == '/':
        k = int(x[1:])
        funcs.append(lambda n, k=k: n // k)
    elif '>' in x:
        a, b = x.split('->')
        funcs.append(lambda n, a=a, b=b: int(str(n).replace(a, b)))

nums = set([0])

while True:
    nums_next = set()
    for n in nums:
        for func in funcs:
            m = func(n)
            if m < 10000 and m not in nums:
                nums_next.add(m)
    if not nums_next:
        break
    nums |= nums_next

print(sum(nums))
