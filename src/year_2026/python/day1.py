from pathlib import Path
import operator as op
from itertools import compress, accumulate

INPUT_FILE = Path(__file__).parent.parent / 'inputs/day1.txt'
INP = list(map(int, INPUT_FILE.open().read().splitlines()))

def top_three(inp, reverse=True):
    count = {}
    for i in inp:
        count[i] = count[i] + 1 if i in count else 1
    ordered = list(sorted(count, key=lambda i: count[i], reverse=reverse))
    return ordered[:3]

def prod(inp):
    last_idx = [0 if i<len(inp)-1 else 1 for i in range(len(inp))]
    return next(compress(accumulate(inp, op.mul), last_idx))

if __name__ == '__main__':
    test_inp = [57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76]
    assert set(top_three(test_inp)) == set([76, 57, 43])

    top_3 = top_three(INP)
    print(f"The product of the top three IDs is {prod(top_3)}")

    bottom_3 = top_three(INP, reverse=False)
    print(f"The product of the bottom three IDs is {prod(bottom_3)}")
