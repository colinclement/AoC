from pathlib import Path
from collections import Counter

POSITIONS = 'roygbv'
N = len(POSITIONS)
MAP = {p: i for i, p in enumerate(POSITIONS)}

def distance(inp):
    d = 0
    inp = 'r' + inp
    pos = [MAP[p] for p in inp]
    for a, b in zip(pos[:-1], pos[1:]):
        if a < b:
            d += b - a
        else:
            d += b + N - a
    return d

def max_distance(inp):
    counts = Counter(inp)
    d = 0
    a = MAP['r']
    while counts.total():
        b = a
        checks = N
        while checks > 0:
            checks -= 1
            if counts[POSITIONS[b]] > 0:
                d += b - a if a < b else b + N - a
                counts[POSITIONS[b]] -= 1
                checks = 0
                a = b
            b = (b - 1) % N
    return d

if __name__ == '__main__':
    test_inp_1 = 'roygbv'
    test_inp_2 = 'vbgyor'
    test_inp_3 = 'vvvvvv'
    assert distance(test_inp_1) == 11
    assert distance(test_inp_2) == 30
    assert distance(test_inp_3) == 35

    input_file = Path(__file__).parent.parent / 'inputs/day2.txt'
    inp = input_file.open().read().strip()
    print(f'distance of input program is {distance(inp)}')

    test_inp_4 = 'vrvbvg'
    test_inp_5 = 'groovyyoyo'
    test_inp_6 = 'roygbvroygbvroygbv'
    assert max_distance(test_inp_4) == 33
    assert max_distance(test_inp_5) == 55
    assert max_distance(test_inp_6) == 103

    print(f'maximum distance of input program is {max_distance(inp)}')
