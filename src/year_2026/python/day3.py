from pathlib import Path

def count_squares(inp):
    lines = inp.splitlines()
    N = len(lines)
    assert N == len(lines[0])
    count = 0
    for tly in range(N-1):
        for tlx in range(N-1):
            if lines[tly][tlx] == '#':
                maxsize = min(N-tly, N-tlx)
                for l in range(1, maxsize):
                    if (
                        lines[tly+l][tlx] == '#' and
                        lines[tly][tlx+l] == '#' and
                        lines[tly+l][tlx+l] == '#'
                    ):
                        count += 1
    return count

class Vec:
    def __init__(self, x, y):
        self.x, self.y = x, y

    def __add__(self, v):
        return Vec(self.x+v.x, self.y+v.y)

    def __sub__(self, v):
        return Vec(self.x-v.x, self.y-v.y)

    def __mul__(self, a):
        return Vec(a*self.x, a*self.y)

    def rotate_90_cw(self):
        return Vec(self.y, -self.x)

    def __repr__(self):
        return f'Vec({self.x}, {self.y})'

    def inbounds(self, N):
        if (0 <= self.x < N) and (0 >= self.y > -N):
            return True
        return False

def count_rotated_squares(inp):
    lines = inp.splitlines()
    N = len(lines)
    assert N == len(lines[0])
    count = 0
    for tly in range(N-1):
        for tlx in range(N-1):
            if lines[tly][tlx] == '#':
                for ly in range(N-tly):
                    for lx in range(1, N-tlx):
                        if lines[tly+ly][tlx+lx] == '#':
                            c = Vec(tlx, -tly)
                            v = Vec(lx, -ly)
                            u = c + v.rotate_90_cw()
                            w = v + u

                            if (
                                u.inbounds(N) and w.inbounds(N) and 
                                lines[-u.y][u.x] == '#' and lines[-w.y][w.x] == '#'
                            ):
                                count += 1
                
    return count

if __name__ == '__main__':
    test_inp = """#...#..
.......
..#...#
.......
#...#..
.......
..#...#"""
    assert count_squares(test_inp) == 2

    input_file = Path(__file__).parent.parent / 'inputs/day3.txt'
    inp = input_file.open().read()
    print(f'The number of squares is {count_squares(inp)}')

    test_inp_2 = """#.###
.##.#
##.##
.#.#.
.##.#"""
    assert count_rotated_squares(test_inp_2) == 5

    print(f'The number of squares including rotations in {count_rotated_squares(inp)}')
