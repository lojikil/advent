import sys

def clamp_p(y, x, i, mx, my):
    if (y + i) < my and (x + i) < mx:
        return True
    return False

def square(m, y, x, size):
    nx = x + size
    ny = y + size
    return m[y][nx] == '#' and m[ny][x] == '#' and m[ny][nx] == '#'

def walk(m, max_x, max_y):
    # NOTE the simpliest method i can quickly think of is:
    # for each square of size N (where N is 1 .. m < (x, y)), check if
    # there is an `#` N spaces away in both x & y, and then, if so, check
    # that the x & y converge. you can generate the 4 points and be done
    #
    # there's also a heuristic that if they're close to the edges, you
    # don't have to check certain sizes (e.g. if N is 3 and the current
    # tree you're checking is 2 away from the edge, stop
    cnt = 0
    for y in range(0, max_y):
        for x in range(0, max_x):
            for i in range(1, max_x): # XXX I suspect this can be smaller
                if m[y][x] != '#':
                    continue
                if not clamp_p(y, x, i, max_x, max_y):
                    break
                #print(f"testing: {y} {x} {i}")
                if square(m, y, x, i):
                    #print(f"hit: {y} {x} {i}")
                    cnt += 1
    return cnt

with open(sys.argv[1]) as fh:
    our_x = 0
    our_y = 0
    m = []
    for line in fh:
        line = line.strip()
        if our_x == 0:
            our_x = len(line)
        m.append(line)
    our_y = len(m)
    print(walk(m, our_x, our_y))
