import sys
import functools

def clamp_walkable(curm, curx, cury):
    ret = []
    maxy = len(curm)
    maxx = len(curm[0])

    if (cury + 1) < maxy:
        # down
        if curm[cury + 1][curx] in ['.', 'S']:
            ret.append((curx, cury + 1))
    if (cury - 1) >= 0:
        # up
        if curm[cury - 1][curx] in ['.', 'S']:
            ret.append((curx, cury - 1))
    if (curx + 1) < maxx:
        # right
        if curm[cury][curx + 1] in ['.', 'S']:
            ret.append((curx + 1, cury))
    if (curx - 1) >= 0:
        # left
        if curm[cury][curx - 1] in ['.', 'S']:
            ret.append((curx - 1, cury))
    return ret

def trace_maps(m):
    ret = []
    for n in m:
        start_line = n[1]
        start_pos = [x for x in range(0, len(start_line)) if start_line[x] == '@']
        y = 1
        lens = []
        for pos in start_pos:
            x = pos
            stk = [(x, y, 0)]
            seen = set()
            while stk:
                curx, cury, dist = stk.pop()
                if (curx, cury) in seen:
                    continue
                seen.add((curx, cury))
                for nx, ny in clamp_walkable(n, curx, cury):
                    print(f"found walkable {(nx, ny)} for {(x, y)}")
                    if n[ny][nx] == 'S':
                        print(f"found one: {(nx, ny)}")
                        lens.append(dist + 1)
                        continue
                    else:
                        stk.append((nx, ny, dist + 1))
        ret.append(lens)
    return ret

with open(sys.argv[1]) as fh:
    raw_data = fh.read()

    raw_maps = raw_data.split('\n\n')

    maps = [x.split('\n') for x in raw_maps]

    ret = [sum(x) for x in trace_maps(maps)]
    print(functools.reduce(lambda x, y: x * y, ret))
