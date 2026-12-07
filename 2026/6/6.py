import sys
import itertools

def pathfinder(cs, c0, c1):
    seen = set()
    stk = [(c0, [c0], 0)]
    paths = []
    lens = []
    while stk:
        start, path, plen = stk.pop()
        for sc in cs[start]:
            if sc == c1:
                paths.append(path + [c1])
                lens.append(plen + 1)
                continue
            if sc in seen:
                continue
            seen.add(sc)
            stk.append((sc, path + [sc], plen + 1))

    #return (paths, lens)
    short_path = sorted(paths, key=len)
    return short_path[0], len(short_path[0])

connections = {}
with open(sys.argv[1]) as fh:
    for line in fh:
        line = line.strip()
        node, raw_nodes = line.split('-')
        if node not in connections:
            connections[node] = set()

        nodes = raw_nodes.split(',')
        for n in nodes:
            connections[node].add(n)
            if n not in connections:
                connections[n] = set()
            connections[n].add(node)

print("total nodes:", len(connections.keys()))
# find the corners and store them
corners = []
for node, conn in connections.items():
    if len(conn) == 2:
        print("corner:", node)
        corners.append(node)

paths, lengths = [], []
for pair in itertools.combinations(corners, 2):
    p,l = pathfinder(connections, pair[0], pair[1])
    print("checking pair:", pair, "{", len(p), "} ->\n", p)
    paths.append(p)
    lengths.append(l)

"""
if '2026' in connections:
    print("=== checking 2026 ===")
    for corner in corners:
        p,l = pathfinder(connections, '2026', corner)
        print("checking pair:", ('2026', corner), "{", len(p), "} ->", p)
"""

print(paths)
print(lengths)
