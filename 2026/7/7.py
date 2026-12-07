import re
import sys
from dataclasses import dataclass

exact_re = re.compile("([A-Z0-9]+) is at (.*)")
relative_re = re.compile("([A-Z0-9]+) is (.*?) from ([A-Z0-9]+)")
between_re = re.compile("([A-Z0-9]+) is between ([A-Z0-9]+) and ([A-Z0-9]+)")

@dataclass
class ExactMatch:
    nodename : str
    loc_x: int
    loc_y: int

@dataclass
class RelativeMatch:
    nodename : str
    rel_x : int
    rel_y : int
    relative : str

@dataclass
class BetweenMatch:
    nodename : str
    between_left : str
    between_right: str

def concretize(o, name):
    seen = {}
    stk = [name]
    while stk:
        node = stk.pop()
        if node in seen:
            continue
        if type(o[node]) is ExactMatch:
            seen[node] = o[node]
        elif type(o[node]) is RelativeMatch:
            obj = o[node]
            if obj.relative in seen:
                rel_obj = seen[obj.relative]
                new_obj = ExactMatch(node, rel_obj.loc_x + obj.rel_x, rel_obj.loc_y + obj.rel_y)
                seen[node] = new_obj
            else:
                stk.insert(0, obj.relative)
                stk.insert(1, node)
        elif type(o[node]) is BetweenMatch:
            obj = o[node]
            left = obj.between_left
            right = obj.between_right
            if left in seen and right in seen:
                lobj = seen[left]
                robj = seen[right]
                delta_x = lobj.loc_x - robj.loc_x
                delta_y = lobj.loc_y - robj.loc_y
                new_obj = ExactMatch(node,
                                     robj.loc_x + (delta_x // 2),
                                     robj.loc_y + (delta_y // 2))
                seen[node] = new_obj
            else:
                stk.insert(0, obj.between_left)
                stk.insert(1, obj.between_right)
                stk.insert(2, node)

    return seen[name]

objects = {}
with open(sys.argv[1]) as fh:
    for line in fh:
        line = line.strip()
        if m := exact_re.match(line):
            print("got exact match for", m.groups())
            name, raw_loc = m.groups()
            locx, locy = [int(x) for x in raw_loc.split(',')]
            objects[name] = ExactMatch(name, locx, locy)
        elif m := relative_re.match(line):
            print("got relative match for", m.groups())
            name, raw_loc, rel = m.groups()
            locx, locy = [int(x) for x in raw_loc.split(',')]
            objects[name] = RelativeMatch(name, locx, locy, rel)
        elif m := between_re.match(line):
            print("got between match for", m.groups())
            name, left_rel, right_rel = m.groups()
            objects[name] = BetweenMatch(name, left_rel, right_rel)

print(objects["SHOVEL"])
print("part1: ", concretize(objects, "SHOVEL"))
print("part2: ", concretize(objects, "X"))
