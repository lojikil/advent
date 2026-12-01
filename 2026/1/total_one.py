import collections
import sys
from functools import reduce

inventory = collections.Counter()
with open(sys.argv[1]) as fh:
    for line in fh:
        cur_id = int(line.strip())
        inventory.update([cur_id])
    print(reduce(lambda x,y: x * y, [x[0] for x in inventory.most_common(3)]))
    si = sorted(list(inventory.items()), key=lambda x: x[1])
    print(reduce(lambda x,y: x * y, [x[0] for x in si[0:3]]))
