# we start on red, and then travel to the next point in the program;
# I don't think we need to actually do any manipulation, just calculate
# distances. Naievely, of course, we could just iterate over the ROYGBV
# string, but it should be easier than that, I think

def cost(cur, new):
    # I think there's an even easier method here based on distance, but the
    # table is easy to check & generate
    match (cur, new):
        case ('r', 'r'): return 6
        case ('r', 'o'): return 1
        case ('r', 'y'): return 2
        case ('r', 'g'): return 3
        case ('r', 'b'): return 4
        case ('r', 'v'): return 5
        case ('o', 'r'): return 5
        case ('o', 'o'): return 6
        case ('o', 'y'): return 1
        case ('o', 'g'): return 2
        case ('o', 'b'): return 3
        case ('o', 'v'): return 4
        case ('y', 'r'): return 4
        case ('y', 'o'): return 5
        case ('y', 'y'): return 6
        case ('y', 'g'): return 1
        case ('y', 'b'): return 2
        case ('y', 'v'): return 3
        case ('g', 'r'): return 3
        case ('g', 'o'): return 4
        case ('g', 'y'): return 5
        case ('g', 'g'): return 6
        case ('g', 'b'): return 1
        case ('g', 'v'): return 2
        case ('b', 'r'): return 2
        case ('b', 'o'): return 3
        case ('b', 'y'): return 4
        case ('b', 'g'): return 5
        case ('b', 'b'): return 6
        case ('b', 'v'): return 1
        case ('v', 'r'): return 1
        case ('v', 'o'): return 2
        case ('v', 'y'): return 3
        case ('v', 'g'): return 4
        case ('v', 'b'): return 5
        case ('v', 'v'): return 6

programs = [
    "obbvb",
    "roygbv",
    "vbgyor",
    "vvvvvv"
    "rybryb",
    "vrvbvg",
    "groovyyoyo",
    "roygbvroygbvroygbv"
]

with open('input.txt') as fh:
    programs.append(fh.read().strip())

for program in programs:
    start = 'r'
    cur = 0
    for np in program:
        cur += cost(start, np)
        start = np
    print(f"cost of {program} is {cur}")

print("\n=====\n\npart 2")

sort_key = lambda x: cost('r', x)

for program in programs:
    start = 'r'
    new_program = sorted(program, key=sort_key, reverse=True)
    cur = 0
    for np in new_program:
        cur += cost(start, np)
        start = np
    print(f"part 2 cost of {program} is {cur}")
