import sys
import itertools

DISP="DISP"
MULT="MULT"
DIVD="DIVD"
CHNG="CHNG"
OCTL="OCTL"
BKSP="BKSP"

def find_display_commands(bp):
    ret = []
    for b in bp:
        if b[0] == "DISP":
            ret.append(b)
    return ret

def parse_commands(c):
    ret = []
    for rawc in c:
        rawc = rawc.replace("[","").replace("]","")
        print(f"rawc: {rawc}")
        if rawc == "oct":
            ret.append((OCTL,))
        elif rawc == "bksp":
            ret.append((BKSP,))
        elif rawc[0] == '/':
            ret.append((DIVD, int(rawc[1:])))
        elif rawc[0] == '*':
            ret.append((MULT, int(rawc[1:])))
        elif "->" in rawc:
            ret.append((CHNG, rawc[0], rawc[3]))
        else:
            ret.append((DISP, int(rawc)))
    print(f"parsed: {ret}")
    return ret

def str_of_buttons(bp):
    ret = []
    for b in bp:
        match b[0]:
            case "DISP":
                ret.append(f"[{b[1]}]")
            case "DIVD":
                ret.append(f"[/{b[1]}]")
            case "MULT":
                ret.append(f"[*{b[1]}]")
            case "CHNG":
                ret.append(f"[{b[1]}->{b[2]}]")
            case "OCTL":
                ret.append(f"[oct]")
            case "BKSP":
                ret.append("[bksp]")
    return "".join(ret)

def microx_button(b, c):
    inst = b[0]
    accum = c
    match inst:
        case "DISP":
            if accum == 0:
                accum = b[1]
            else:
                accum = int(f"{accum}{b[1]}")
        case "MULT":
            accum *= b[1]
        case "DIVD":
            accum = accum // b[1]
        case "CHNG":
            tmp = str(accum).replace(b[1], b[2])
            accum = int(tmp)
        case "OCTL":
            accum = int("%o" % accum)
        case "BKSP":
            tmp = str(accum)
            if len(tmp) == 1:
                accum = 0
            else:
                accum = int(tmp[0:-1])

    if accum < 10_000:
        return accum
    else:
        return c

def eval_buttons(bp):
    accum = 0
    for b in bp:
        #print(f"evaluating: {b}")
        inst = b[0]
        match inst:
            case "DISP":
                if accum == 0:
                    accum = b[1]
                else:
                    accum = int(f"{accum}{b[1]}")
            case "MULT":
                accum *= b[1]
            case "DIVD":
                accum = accum // b[1]
            case "CHNG":
                tmp = str(accum).replace(b[1], b[2])
                accum = int(tmp)
            case "OCTL":
                accum = int("%o" % accum)
            case "BKSP":
                tmp = str(accum)
                if len(tmp) == 1:
                    accum = 0
                else:
                    accum = int(tmp[0:-1])
    print(f"{accum}: {str_of_buttons(bp)}")
    return accum

def part2(cs):
    stk = [0]
    seen = set()
    while stk:
        va = stk.pop()
        if va in seen:
            continue
        seen.add(va)
        for c in cs:
            res = microx_button(c, va)
            if res in seen:
                continue
            stk.append(res)
    return sum(seen)

with open(sys.argv[1]) as fh:
    data = fh.read().strip()
    raw_cmds = data.split(" ")
    cmds = parse_commands(raw_cmds)
    seen = set()
    # NOTE: I run into this almost every year
    # basically what I think of as permutations is product,
    # and I need the product of all sizes. The below was a lotta
    # fighting to remember that
    allthrees = (list(itertools.product(cmds, repeat=1)) +
                 list(itertools.product(cmds, repeat=2)) +
                 list(itertools.product(cmds, repeat=3)))
    #allthrees = itertools.combinations_with_replacement(cmds, 3)
    #allthrees = list(itertools.combinations_with_replacement(cmds, 1))
    #allthrees.extend(list(itertools.combinations_with_replacement(cmds, 2)))
    #allthrees.extend(list(itertools.combinations_with_replacement(cmds, 3)))
    """
    disps = [x for x in cmds if x[0] == "DISP"]
    allthrees = []
    for d in disps:
        allthrees.extend([[d]])
        for g in itertools.permutations(cmds, 1):
            allthrees.append([d] + list(g))

        for g in itertools.permutations(cmds, 2):
            allthrees.append([d] + list(g))
    """
    print(allthrees)
    cnt = 0
    for a in list(allthrees):
        cnt = eval_buttons(a)
        seen.add(cnt)
    cnt = sum(seen)
    print(f"part 1: {cnt}")
    print(f"part 2: {part2(cmds)}")
