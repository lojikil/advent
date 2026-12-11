import sys
import re

# this would be a fun one to build constraints for and find the search space for
# instead of brute forcing

expr_re = re.compile("acc = (acc|-?\d+)\s+(\+|-)\s+(acc|-?\d+)( if acc (>|<) (.+))?")

def vm_eval(a, o0, op, o1):
    l0 = 0
    l1 = 0
    if o0 == "acc":
        l0 = a
        l1 = int(o1)
    else:
        l1 = a
        l0 = int(o0)

    if op == '+':
        return l0 + l1
    else:
        return l0 - l1

with open(sys.argv[1]) as fh:
    acc = 412
    for line in fh:
        line = line.strip()
        #print("executing: ", line)
        m = expr_re.match(line)
        results = m.groups()
        op0 = results[0]
        oper = results[1].strip()
        op1 = results[2]
        #print("will eval: ", op0, oper, op1)
        if "if" in line:
            op2 = int(results[5])
            oper2 = results[4].strip()
            #print("oper2: '", oper2, "'")
            #print("oper2 == <?", oper2 == '<')
            if (oper2 == '<') and (acc < op2):
                #print("acc < ", op2, "?", acc < op2)
                acc = vm_eval(acc, op0, oper, op1)
            elif (oper2 == '>') and (acc > op2):
                #print("acc > ", op2, "?", acc > op2)
                acc = vm_eval(acc, op0, oper, op1)
        else:
            acc = vm_eval(acc, op0, oper, op1)
    print(acc)

# for part 2, maybe just brute force over (-10_000, 10_000)
# also, refactor the above into a parse & micro execute method
