def stretch(seed, pstart, plen):
    ptl = pstart + plen
    buffer = list(seed)
    idx = 1
    offset = 0
    while len(buffer) <= ptl:
        tmp = []
        tidx = idx
        toffset = offset
        while (toffset - offset) < tidx:
            tmp.append(buffer[toffset])
            toffset += 1
        tmp.reverse()
        buffer.extend(tmp)
        idx += 1
        offset += 1
    return buffer[pstart - 1:(pstart + plen) - 1]

passw = stretch("abcde", 60, 8)
print("test 1:", "".join(passw))
part1 = stretch("swbchgpd", 1267, 16)
print("part 1: ", "".join(part1))
passw2 = stretch("abcde", 100000000000060, 8)
print("test 2: ", "".join(passw2))
