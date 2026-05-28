import glob
import os.path

def names(path):
    prenames = open(path).read().split()
    for prename in prenames:
        prename = (prename
            .replace('(', ' ')
            .replace(')', ' ')
            .replace('[', ' ')
            .replace(']', ' ')
            .replace('{', ' ')
            .replace('}', ' ')
            .replace(':', ' ')
            .replace('.', ' ')
            .replace(',', ' ')
            .replace('#', ' ')
        )
        for name in prename.split():
            yield name


def trunc(name,t):
    name = list(bytes(name, 'utf8'))
    for i in range(t,len(name)):
        j = i % t
        k = 4 * (i // t) + 1
        name[j] = (name[j] ^ (name[i] * k)) % 256
    return bytes(name[:t])

def trunc2(name,t):
    name = list(bytes(name, 'utf8'))
    h = 0
    m = 0x102040503050701
    mask = (1 << (8*t)) - 1
    for b in name:
        h = (h << 17) ^ (h >> 41) ^ (b * m) 
        h &= 0xFFFFFFFFFFFFFFFF
    h &= mask
    for i in range(min(t,len(name))):
        name[i] = h & 255
        h = h >> 8
    return bytes(name[:t])

def truncstats(names,t=999):
    maxcol = -1
    table = {}
    worst = ''
    for name in names:
        tname = trunc(name,t)
        if tname in table:
            table[tname].add(name)
        else:
            table[tname] = { name }
        tcol = len(table[tname]) - 1
        if tcol > maxcol:
            maxcol = tcol
            worst = tname
    print("   ", t, '\tuni:', len(table), 'col:',  maxcol, worst, table[worst])

def stats(path,ns=None):
    print(path, "->")
    n = ns if ns else list(names(path))
    truncstats(n, 99)
    truncstats(n, 16)
    truncstats(n, 8 )
    truncstats(n, 7 )
    truncstats(n, 6 )
    truncstats(n, 5 )
    truncstats(n, 4 )
    truncstats(n, 3 )
    truncstats(n, 2 )
    truncstats(n, 1 )

def dirstats(dirpath):
    allnames = []
    for path in glob.glob(os.path.join(dirpath, '*')):
        ns = list(names(path))
        stats(path,ns)
        allnames.extend(ns)
    stats(dirpath,allnames)

