#!/usr/bin/env python3
"""Splits a table file into a head and many small parts, or checks such a split.

  shards.py split TABLE DIR SLICES   writes DIR/head (the lines D, R, A, V) and
                                     DIR/NNNNNN.kgb, each with at most SLICES
                                     lambdas; a KGB element whose lambdas fall
                                     into several parts has its X line repeated
  shards.py check TABLE DIR          checks that the parts, read in order, hold
                                     exactly the X and L lines of TABLE

  shards.py resplit DIR PART SLICES  replaces the part DIR/PART.kgb by
                                     DIR/PART_NNN.kgb with at most SLICES
                                     lambdas each (the old file is kept as
                                     DIR/PART.kgb.split); for parts that take
                                     too long to run in one piece

The parts are tables in their own right:  fpp2 lazy DIR/head DIR/NNNNNN.kgb .
By the theorem fast2_parts the union of their results is the result for the
whole table.
"""
import os, sys

def split(table, d, m):
    os.makedirs(d, exist_ok=True)
    head = open(os.path.join(d, "head"), "w")
    part = None; k = 0; n = 0; xline = None; npart = 0
    for ln in open(table):
        t = ln[:2]
        if t == "X ":
            xline = ln; continue
        if t == "L ":
            if part is None or n >= m:
                if part: part.close()
                part = open(os.path.join(d, "%06d.kgb" % npart), "w"); npart += 1; n = 0; lastx = None
            if lastx is not xline:
                part.write(xline); lastx = xline
            part.write(ln); n += 1; k += 1
        elif t in ("D ", "R ", "A ", "V "):
            head.write(ln)
    if part: part.close()
    head.close()
    print("%s: %d parts, %d lambdas" % (d, npart, k))

def resplit(d, name, m):
    src = os.path.join(d, name + ".kgb")
    part = None; n = 0; k = 0; x = None; lastx = None
    for ln in open(src):
        t = ln[:2]
        if t == "X ":
            x = ln; continue
        if t != "L ": sys.exit("unexpected line in %s" % src)
        if part is None or n >= m:
            if part: part.close()
            part = open(os.path.join(d, "%s_%03d.kgb" % (name, k)), "w"); k += 1; n = 0; lastx = None
        if lastx is not x:
            part.write(x); lastx = x
        part.write(ln); n += 1
    if part: part.close()
    os.rename(src, src + ".split")
    print("%s: %d parts" % (src, k))

def check(table, d):
    def orig():
        x = None
        for ln in open(table):
            if ln[:2] == "X ": x = ln
            elif ln[:2] == "L ": yield (x, ln)
    def parts():
        for f in sorted(os.listdir(d)):
            if not f.endswith(".kgb"): continue
            x = None
            for ln in open(os.path.join(d, f)):
                if ln[:2] == "X ": x = ln
                elif ln[:2] == "L ": yield (x, ln)
                else: sys.exit("unexpected line in %s" % f)
    a = orig(); b = parts(); n = 0
    while True:
        u = next(a, None); v = next(b, None)
        if u != v: sys.exit("the parts differ from the table at lambda %d" % n)
        if u is None: break
        n += 1
    h = [ln for ln in open(table) if ln[:2] in ("D ", "R ", "A ", "V ")]
    if h != open(os.path.join(d, "head")).readlines(): sys.exit("the head differs from the table")
    print("ok: %d lambdas" % n)

if __name__ == "__main__":
    if len(sys.argv) == 5 and sys.argv[1] == "split": split(sys.argv[2], sys.argv[3], int(sys.argv[4]))
    elif len(sys.argv) == 4 and sys.argv[1] == "check": check(sys.argv[2], sys.argv[3])
    elif len(sys.argv) == 5 and sys.argv[1] == "resplit": resplit(sys.argv[2], sys.argv[3], int(sys.argv[4]))
    else: sys.exit(__doc__)
