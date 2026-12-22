#!/usr/bin/env python3
"""usage: compare_faces.py REALFORM        e.g.  compare_faces.py F4_s

Compares the faces the lazy checker works with (sets of pairwise
non-separated vertices, printed by  run2.sh REALFORM faces  from
tables/NAME.t2) with the face table that atlas prints (tables/NAME.tables,
written by  run.sh REALFORM ...).  Vertices are matched by their coordinates.
"""
import os, re, subprocess, sys
from fractions import Fraction

def main():
    if len(sys.argv) != 2: sys.exit(__doc__)
    here = os.path.dirname(os.path.abspath(__file__))
    name = re.sub(r"[^A-Za-z0-9_]", "_", sys.argv[1])
    out = subprocess.run([os.path.join(here, "run2.sh"), sys.argv[1], "faces"],
                         capture_output=True, text=True, check=True).stdout.split("\n")
    def verts(path):   # the vertices as rational vectors: the two files may use different denominators
        d = [int(l.split()[1]) for l in open(path) if l.startswith("D ")][0]
        return [tuple(Fraction(int(c), d) for c in l.split()[1:]) for l in open(path) if l.startswith("V ")]
    tab = os.path.join(here, "tables", name + ".tables")
    v2 = verts(os.path.join(here, "tables", name + ".t2")); v1 = verts(tab)
    f1 = [tuple(map(int, l.split()[1:])) for l in open(tab) if l.startswith("F ")]
    mine = set(frozenset(v2[int(i)] for i in l.split()) for l in out if l and not l.startswith("count"))
    theirs = set(frozenset(v1[i] for i in f) for f in f1)
    print("%s: %d faces from adjacency, %d in the atlas face table: %s"
          % (sys.argv[1], len(mine), len(theirs), "IDENTICAL" if mine == theirs else "DIFFERENT"))
    sys.exit(0 if mine == theirs else 1)

if __name__ == "__main__":
    main()
