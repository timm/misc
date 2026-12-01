#!/usr/bin/env python3
"""
tree: regression trees and forests over rows discretized once.
(c) 2026, Tim Menzies <timm@ieee.org>, MIT license
Kernel (csv, Tab, Num/Sym, disty) trimmed from ezr-py/xai.py;
bottom-up `merges` from noml/src/how.py.

USAGE: python3 tree.py [--key=val ...]

OPTIONS:
  --file   data file            = $MOOT/optimize/misc/auto93.csv
  --seed   random seed          = 1
  --bins   initial bins/column  = 16
  --eps    merge: mus this near = 0.35
  --leaf   tree min leaf rows   = 3
  --maxd   tree max depth       = 8
  --trees  trees per forest     = 20

Design: a Row holds `raw` (the csv cells) and `cooked` (the same
cells, numerics replaced by bin ids) and `y` (its disty).
`discretize` runs once, before any tree: chop each numeric x
column into --bins small bins, then merge neighbours bottom-up
while either is too small or their y means are too close to tell
apart. After that no Tree sees a number: every split is
"cooked[at] == v", one code path for Num and Sym. So a Forest is
cheap: --trees Trees on bootstrap samples of the same cooked
rows; no re-binning, no sorting, no new tables.
"""
import os, re, sys, random
from math import exp
from types import SimpleNamespace as o
from collections.abc import Iterator
TINY = 1e-32
MOOT = os.environ.get("MOOT") or os.path.expanduser("~/gits/moot")

#-- kernel (from xai.py) ----------------------------------------
def thing(s) -> int|float|bool|str:
  if (s[1:] if s[:1]=="-" else s).isdigit(): return int(s)
  try: return float(s)
  except ValueError: return s=="True" or (s!="False" and s)

def settings(doc) -> o:
  pat = r"--(\w+)\s+[^=\n]*=\s*(\S+)"
  return o(**{k: thing(v) for k,v in re.findall(pat, doc)})

def csv(file) -> Iterator[list]:
  file = os.path.expanduser(file.replace("$MOOT", MOOT, 1))
  with open(file, encoding="utf-8") as f:
    for line in f:
      row = [x.strip() for x in line.split(",")]
      if "".join(row): yield [thing(x) for x in row]

Sym = dict
def Num(n=0, mu=0, m2=0) -> tuple: return (n, mu, m2)
def is_sym(i) -> bool: return isinstance(i, dict)
def sd(num: tuple) -> float: n,_,m2=num; return 0 if n<2 else (max(0,m2)/(n-1))**.5

def count(sym: dict, v, inc=1) -> dict:
  if (c := sym.get(v,0) + inc) > 0: sym[v] = c
  else: sym.pop(v, None)
  return sym

def welford(num: tuple, v, inc=1) -> tuple:
  n, mu, m2 = num
  if (n := n + inc) <= 0: return Num()
  d = v - mu; mu += inc * d / n
  return (n, mu, m2 + inc * d * (v - mu))

def add(col: tuple|dict, v, inc=1) -> tuple|dict:
  if v == "?": return col
  return (count if is_sym(col) else welford)(col, v, inc=inc)

def adds(src, col=None) -> tuple|dict:
  col = Num() if col is None else col
  for v in src: col = add(col, v)
  return col

def mix(i: tuple, j: tuple, inc=1) -> tuple:
  "Merge two Nums; inc=-1 subtracts j from i"
  (ni, mui, m2i), (nj, muj, m2j) = i, j
  n = ni + inc * nj
  if n <= 0: return Num()
  d  = muj - mui
  mu = (ni * mui + inc * nj * muj) / n
  m2 = m2i + inc * m2j + inc * d * d * ni * nj / n
  return Num(n, mu, max(0, m2))  # subtraction can underflow m2

def Row(raw: list) -> o:
  "raw = cells as read; cooked = same, numerics as bin ids"
  return o(raw=raw, cooked=raw[:], y=None)

def Tab(src) -> o:
  def init(names):
    cols,x,y,goal={},[],[],{}
    for at, s in enumerate(names):
      cols[at] = Num() if s[0].isupper() else Sym()
      if s[-1] == "X": continue
      if s[-1] in "+-": y += [at]; goal[at] = s[-1]=="+"
      else:             x += [at]
    return o(names=names,cols=cols,x=x,y=y,goal=goal,rows=[],bins={})

  src = iter(src)
  tbl = init(next(src))
  for raw in src:
    tbl.rows += [Row(raw)]
    for at in tbl.cols: tbl.cols[at] = add(tbl.cols[at], raw[at])
  return tbl

def norm(num: tuple, v) -> float|str:
  if v == "?": return v
  z = (v - num[1]) / (sd(num) + TINY)
  return 1 / (1 + exp(-1.7 * max(-3, min(3, z))))

def minkowski(vals, p=2) -> float:
  tot = nn = 0
  for v in vals: tot += v**p; nn += 1
  return (tot / (nn or 1)) ** (1/p)

def disty(tbl: o, row: o) -> float:
  return minkowski(abs(norm(tbl.cols[a], row.raw[a]) - tbl.goal[a])
                   for a in tbl.y if row.raw[a] != "?")

#-- bins --------------------------------------------------------
# A bin is o(lo, hi, y): an x range and a Num of the y seen there.
# Bottom-up: start with many small bins, keep merging neighbours.

def merged(a: o, b: o, small: float, eps: float) -> o|None:
  "a+b if either is too small or their y means are too close"
  if (a.y[0] < small or b.y[0] < small
      or abs(a.y[1] - b.y[1]) < eps):
    return o(lo=a.lo, hi=b.hi, y=mix(a.y, b.y))

def merges(b4: list, small: float, eps: float) -> list:
  "One left-to-right pass of pairwise merges; repeat till stable"
  j, now = 0, []
  while j < len(b4):
    a = b4[j]
    if j < len(b4) - 1 and (c := merged(a, b4[j+1], small, eps)):
      a, j = c, j + 1
    now += [a]
    j += 1
  return b4 if len(b4) == len(now) else merges(now, small, eps)

def cook(tbl: o, at: int, x) -> int|str:
  "Raw cell -> bin id; syms and ? pass through"
  if x == "?" or at not in tbl.bins: return x
  bins = tbl.bins[at]
  return next((j for j,b in enumerate(bins) if x <= b.hi), len(bins)-1)

def cookRow(tbl: o, row: o) -> o:
  "Fill row.y and row.cooked from the bins already found"
  row.y = disty(tbl, row)
  for at in tbl.bins: row.cooked[at] = cook(tbl, at, row.raw[at])
  return row

def discretize(tbl: o, rows: list) -> None:
  "Once, before any Tree: bin each Num x column, cook the rows"
  for r in rows: r.y = disty(tbl, r)
  eps = the.eps * sd(adds(r.y for r in rows))
  for at in tbl.x:
    if is_sym(col := tbl.cols[at]): continue
    d = {}
    for r in rows:
      if (x := r.raw[at]) != "?":
        k = int(the.bins * norm(col, x))
        b = d[k] = d.get(k) or o(lo=x, hi=x, y=Num())
        b.lo, b.hi, b.y = min(x,b.lo), max(x,b.hi), add(b.y, r.y)
    n = sum(b.y[0] for b in d.values())
    tbl.bins[at] = merges(sorted(d.values(), key=lambda b: b.lo),
                          n / the.bins, eps)
  for r in rows: cookRow(tbl, r)

#-- tree --------------------------------------------------------
# Everything is discrete here: a cut is (at, v), meaning
# "cooked[at] == v" (? goes yes). No Num/Sym branches. Rows must
# be cooked first (see discretize); tbl is read-only from here.

def cuts(tbl: o, rows: list) -> Iterator[tuple]:
  "Yield (cost, at, v): size-weighted sd of v's rows vs the rest"
  for at in tbl.x:
    d = {}
    for r in rows:
      if (v := r.cooked[at]) != "?":
        d[v] = add(d.get(v, Num()), r.y)
    tot = Num()
    for y in d.values(): tot = mix(tot, y)
    for v, here in d.items():
      there = mix(tot, here, -1)
      if min(here[0], there[0]) >= the.leaf:
        yield (sd(here)*here[0] + sd(there)*there[0]) / tot[0], at, v

def Tree(tbl: o, rows: list, lvl=0) -> o:
  "Recursively split (cooked) rows on the min-cost cut"
  t = o(at=None, n=len(rows), rows=rows,
        mid=adds(r.y for r in rows)[1])
  if len(rows) >= 2*the.leaf and lvl < the.maxd:
    if cut := min(cuts(tbl, rows), key=lambda c: c[0], default=None):
      _, at, v = cut
      yes, no = [], []
      for r in rows: (yes if r.cooked[at] in ("?", v) else no).append(r)
      if yes and no:
        t.at, t.v = at, v
        t.yes, t.no = Tree(tbl, yes, lvl+1), Tree(tbl, no, lvl+1)
  return t

def leaf(t: o, row: o) -> float:
  "Walk a (cooked) row down to its leaf; return the leaf's mid"
  while t.at is not None:
    t = t.yes if row.cooked[t.at] in ("?", t.v) else t.no
  return t.mid

#-- forest ------------------------------------------------------
# Bagging: each Tree grows on a bootstrap sample of the same
# cooked rows. Bin ids mean the same thing in every Tree.

def Forest(tbl: o, rows: list) -> list:
  return [Tree(tbl, random.choices(rows, k=len(rows)))
          for _ in range(the.trees)]

def predict(forest: list, row: o) -> float:
  "Mean of the Trees' guesses"
  return sum(leaf(t, row) for t in forest) / len(forest)

#-- show --------------------------------------------------------
def span(b: o) -> str:
  return "%s" % b.lo if b.lo == b.hi else "%s..%s" % (b.lo, b.hi)

def cond(tbl: o, t: o, yes: bool) -> str:
  if t.at in tbl.bins:
    return "%s %s %s" % (tbl.names[t.at], "in" if yes else "not in",
                         span(tbl.bins[t.at][t.v]))
  return "%s %s %s" % (tbl.names[t.at], "==" if yes else "!=", t.v)

def show(tbl: o, t: o, pad="", edge="") -> None:
  "One line per node (n, mean disty, test), best kid first"
  print(("%5d  %.3f  %s%s" % (t.n, t.mid, pad, edge)).rstrip())
  if t.at is not None:
    pad += "|  " if edge else ""
    for kid, yes in sorted([(t.yes, True), (t.no, False)],
                           key=lambda kb: kb[0].mid):
      show(tbl, kid, pad, cond(tbl, t, yes))

def main() -> None:
  "Bin + grow on half the rows; score Tree and Forest on the rest"
  for arg in sys.argv[1:]:
    if arg[:2]=="--" and "=" in arg:
      k,v = arg[2:].split("=",1)
      if k in vars(the): setattr(the, k, thing(v))
  random.seed(the.seed)
  tbl  = Tab(csv(the.file))
  rows = random.sample(tbl.rows, len(tbl.rows))
  train, test = rows[:len(rows)//2], rows[len(rows)//2:]
  discretize(tbl, train)
  for r in test: cookRow(tbl, r)
  for at, bins in tbl.bins.items():
    print("%-8s %s" % (tbl.names[at], "  ".join(
          "%s (n=%s mu=%.2f)" % (span(b), b.y[0], b.y[1]) for b in bins)))
  t, f = Tree(tbl, train), Forest(tbl, train)
  print("\n    n  disty")
  show(tbl, t)
  err = lambda guess: sum(abs(guess(r) - r.y) for r in test) / len(test)
  print("\ntrain %s  test %s  mean |error| in disty:" % (len(train), len(test)))
  print("  tree          %.3f" % err(lambda r: leaf(t, r)))
  print("  forest of %-3s %.3f" % (the.trees, err(lambda r: predict(f, r))))

the = settings(__doc__)
if __name__ == "__main__": main()
