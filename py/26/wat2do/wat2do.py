#!/usr/bin/env -S python3 -B
# vim: set et ts=2 sw=2 sts=2 cc=75 :
from types import SimpleNamespace as o
import re, sys, random, os, math

the = o(p=2, seed=1234567891, bins=8, cohen=0.35, leaf=12,
         file="~/gits/moot/optimize/misc/auto93.csv")

def coerce(s):
  for f in [int,float]:
    try: return f(s)
    except ValueError as _: pass
  return s.strip()

def csv(f):
  f = os.path.expanduser(os.path.expandvars(f))
  with open(f, encoding="utf-8") as fp:
    for line in fp:
      line = re.sub(r'([\n\t\r"\' ]|#.*)', '', line)
      if line: yield [coerce(cell) for cell in line.split(",")]

# -------------------------------------------------------------------
Sym = dict
Num = lambda: (0,0,0)

def Col(s): return (Num if s[0].isupper() else Sym)()

def TbL(src):
  src = iter(src)
  i = o(rows=[], cols=Cols(next(src)))
  for row in src: add(i, row)
  return i

def Cols(names):
  i = o(names=names, all=[], x={}, y={})
  for at,s in enumerate(names):
    i.all.append(Col(s))
    if s[-1] not in "+-X" : i.x[at] = 1
    if s[-1]     in "+-"  : i.y[at] = s[-1] != "-"
  return i

# -------------------------------------------------------------------
def adds(xs, i=None):
  i = i or Num()
  for x in xs: i = add(i,x)
  return i

def add(i,v):
  if v == "?": return i
  match i:
    case (n,mu,m2): n+=1; d=v-mu; mu+=d/n; return n,mu,m2+d*(v-mu)
    case dict():    i[v] = i.get(v,0) + 1
    case o(rows=_): i.rows += [v]; add(i.cols, v)
    case o(all=_):  i.all = [add(col,x) for col,x in zip(i.all, v)]
  return i

def mid(i):
  match i:
    case (_,mu,_) : return mu
    case dict()   : return max(i, key=i.get)
    case o(cols=_): return mid(i.cols)
    case o(all=_) : return [mid(col) for col in i.all]

def div(i):
  match i:
    case (n,_,m2) : return 0 if n<2 else (m2/(n-1))**.5
    case dict()   : N = sum(i.values()); return sum(
                      v/N * math.log2(N/v) for v in i.values() if v>0)
    case o(cols=_): return div(i.cols)
    case o(all=_) : return [div(col) for col in i.all]

def norm(i,v):
  if v=="?": return v
  z = (v - mid(i)) / (div(i) + 1e-32)
  return 1 / (1 + math.exp(-1.7 * max(-3, min(3, z))))

def minkowski(xs):
  n,d = 0,0
  for x in xs: n += 1; d += x**the.p
  return (d/n)**(1/the.p)

def disty(tbl,row):
  return minkowski(abs(norm(tbl.cols.all[at],row[at]) - goal)
                   for at,goal in tbl.cols.y.items())

def distx(tbl,r1,r2):
  return minkowski(dist1(tbl.cols.all[at],r1[at],r2[at])
                   for at in tbl.cols.x)

def dist1(col,a,b):
  if a==b=="?": return 1
  if type(col) is dict: return a != b
  a,b = norm(col,a), norm(col,b)
  a = a if a!="?" else (0 if b>.5 else 1)
  b = b if b!="?" else (0 if a>.5 else 1)
  return abs(a-b)

# -------------------------------------------------------------------
def cuts(rows, at, eps):
  xs = sorted(r[at] for r in rows if r[at] != "?")
  if eps is None:
    for v in sorted(set(xs)): yield at,v,v
  else:
    n, s = len(xs), 0
    small = max(the.leaf, n/the.bins)
    for j in range(1,n):
      if (j-s >= small and n-j >= small and xs[j] != xs[j-1]
          and xs[j-1] - xs[s] > eps):
        yield at, -math.inf, xs[j]; s = j

def selects(cut,row):
  at,lo,hi = cut
  x = row[at]
  return x != "?" and (x==lo if lo==hi else lo <= x < hi)

def tree(top):
  y   = {id(r): disty(top,r) for r in top.rows}
  eps = {at: the.cohen*div(c) if type(c) is tuple else None
         for at,c in enumerate(top.cols.all) if at in top.cols.x}
  Y   = lambda rs: adds(y[id(r)] for r in rs)
  def grow(rows):
    here = o(n=len(rows), y=Y(rows), cut=None, yes=None, no=None)
    best, least = None, div(here.y)
    if len(rows) >= 2*the.leaf:
      for at in eps:
        for cut in cuts(rows, at, eps[at]):
          yes, no = [], []
          for r in rows: (yes if selects(cut,r) else no).append(r)
          if yes and no:
            e = (len(yes)*div(Y(yes)) + len(no)*div(Y(no))) / len(rows)
            if e < least: best, least = (cut,yes,no), e
    if best:
      here.cut, yes, no = best
      here.yes, here.no = grow(yes), grow(no)
    return here

  return grow(top.rows)

def leaf(node, row):
  if not node.cut: return node
  return leaf(node.yes if selects(node.cut,row) else node.no, row)

def show(node, names, lvl=0, txt=""):
  print(f"{mid(node.y):5.2f} {node.n:4}  {'|  '*lvl}{txt}")
  if node.cut:
    at,lo,hi = node.cut
    s   = names[at]
    txt = f"{s} == {lo}" if lo==hi else f"{s} < {hi}"
    show(node.yes, names, lvl+1, txt)
    show(node.no,  names, lvl+1, "not " + txt)

# -------------------------------------------------------------------
def test_the(): print(the)

def test_disty():
  t  = TbL(csv(the.file))
  rs = sorted(t.rows, key=lambda r: disty(t,r))
  print(*t.cols.names,"score",sep="\t")
  for r in rs[:3]: print(round(disty(t,r),2), *r,sep="\t")
  print("...")       
  for r in rs[-3:]: print(round(disty(t,r),2), *r,sep="\t")

def test_cuts():
  t = TbL(csv(the.file))
  for at,c in enumerate(t.cols.all):
    if at in t.cols.x:
      eps = the.cohen*div(c) if type(c) is tuple else None
      print(t.cols.names[at], list(cuts(t.rows, at, eps)))

def test_tree():
  t = TbL(csv(the.file))
  T = tree(t)
  show(T, t.cols.names)
  r = t.rows[0]
  print(r, "leaf mu", round(mid(leaf(T,r).y),2),
        "disty", round(disty(t,r),2))

# -------------------------------------------------------------------
def cli(args):
  while args:
    random.seed(the.seed)
    k = re.sub(r"^-+", "", args.pop(0))
    if fn := globals().get(f"test_{k}"): fn()
    elif k in vars(the): vars(the)[k] = coerce(args.pop(0))
    else: print("unknown?", k)

if __name__ == "__main__": cli(sys.argv[1:])
