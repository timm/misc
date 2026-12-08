#!/usr/bin/env -S python3 -B
# vim: set et ts=2 sw=2 sts=2 cc=75 :
"core.py: tables, summaries, distances, and the command line."
from types import SimpleNamespace as o
import re, sys, random, os, math, traceback

the = o(p=2, seed=1234567891,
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

def data(): return TbL(csv(the.file))

def mean(xs): xs = list(xs); return sum(xs) / len(xs)

# -------------------------------------------------------------------
Sym = dict
Num = lambda: (0,0,0)

def Col(s): return (Num if s[0].isupper() else Sym)()

def TbL(src):
  src = iter(src)
  i = o(rows=[], cols=Cols(next(src)))
  for row in src: add(i, row)
  return i

def clone(tbl, rows=[]): return TbL([tbl.cols.names] + rows)

def Cols(names):
  i = o(names=names, all=[], x={}, y={}, klass=None)
  for at,s in enumerate(names):
    i.all.append(Col(s))
    if s[-1] not in "+-!X": i.x[at] = 1
    if s[-1]     in "+-"  : i.y[at] = s[-1] != "-"
    if s[-1] == "!"       : i.klass = at
  return i

# -------------------------------------------------------------------
def adds(xs, i=None, f=lambda x:x):
  i = Num() if i is None else i
  for x in xs: i = add(i,f(x))
  return i

def add(i,v):
  if v == "?": return i
  match i:
    case (n,mu,m2): n+=1; d=v-mu; mu+=d/n; return n,mu,m2+d*(v-mu)
    case dict():    i[v] = i.get(v,0) + 1
    case o(rows=_): i.rows += [v]; add(i.cols, v)
    case o(all=_):  i.all = [add(col,x) for col,x in zip(i.all, v)]
  return i

def size(i): return i[0] if type(i) is tuple else sum(i.values())

def fold(a,b,inc=1):
  "a + b (inc=1) or a - b (inc=-1), for Num or Sym. Returns new."
  if type(a) is dict:
    return {k: n for k in a | b if (n := a.get(k,0) + inc*b.get(k,0)) > 0}
  (na,ma,va),(nb,mb,vb) = a,b
  n = na + inc*nb
  if n <= 0: return (0,0,0)
  mu = ma + inc*nb*(mb-ma)/n
  d  = mb - (mu if inc<0 else ma)
  return n, mu, max(0, va + inc*(vb + d*d*min(n,na)*nb/max(n,na)))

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

# -------------------------------------------------------------------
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

def halves(t):
  "Shuffle t's rows: a table of the first half, and the other half."
  rs = t.rows[:]; random.shuffle(rs); n = len(rs)//2
  return clone(t, rs[:n]), rs[n:]

# -------------------------------------------------------------------
def test_the(): print(the)

def test_disty():
  t = data(); y = lambda r: disty(t,r); rs = sorted(t.rows, key=y)
  print(*t.cols.names, "score", sep="\t")
  for r in rs[:3] + rs[-3:]: print(round(y(r),2), *r, sep="\t")

def test_all():
  "Run every test in the module run from the command line (so"
  "./tree.py -all runs core's tests and tree's); reseed before each;"
  "on error, show the trace."
  bad = 0
  for k,fn in list(vars(sys.modules["__main__"]).items()):
    if k.startswith("test_") and k != "test_all":
      print(f"\n# {k}"); random.seed(the.seed)
      try: fn()
      except Exception: bad += 1; traceback.print_exc(file=sys.stdout)
  print(f"\n# {bad} failure(s)")

# -------------------------------------------------------------------
def cli(args, funs):
  "-x runs funs's test_x; -key val sets the.key."
  while args:
    random.seed(the.seed)
    k = re.sub(r"^-+", "", args.pop(0))
    if fn := funs.get(f"test_{k}"): fn()
    elif k in vars(the): vars(the)[k] = coerce(args.pop(0))
    else: print("unknown?", k)

if __name__ == "__main__": cli(sys.argv[1:], globals())
