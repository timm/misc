#!/usr/bin/env -S python3 -B
# vim: set et ts=2 sw=2 sts=2 cc=75 :
from types import SimpleNamespace as o
import re, sys, random, os, math, bisect, traceback

the = o(p=2, seed=1234567891, leaf=12, bins=5, budget=45,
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

# -------------------------------------------------------------------
def classify(tbl):
  at = tbl.cols.klass
  return Tree(tbl, y=lambda r: r[at], mk=Sym)

def regression(tbl, y=None):
  at = tbl.cols.klass
  if y is None and at is not None: y = lambda r: r[at]
  return Tree(tbl, y=y)

def Tree(top, y=None, mk=Num):
  ys = {id(r): disty(top,r) for r in top.rows} if y is None else {}
  return grow(top, top.rows, y or (lambda r: ys[id(r)]), mk)

def cuts(col, at, rows, y, total, mk=Num):
  if type(col) is dict:                     
    has = {}
    for r in rows:
      if (v := r[at]) != "?": has[v] = add(has.get(v) or mk(), y(r))
    for v in sorted(has, key=str):
      yield (at,v,True), has[v], fold(total,has[v],-1)
  elif xs := sorted(r[at] for r in rows if r[at] != "?"):  # Num: median
    med = next((x for x in xs[len(xs)//2:] if x > xs[0]), xs[0])
    yes = adds((r for r in rows if (x := r[at]) != "?" and x < med),
               mk(), f=y)
    yield (at,med,False), yes, fold(total, yes, -1)

def selects(cut,row):
  at,v,sym = cut; x = row[at]
  return x != "?" and (x == v if sym else x < v)

def grow(top, rows, y, mk):
  here = o(n=len(rows), y=adds(rows,mk(),f=y), cut=None)
  best, least = None, div(here.y)
  if len(rows) >= 2*the.leaf:
    for at in top.cols.x:
      for cut,yes,no in cuts(top.cols.all[at], at, rows, y, here.y, mk):
        if size(yes) and size(no):
          e = (size(yes)*div(yes) + size(no)*div(no)) / len(rows)
          if e < least: best, least = cut, e
  if best:
    here.cut, yes, no = best, [], []
    for r in rows: (yes if selects(best,r) else no).append(r)
    here.yes, here.no = grow(top,yes,y,mk), grow(top,no,y,mk)
  return here

def leaf(node, row):
  if not node.cut: return node
  return leaf(node.yes if selects(node.cut,row) else node.no, row)

def show(node, names, lvl=0, txt=""):
  m = mid(node.y)
  print(f"{m:8.2f}" if type(m) is float else f"{m!s:>15}",
        f"{node.n:4}  {'|  '*(lvl-1)}{txt}".rstrip())
  if node.cut:
    at,v,sym = node.cut
    for yes,kid in [(True,node.yes), (False,node.no)]:
      op = ("!=","==")[yes] if sym else (">=","<")[yes]
      show(kid, names, lvl+1, f"{names[at]} {op} {v}")

# -------------------------------------------------------------------
def optimize(tbl, lab=None):
  lab  = lab or tbl.rows
  t    = clone(tbl, lab)                   
  y    = lambda r: disty(t,r)
  lab  = sorted(lab, key=y)
  n    = int(len(lab)**.5)
  best, rest = lab[:n], lab[n:]
  B    = {at: borders(t.cols.all[at], [r[at] for r in lab])
          for at in t.cols.x}       
  out  = rules(contrasts(best, rest, y, B))
  return out, lambda row, k: plan(row, out, B, k)

def borders(col, xs):
  xs = sorted(x for x in xs if x != "?") if type(col) is tuple else []
  return xs[::max(1, len(xs)//the.bins)]

def bin(borders, x):
  if x == "?" or not borders: return x
  return borders[max(0, bisect.bisect_right(borders, x) - 1)]

def contrasts(best, rest, y, B):
  W = {}                                    
  for rows, others in [(best, rest), (rest, best)]:
    mu = mid(adds(others, f=y))
    for r in rows:
      w = len(others) * (mu - y(r))
      for at in B:
        if r[at] != "?":
          k = (at, bin(B[at], r[at]))
          W[k] = W.get(k, 0) + w
  return W

def rules(W):
  return sorted(((s,at,v) for (at,v),s in W.items() if s > 0),
                key=lambda rule: -rule[0])  

def plan(row, rules, B, k):
  new, done = row[:], set()
  for _,at,v in rules:
    if len(done) == k: break
    if at in done: continue
    done.add(at)
    if bin(B[at], new[at]) != v: new[at] = v
  return new

# -------------------------------------------------------------------
def test_the(): print(the)

def test_disty():
  t = data(); y = lambda r: disty(t,r); rs = sorted(t.rows, key=y)
  print(*t.cols.names, "score", sep="\t")
  for r in rs[:3] + rs[-3:]: print(round(y(r),2), *r, sep="\t")

def test_cuts():
  t = data(); y = lambda r: disty(t,r); total = adds(t.rows, f=y)
  for at in t.cols.x:
    print(t.cols.names[at],
          [c for c,_,_ in cuts(t.cols.all[at], at, t.rows, y, total)])

def learn(t):
  "Tree for t: classify a symbolic '!', regress a numeric one, else disty."
  at = t.cols.klass
  if at is None: return Tree(t), lambda r: disty(t,r)
  sym = type(t.cols.all[at]) is dict
  return (classify if sym else regression)(t), lambda r: r[at]

def test_tree():
  t = data(); T, y = learn(t); r = t.rows[0]; show(T, t.cols.names)
  rnd = lambda x: round(x,2) if type(x) is float else x
  print(r, "leaf", rnd(mid(leaf(T,r).y)), "actual", rnd(y(r)))

def halves(t):
  rs = t.rows[:]; random.shuffle(rs); n = len(rs)//2
  return clone(t, rs[:n]), rs[n:]

def fit(t, learn, y):
  train, test = halves(t); T = learn(train)
  show(T, t.cols.names)
  return T, train.rows, [r for r in test if y(r) != "?"]

def test_classify():
  t = data(); at = t.cols.klass; y = lambda r: r[at]
  if at is None: return print("no class ('!') column in", the.file)
  T, train, test = fit(t, classify, y)
  most = mid(adds(map(y, train), Sym()))
  print(f"accuracy {mean(mid(leaf(T,r).y) == y(r) for r in test):.3f}",
        f" (always '{most}': {mean(y(r) == most for r in test):.3f})")

def test_regression():
  t = data(); at = t.cols.klass
  if at is not None and type(t.cols.all[at]) is dict:
    return print("class column is symbolic: use -classify")
  y = (lambda r: disty(t,r)) if at is None else (lambda r: r[at])
  T, train, test = fit(t, lambda tr: regression(tr, y), y)
  mu   = mean(map(y, train))
  err  = mean(abs(mid(leaf(T,r).y) - y(r)) for r in test)
  base = mean(abs(mu - y(r)) for r in test)
  print(f"mae {err:.3f}  (always mean {base:.3f}; ratio {err/base:.2f})")

def test_optimize():
  t = data(); y = lambda r: disty(t,r); train, test = halves(t)
  mu, lo = mean(map(y, t.rows)), min(map(y, t.rows))
  lab = random.sample(train.rows, min(the.budget, len(train.rows)))
  out, plan = optimize(t, lab)
  k = 4 if len(t.cols.x) <= 11 else 8
  alts = {}                                 # attr -> its bins, best first
  for _,at,v in out: alts.setdefault(at, []).append(str(v))
  for at in list(alts)[:k]:
    print(t.cols.names[at], "=", " or ".join(alts[at]))
  def gain(r):
    near = random.sample([s for s in test if s is not r],
                         min(128, len(test)-1))
    ref  = lambda x: y(min(near, key=lambda s: distx(t,x,s)))
    return (ref(r) - ref(plan(r,k))) / (mu - lo + 1e-32)
  g = mean(map(gain, random.sample(test, min(100, len(test)))))
  print(f"win gain {g:.2f}  (k={k}, labels={len(lab)})")

def test_all():
  "Run every other test; reseed before each; on error, show the trace."
  bad = 0
  for k,fn in list(globals().items()):
    if k.startswith("test_") and k != "test_all":
      print(f"\n# {k}"); random.seed(the.seed)
      try: fn()
      except Exception: bad += 1; traceback.print_exc(file=sys.stdout)
  print(f"\n# {bad} failure(s)")

# -------------------------------------------------------------------
def cli(args):
  while args:
    random.seed(the.seed)
    k = re.sub(r"^-+", "", args.pop(0))
    if fn := globals().get(f"test_{k}"): fn()
    elif k in vars(the): vars(the)[k] = coerce(args.pop(0))
    else: print("unknown?", k)

if __name__ == "__main__": cli(sys.argv[1:])
