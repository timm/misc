#!/usr/bin/env python3 -B
"""
fft.py: grow one tree, fan it into fast-and-frugal trees, pick one.
(c) 2026 Tim Menzies <timm@ieee.org>, MIT license

An FFT is a tree where every level sends one side out to a leaf and
carries the other side on. So a tree of depth d hides up to 2^d FFTs:
at each level, choose which child exits. Written to be read, not to
be fast.

Options:
  --file=~/gits/moot/optimize/misc/auto93.csv   csv data
  --seed=1      random number seed
  --some=256    rows used (half to train, half to test)
  --leaf=3      no cut may leave fewer rows than this
  --depth=5     max tree depth
  --bins=8      values a column may be cut on; 0 = every value

Demos (default: all, in this order):
  --cuts  --tree  --fan  --fft  --test  --regress
"""
import os, re, sys, random
from bisect import bisect_left
from collections import Counter, defaultdict
from types import SimpleNamespace as o   # o(a=1).a == 1

BIG = 1e32

def thing(s):
  "A string as an int, else a float, else itself."
  for fn in (int, float):
    try: return fn(s)
    except ValueError: pass
  return s

# The help text is the config: every --key=value above is a default.
the = o(**{k: thing(v) for k, v in re.findall(r"--(\w+)=(\S+)", __doc__)})

# ---- tbl -------------------------------------------------------------
# Column names are the schema. Upper case first letter: numeric. Ends
# in + or -: a goal to maximize or minimize. Ends in X: ignore.
def csv(file):
  "Yield each non-blank line as a tuple of things."
  with open(os.path.expanduser(file)) as f:
    for line in f:
      if line.strip():
        yield tuple(thing(s.strip()) for s in line.split(","))

def known(rows, at):
  "One column's values, without the unknowns."
  return [r[at] for r in rows if r[at] != "?"]

def Tbl(src):
  "names, rows, x columns, y goals {at: best}, and each goal's range."
  names, *rows = src
  y = {at: s[-1] == "+" for at, s in enumerate(names) if s[-1] in "+-"}
  x = [at for at, s in enumerate(names) if s[-1] not in "+-!X"]
  lohi = {at: (min(known(rows, at)), max(known(rows, at))) for at in y}
  isnum = [s[0].isupper() for s in names]
  return o(names=names, rows=rows, x=x, y=y, lohi=lohi, isnum=isnum)

def disty(tbl, row):
  "Distance to the best value of every goal: 0 is ideal, 1 is worst."
  def gap(at, best):
    lo, hi = tbl.lohi[at]
    return abs((row[at] - lo) / (hi - lo + 1 / BIG) - best) ** 2
  gaps = [gap(at, best) for at, best in tbl.y.items() if row[at] != "?"]
  return (sum(gaps) / len(gaps)) ** .5

# ---- bins ------------------------------------------------------------
# Discretization, all of it: each x column gets a short list of the
# only values the tree may cut on. Rows are never changed, so a cut
# still reads `Volume <= 98` or `origin == 2`.
#
# Numbers: a column may hold hundreds of values, but a tree needs only
# a few places to cut it. Sort the column, chop it into the.bins
# chunks of equal size, and keep the value where each chunk ends.
#
# Symbols: keep the the.bins commonest values. All the rarer ones are
# "other": no cut ever names them, so they travel together.
#
# bins() does all of this once, before any tree is grown, and also
# notes which bin each of its rows falls in, so no tree need ask again.
def borders(nums):
  "Where each equal-sized chunk of the sorted nums ends."
  nums = sorted(nums)
  n = the.bins or len(nums)
  return sorted({nums[len(nums) * j // n] for j in range(1, n)})

def commonest(syms):
  "The most frequent symbols, most frequent first."
  return [s for s, _ in Counter(syms).most_common(the.bins or None)]

def binOf(tbl, at, v):
  "The cut value that v falls under. Numbers: the first border >= v."
  if v == "?" or not tbl.isnum[at]: return v
  j = bisect_left(tbl.bins[at], v)
  return tbl.bins[at][j] if j < len(tbl.bins[at]) else None   # too big

def bins(tbl, rows):
  """Set tbl.bins, {at: the values that column may be cut on}, and
  tbl.bin, {row: {at: the bin that row is in}}. Trees grow from `rows`."""
  cuts = lambda at: borders if tbl.isnum[at] else commonest
  tbl.bins = {at: cuts(at)(known(rows, at)) for at in tbl.x}
  tbl.bin = {row: {at: binOf(tbl, at, row[at]) for at in tbl.x}
             for row in rows}

# ---- tree ------------------------------------------------------------
# A cut is (at, lo, hi): a row matches if lo <= row[at] <= hi. Numbers
# cut as `<= v`, symbols as `== v`. Unknown values ("?") always match.
def has(row, at, lo, hi):
  return row[at] == "?" or lo <= row[at] <= hi

def split(rows, cut):
  "The rows that match the cut, then the rows that do not."
  return ([r for r in rows if has(r, *cut)],
          [r for r in rows if not has(r, *cut)])

# Scoring a cut needs the variance of y on each of its sides. Reading
# every row again for every cut is slow. So read the rows once per
# column, keeping a Sums of y for each bin. Two Sums add (and subtract),
# so the two sides of any cut are just bins added together.
class Sums:
  "Of some numbers: how many, their sum, the sum of their squares."
  def __init__(i, nums=()):
    i.n = i.total = i.squares = 0
    for v in nums: i.add(v)
  def add(i, v):
    i.n += 1; i.total += v; i.squares += v * v
  def mix(i, j, sign):
    out = Sums()
    out.n       = i.n + sign * j.n
    out.total   = i.total + sign * j.total
    out.squares = i.squares + sign * j.squares
    return out
  def __add__(i, j): return i.mix(j, 1)
  def __sub__(i, j): return i.mix(j, -1)
  def mean(i): return i.total / i.n
  def var(i):  return max(0, i.squares / i.n - i.mean() ** 2)

def sides(tbl, rows, y):
  "Yield (cut, yes, no) for every cut of every x column; yes, no are Sums."
  bins = {at: defaultdict(Sums) for at in tbl.x}
  for row in rows:                         # one look at each row
    v = y(row)
    for at, b in tbl.bin[row].items(): bins[at][b].add(v)
  for at in tbl.x:
    all, unknown = sum(bins[at].values(), Sums()), bins[at]["?"]
    yes = unknown                          # unknowns match every cut
    for v in tbl.bins[at]:
      if tbl.isnum[at]: yes = yes + bins[at][v];     cut = (at, -BIG, v)
      else:             yes = unknown + bins[at][v]; cut = (at, v, v)
      yield cut, yes, all - yes

def bestCut(tbl, rows, y):
  "The cut whose two sides have the least variance, else None."
  best, least = None, BIG
  for cut, yes, no in sides(tbl, rows, y):
    if min(yes.n, no.n) >= the.leaf:
      cost = (yes.n * yes.var() + no.n * no.var()) / (yes.n + no.n)
      cost = round(cost, 12)               # equal cuts tie; the first wins
      if cost < least: best, least = cut, cost
  return best

def tree(tbl, rows, y, depth=0):
  """A leaf knows its y's mean and variance, and its size. A branch
  adds a cut and kids."""
  ys = Sums(map(y, rows))
  t = o(at=None, mu=ys.mean(), var=ys.var(), n=ys.n)
  cut = depth < the.depth and bestCut(tbl, rows, y)
  if cut:
    yes, no = split(rows, cut)
    t.at, t.lo, t.hi = cut
    t.yes   = True                         # a match goes left
    t.left  = tree(tbl, yes, y, depth + 1)
    t.right = tree(tbl, no,  y, depth + 1)
  return t

def leaf(t, row):
  "Walk a tree, or an FFT, down to the leaf this row lands in."
  while t.at is not None:
    t = t.left if has(row, t.at, t.lo, t.hi) == t.yes else t.right
  return t

def leaves(t):
  "Every leaf of a tree, or of an FFT."
  if t.at is None: yield t
  else:
    yield from leaves(t.left)
    yield from leaves(t.right)

# ---- FFTs ------------------------------------------------------------
# The only FFT-aware code. An FFT is a tree whose left kid is always a
# leaf, so everything above (leaf, leaves, show) works on it unchanged.
def ffts(t):
  "Fan a tree into FFTs: each level, one child exits as a leaf."
  if t.at is None:
    yield "", t
  else:
    for yes in (False, True):              # does a match exit, or go on?
      out, on = (t.left, t.right) if yes else (t.right, t.left)
      exit = o(at=None, mu=out.mu, var=out.var, n=out.n)  # squashed
      for bits, rest in ffts(on):
        yield str(int(yes)) + bits, o(at=t.at, lo=t.lo, hi=t.hi,
                                      yes=yes, left=exit, right=rest)

def best(t):
  "A tree's best leaf: the one with the least mean y."
  return min(leaves(t), key=lambda l: l.mu)

def mixed(t):
  "For regression: variance left in the leaves; bigger ones count more."
  ls = list(leaves(t))
  return sum(l.n * l.var for l in ls) / sum(l.n for l in ls)

# fft() keeps the FFT with the least score. Its default score suits
# optimization: the mean y of the best leaf. For regression, pass `mixed`.
def fft(t, score=lambda t: best(t).mu):
  "From a tree's fan, the FFT with the least score."
  return min((f for _, f in ffts(t)), key=score)

# ---- show ------------------------------------------------------------
def test(tbl, t, yes):
  "A cut as text, `Volume <= 98`, or (if not yes) its opposite."
  name = tbl.names[t.at]
  if t.lo == t.hi: return f"{name} {'==' if yes else '!='} {t.hi}"
  return f"{name} {'<=' if yes else '>'} {t.hi}"

def show(tbl, t, lvl=0):
  "Print a tree or an FFT: one test per line, leaves at the line's end."
  for kid, yes in ((t.left, t.yes), (t.right, not t.yes)):
    s = "|  " * lvl + test(tbl, t, yes)
    if kid.at is None: print(f"{s} : {kid.mu:.2f} ({kid.n})")
    else: print(s); show(tbl, kid, lvl + 1)

def found(t, rows, y):
  "Mean y of the rows that land in t's best leaf, and how many did."
  goal = best(t)
  ys = [y(r) for r in rows if leaf(t, r) is goal]
  return f"{Sums(ys).mean():.2f} ({len(ys)} rows)" if ys else "none"

# ---- demos -----------------------------------------------------------
# Each takes (tbl, train, tests, y). Its docstring is its headline.
def eg_cuts(tbl, *_):
  "the values each column may be cut on"
  for at, vs in tbl.bins.items():
    print(f"{tbl.names[at]:10}", *vs)

def eg_tree(tbl, train, _, y):
  "the tree; each leaf shows its mean disty (and rows)"
  show(tbl, tree(tbl, train, y))

def eg_fan(tbl, train, _, y):
  "every fft in that tree, best first; 1 = a match exits"
  fan = [(best(f), bits) for bits, f in ffts(tree(tbl, train, y))]
  for l, bits in sorted(fan, key=lambda lb: lb[0].mu):
    print(f"{bits:6} best leaf {l.mu:.2f} ({l.n})")

def eg_fft(tbl, train, _, y):
  "the fft with the best leaf"
  show(tbl, fft(tree(tbl, train, y)))

def eg_test(tbl, train, tests, y):
  "on unseen rows: mean disty of all, then of those each model finds"
  t = tree(tbl, train, y)
  print(f"all  {Sums(map(y, tests)).mean():.2f} ({len(tests)} rows)")
  print(f"tree {found(t, tests, y)}")
  print(f"fft  {found(fft(t), tests, y)}")

def eg_regress(tbl, train, tests, y):
  "on unseen rows: mean error of guessing the mean, then of each model"
  t = tree(tbl, train, y)
  mu = Sums(map(y, train)).mean()
  off = lambda guess: Sums(abs(guess(r) - y(r)) for r in tests).mean()
  print(f"guess the mean    {off(lambda r: mu):.3f}")
  print(f"tree              {off(lambda r: leaf(t, r).mu):.3f}")
  for name, f in (("least mixed", fft(t, mixed)), ("luckiest", fft(t))):
    print(f"fft, {name:13}{off(lambda r: leaf(f, r).mu):.3f}")

# ---- main ------------------------------------------------------------
def setup():
  "tbl, train rows, test rows, and y (each row's disty, asked once)."
  random.seed(the.seed)
  tbl = Tbl(csv(the.file))
  rows = random.sample(tbl.rows, min(the.some, len(tbl.rows)))
  ys = {r: disty(tbl, r) for r in rows}
  train, tests = rows[::2], rows[1::2]
  bins(tbl, train)                     # discretize, then grow trees
  return tbl, train, tests, ys.get

def main(args):
  "--key=value sets an option; --tree etc. picks demos (default: all)."
  egs = {k[3:]: fn for k, fn in globals().items() if k[:3] == "eg_"}
  if "-h" in args: return print(__doc__)
  for arg in args:
    key, _, val = arg[2:].partition("=")
    if val and hasattr(the, key): setattr(the, key, thing(val))
  for name in [a[2:] for a in args if a[2:] in egs] or egs:
    print(f"\n# {name}: {egs[name].__doc__}\n")
    egs[name](*setup())

if __name__ == "__main__": main(sys.argv[1:])
