"""stats.py: is one treatment's result set different from another's?
Copied from hair.stats (github.com/timm/hair), with its defaults fixed:
Cohen's d <= 0.35, Cliff's delta <= 0.195, KS <= 1.36 critical values.
(c) 2026 Tim Menzies <timm@ieee.org>, MIT license"""
from bisect import bisect_left, bisect_right

TINY = 1e-32

def cliffs(xs, ys):
  "Cliff's delta effect size in 0..1 (0 = identical)."
  ys = sorted(ys); m = len(ys)
  gt = sum(bisect_left(ys, x)      for x in xs)
  lt = sum(m - bisect_right(ys, x) for x in xs)
  return abs(gt - lt) / (len(xs) * m + TINY)

def ks(xs, ys):
  "Kolmogorov-Smirnov: max CDF gap, in units of the 0.05 critical value."
  xs, ys = sorted(xs), sorted(ys); n, m = len(xs), len(ys)
  gap = lambda v: abs(bisect_right(xs, v) / n - bisect_right(ys, v) / m)
  return max(map(gap, xs + ys)) / (((n + m) / (n * m)) ** 0.5 + TINY)

def cohen(xs, ys):
  "Effect size: |mean gap| / pooled stdev."
  mu  = lambda l: sum(l) / len(l)
  var = lambda l: sum((x - mu(l)) ** 2 for x in l) / (len(l) - 1 + TINY)
  n, m = len(xs), len(ys)
  sd = (((n - 1) * var(xs) + (m - 1) * var(ys)) / (n + m - 2 + TINY)) ** .5
  return abs(mu(xs) - mu(ys)) / (sd + TINY)

def same(xs, ys, cliff=0.195, k=1.36, eps=0.35):
  "Indistinguishable: small Cohen effect AND Cliff's delta AND KS."
  return cohen(xs, ys) <= eps and cliffs(xs, ys) <= cliff and ks(xs, ys) <= k

def rank(d, reverse=False):
  """Treatment -> rank (1 = best). By median; a new rank only when not
  `same` as the group so far. reverse=True: bigger is better."""
  mid = lambda n: sorted(d[n])[len(d[n]) // 2]
  out, r, pool = {}, 1, []
  for n in sorted(d, key=mid, reverse=reverse):    # best first
    if pool and not same(pool, d[n]):              # a real gap from the group
      r, pool = r + 1, []
    pool += d[n]
    out[n] = r
  return out
