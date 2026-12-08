#!/usr/bin/env python3
"""knn.py: nearest-neighbour regression on ydist (distance-to-heaven),
over one or more MOOT data sets. For 32 random rows it compares a knn
guess (mean y of the k nearest) against always guessing the global
mean, and prints the ratio. Nothing is fitted; the data is the model.

  ./knn.py                       # the 5 fast default sets
  ./knn.py a.csv b.csv ...       # your own sets
  ./knn.py --k=9 a.csv           # poll 9 neighbours (default 5)

Uses tab.py (Tab, Num, csv). (c) 2026 Tim Menzies, MIT."""
import sys, random
from tab import Tab, Num, the

the["k"] = 5                                  # neighbours polled per guess
the["seed"] = 1234567891

DEFAULTS = [f"~/gits/moot/optimize/{p}.csv" for p in (
  "misc/auto93", "config/SS-B", "process/nasa93dem",
  "config/Apache_AllMeasurements", "sales_data/wallpaper")]

def distx(t, r1, r2):                         # Minkowski p over x columns
  d = n = 0
  for c in t.x:
    a, b = r1[c.at], r2[c.at]
    if a == "?" and b == "?": inc = 1
    elif isinstance(c, Num):
      inc = abs(c.norm(a) - c.norm(b)) if a != "?" and b != "?" else 1
    else: inc = 0 if a == b else 1
    d += inc ** the["p"]; n += 1
  return (d / n) ** (1 / the["p"]) if n else 0

def around(t, row):                           # all rows, nearest first
  return sorted(t.rows, key=lambda r: distx(t, row, r))

def knn(t, row, k=None):                       # NUM of the k nearest y's
  num = Num()
  for r in around(t, row)[:k or the["k"]]: num.fold(t.ydist(r))
  return num                                   # .mu is the point guess

def score(file):
  t  = Tab(file)
  ys = [t.ydist(r) for r in t.rows]
  mu = sum(ys) / len(ys)                        # the global-mean baseline
  random.seed(the["seed"])
  e1 = e2 = 0
  for _ in range(32):
    r   = random.choice(t.rows)
    e1 += abs(knn(t, r).mu - t.ydist(r))         # local neighbour mu
    e2 += abs(mu           - t.ydist(r))         # global mu, same every row
  return len(t.rows), len(t.x), len(t.y), e1 / 32, e2 / 32

if __name__ == "__main__":
  args  = [a for a in sys.argv[1:] if not a.startswith("--")]
  for a in sys.argv[1:]:                         # --k=9 etc
    if a.startswith("--") and "=" in a:
      key, val = a[2:].split("=", 1); the[key] = int(val)
  files = args or DEFAULTS
  print(f"knn (k={the['k']}, p={the['p']}): error vs global-mean baseline, 32 random rows\n")
  print(f"{'dataset':<26}{'rows':>6}{'x':>4}{'y':>4}{'knn':>9}{'mean':>9}{'ratio':>7}")
  wins = ratios = 0
  for f in files:
    try: rows, x, y, k, m = score(f)
    except Exception as e: print(f"{f}: SKIP ({e})"); continue
    r = m / k if k > 0 else float("inf")
    wins += (k < m); ratios += 1
    name = f.split("/")[-1].replace(".csv", "")
    print(f"{name:<26}{rows:>6}{x:>4}{y:>4}{k:>9.3f}{m:>9.3f}{r:>6.1f}x")
  print(f"\nknn beat baseline on {wins}/{ratios} sets")
