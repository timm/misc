#!/usr/bin/env -S python3 -B
# vim: set et ts=2 sw=2 sts=2 cc=75 :
"plan.py: notbad, a planner from a handful of labels."
from core import *
import bisect

the.bins, the.budget = 5, 45    # bins per numeric x; labels to buy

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

if __name__ == "__main__": cli(sys.argv[1:], globals())
