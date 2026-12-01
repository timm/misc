#!/usr/bin/env python3 -B
"""
fft_vs_balsa.py: one FFT against balsa, on moot optimize sets.
Draws fft_vs_balsa.pdf; keeps every number in fft_vs_balsa.json.

  python3 -B fft_vs_balsa.py          run everything (minutes), then draw
  python3 -B fft_vs_balsa.py --plot   redraw from fft_vs_balsa.json

Arms:   b30   balsa, 30 deep trees          b1    balsa, one deep tree
        fft   fft.py, depth 5, 16 bins      fft0  fft.py, depth 5, no bins
Every arm sees the same rows and the same y (fft.py's disty).

Per set, 5x2 cross-validation: 5 times, sample up to 1,024 rows, halve
them, train on each half and test on the other. Two tasks:
  regression    on the single-goal sets (REG). Train on the whole half.
                Score: error (mean |guess - y|) over the error of
                guessing the training mean.
  optimization  on the multi-goal sets (OPT), grouped by goal count.
                y is d2h over all goals. Train on 45 random labels;
                label the model's top 5 test rows; keep the best.
                Score: gap, the kept row's d2h scaled so 0 = the best
                row there is and 1 = an average row (lower is better).
Sets: no FFM* or Health*; none over ~10,000 rows or 100 columns (so
TabICL can run on them too).

Ranks: per set, lib/stats.py's rank (Cohen's d, Cliff's delta, KS) on
the arms' 10 scores; arms it cannot tell apart share a rank. Each panel
counts how often each arm is ranked #1.

  python3 -B fft_vs_balsa.py --run    run everything, no drawing (so
                                      PyPy can run it: no matplotlib)

Runtimes: every run's own CPU seconds to bin, fit and predict, summed
over all runs; the FFT's are in whichever Python ran the experiment.

Needs luajit, matplotlib and moot (MOOT=dir, default ~/gits/moot;
`make install` fetches it). balsa.lua and stats.py are copies in lib/.
"""
import os, sys, json, random, subprocess, tempfile, time
import fft as F
HERE  = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE + "/lib")
from stats import rank

BALSA = HERE + "/lib"
MOOT  = os.path.expanduser(os.getenv("MOOT", "~/gits/moot")) + "/optimize/"
JSON, PDF = HERE + "/fft_vs_balsa.json", HERE + "/fft_vs_balsa.pdf"
SOME, REPEATS, LABELS, CHECK, DEPTH, BINS = 1024, 5, 45, 5, 5, 16
ARMS = ["b30", "b1", "fft", "fft0"]
REG = """
  config/Apache_AllMeasurements config/HSMGP_num config/SQL_AllMeasurements
  config/X264_AllMeasurements config/rs-6d-c3_obj1 config/rs-6d-c3_obj2
  config/sol-6d-c2-obj1 config/wc+rs-3d-c4-obj1 config/wc+sol-3d-c4-obj1
  config/wc+wc-3d-c4-obj1 config/wc-6d-c1-obj1 sales_data/socks
  systems/BDBC systems/HSQLDB systems/LLVM systems/dconvert
  systems/deeparch systems/redis systems/storm""".split()
OPT = {
  "2 goals": """config/SS-A config/SS-J config/SS-L config/SS-U
    financial_data/WA_Fn-UseC_-Telco-Customer-Churn
    health_data/Life_Expectancy_Data misc/Wine_quality
    sales_data/accessories""".split(),
  "3 goals": """behavior_data/WA_Fn-UseC_-HR-Employee-Attrition
    binary_config/billing10k config/SS-M config/SS-Q misc/auto93
    process/nasa93dem process/pom3d rl/A2C_Acrobot""".split(),
  "4+ goals": """financial_data/home_data_for_ml_course
    misc/Car_price_cleaned process/coc1000 process/xomo_flight
    process/xomo_ground process/xomo_osp rl/A2C_CartPole
    sales_data/Marketing_Analytics""".split()}
TASK = {s: "reg" for s in REG} | {s: "opt" for g in OPT.values() for s in g}

def mean(nums):  return F.Sums(nums).mean()

# ---- arms: each returns (its guess for every test row, CPU seconds) ----
def balsa(trees, tbl, train, tests, y):
  "Write the rows with one goal column, y; let fft_vs_balsa.lua do the rest."
  name = tmpcsv(tbl, train, tests, y)
  cmd = ["luajit", HERE + "/fft_vs_balsa.lua", BALSA, name,
         str(len(train)), str(trees)]
  out = subprocess.run(cmd, capture_output=True, text=True, check=True)
  os.remove(name)
  *guesses, _, secs = out.stdout.split()
  return [float(s) for s in guesses], float(secs)

def tmpcsv(tbl, train, tests, y):
  "The rows, x columns then y (as `D-`), in a temp file; its name."
  with tempfile.NamedTemporaryFile("w", suffix=".csv", delete=False) as f:
    f.write(",".join([tbl.names[at] for at in tbl.x] + ["D-"]) + "\n")
    for r in train + tests:
      f.write(",".join(str(r[at]) for at in tbl.x) + ",%r\n" % y(r))
  return f.name

def fftlua(task, tbl, train, tests, y):
  "fft.lua: fft.py ported to Lua (same guesses), 16 bins. For timing."
  name = tmpcsv(tbl, train, tests, y)
  cmd = ["luajit", HERE + "/fft.lua", name, str(len(train)), str(BINS),
         "mixed" if task == "reg" else "lucky", str(DEPTH)]
  out = subprocess.run(cmd, capture_output=True, text=True, check=True)
  os.remove(name)
  *guesses, _, secs = out.stdout.split()
  return [float(s) for s in guesses], float(secs)

def fft(bins, score, tbl, train, tests, y):
  t0 = time.process_time()
  F.the.depth, F.the.bins = DEPTH, bins
  F.bins(tbl, train)
  t = F.tree(tbl, train, y)
  f = F.fft(t, score) if score else F.fft(t)
  return [F.leaf(f, r).mu for r in tests], time.process_time() - t0

def arm(name, task, *args):
  "task is 'reg' or 'opt': the FFT is picked differently for each."
  score = F.mixed if task == "reg" else None
  if name == "b30":  return balsa(30, *args)
  if name == "b1":   return balsa(1, *args)
  if name == "fft":  return fft(BINS, score, *args)
  if name == "fft0": return fft(0, score, *args)

# ---- one set: 2*REPEATS runs, one task --------------------------------
def halves(tbl, seed):
  "Up to SOME rows, halved; y, asked once; and the gap of any y."
  random.seed(seed)
  rows = random.sample(tbl.rows, min(SOME, len(tbl.rows)))
  ys = {r: round(F.disty(tbl, r), 12) for r in rows}  # same in any Python
  lo, mu = min(ys.values()), mean(ys.values())
  gap = lambda v: (v - lo) / (mu - lo + 1e-32)    # 0 best, 1 average
  return rows[::2], rows[1::2], ys.get, gap

def run(task, tbl, train, tests, y, gap):
  """One task's score and CPU seconds for each arm (and, for opt, the
  score of 5 random rows). Seconds for arm `a` are kept as `a+"s"`."""
  out = {}
  if task == "reg":
    mu   = mean(map(y, train))
    base = mean(abs(mu - y(r)) for r in tests)
    for a in ARMS:
      guesses, out[a + "s"] = arm(a, "reg", tbl, train, tests, y)
      out[a] = mean(abs(g - y(r)) for g, r in zip(guesses, tests)) / base
    out["luas"] = fftlua("reg", tbl, train, tests, y)[1]
    return out
  few   = random.sample(train, min(LABELS, len(train)))
  lucky = random.sample(tests, min(CHECK, len(tests)))
  for a in ARMS:
    guesses, out[a + "s"] = arm(a, "opt", tbl, few, tests, y)
    top = sorted(range(len(tests)), key=lambda j: guesses[j])[:CHECK]
    out[a] = gap(min(y(tests[j]) for j in top))   # label top CHECK, keep best
  out["luas"] = fftlua("opt", tbl, few, tests, y)[1]
  return out | dict(rand=gap(min(map(y, lucky))))

def quality(s):
  tbl, runs = F.Tbl(F.csv(MOOT + s + ".csv")), []
  for rep in range(REPEATS):
    a, b, y, gap = halves(tbl, rep + 1)
    runs += [run(TASK[s], tbl, a, b, y, gap), run(TASK[s], tbl, b, a, y, gap)]
  return runs

def everything():
  "Every set, every run; times are each arm's own, summed over all runs."
  sets = list(TASK)
  runs = [quality(s) for s in sets]        # one core: honest per-arm times
  who = "PyPy" if "PyPy" in sys.version else "CPython"
  out = {s: dict(runs=r, python=who) for s, r in zip(sets, runs)}
  json.dump(out, open(JSON, "w"))
  return out

# ---- draw --------------------------------------------------------------
COLOR  = dict(b30="#ec4647", b1="#f2a600", fft="#6a4ce2", fft0="#00b894")
MARK   = dict(b30="s", b1="D", fft="o", fft0="^")
NAME   = dict(b30="balsa(30)", b1="balsa(1)", fft="FFT", fft0="FFT, no bins")
LABEL  = dict(b30="balsa(30): 30 deep trees", b1="balsa(1): one deep tree",
              fft="FFT: depth 5, 16 bins", fft0="FFT: depth 5, no bins")
INK, SOFT, GRID = "#191919", "#666666", "#e6e6e6"
NICK = {"Apache_AllMeasurements": "Apache", "SQL_AllMeasurements": "SQL",
        "Car_price_cleaned": "Car_price", "Marketing_Analytics": "Marketing",
        "Life_Expectancy_Data": "Life_Expect",
        "Data_COVID19_Indonesia": "COVID19", "X264_AllMeasurements": "X264",
        "WA_Fn-UseC_-Telco-Customer-Churn": "Telco_churn",
        "WA_Fn-UseC_-HR-Employee-Attrition": "HR_attrition",
        "home_data_for_ml_course": "home_data"}

def nick(s):
  name = s.split("/")[-1].replace("Health-ClosedIssues", "Health-")
  return NICK.get(name, name)

def draw(data):
  import statistics as st
  import matplotlib; matplotlib.use("Agg")
  import matplotlib.pyplot as plt
  plt.rcParams.update({"font.family": "DejaVu Sans", "font.size": 10})
  fig = plt.figure(figsize=(20, 7.2), dpi=150)
  gs = fig.add_gridspec(1, 4, width_ratios=[1.45, 1, 1, 1], wspace=.12,
                        left=.04, right=.985, top=.70, bottom=.17)
  vals  = lambda s, a: [r[a] for r in data[s]["runs"]]
  mu    = lambda s, a: st.mean(vals(s, a))
  se    = lambda s, a: st.stdev(vals(s, a)) / len(vals(s, a)) ** .5
  grand = lambda sets, a: st.mean(mu(s, a) for s in sets)
  secs  = lambda sets, a: sum(r[a + "s"] for s in sets
                              for r in data[s]["runs"])

  def lines(ax, sets, opt, j=None, off=(12, 40), at=None, words=None):
    order = sorted(sets, key=lambda s: mu(s, "b30"))
    xs = range(len(order))
    base = [mu(s, "rand") for s in order] if opt else [1] * len(order)
    ax.plot(xs, base, color=INK, lw=1.5, marker="|", ms=8, zorder=1)
    if j is None:                            # a peak on the left: open space
      j = max(range(min(4, len(base))), key=lambda j: base[j])
    words = words or ("best of 5 random test rows" if opt else
                      "just predict the mean")
    ax.annotate(words, (j, base[j]), xytext=at or off, va="top" if at else
                "baseline", 
                textcoords="axes fraction" if at else "offset points",
                color=INK, fontsize=9, linespacing=1.3,
                arrowprops=dict(arrowstyle="->", color=INK, lw=1,
                                shrinkA=2, shrinkB=6))
    for a in ["b1", "fft0", "b30", "fft"]:
      ax.plot(xs, [mu(s, a) for s in order], color=COLOR[a], lw=1.8,
              marker=MARK[a], ms=3.5, zorder=3)
      ax.plot(xs, [se(s, a) for s in order], color=COLOR[a], lw=1.3,
              ls=(0, (4, 3)), zorder=2)
    ax.set_xticks(list(xs))
    ax.set_xticklabels([nick(s) for s in order], rotation=60, ha="right",
                       rotation_mode="anchor", color=INK, fontsize=8)
    ax.set_xlim(-.5, len(order) - .5)
    ax.grid(axis="y", color=GRID, lw=1); ax.set_axisbelow(True)
    ax.tick_params(colors=SOFT, length=0)
    for sp in ax.spines.values(): sp.set_visible(False)

  def firsts(ax, at, sets):                 # how often each arm ranks #1
    one = {a: sum(rank({b: vals(s, b) for b in ARMS})[a] == 1 for s in sets)
           for a in ARMS}
    text = "ranked #1 (of %d sets)\n" % len(sets) + "\n".join(
      "%-14s %2d" % (NAME[a], one[a]) for a in ARMS)
    ax.text(*at, text, transform=ax.transAxes, va="top", color=INK,
            fontsize=8.5, family="DejaVu Sans Mono", linespacing=1.4,
            bbox=dict(boxstyle="round,pad=.5", fc="#f0f0f0", ec="#c8c8c8"))

  def note(ax, at, text):
    ax.text(*at, text, transform=ax.transAxes, va="top", color=INK,
            fontsize=8.5, linespacing=1.45)

  def timing(box, sets, title, named):     # runtimes, and the key
    ax = fig.add_axes(box)
    bars = ARMS[:3] + ["lua"] + ARMS[3:]     # fft.lua sits under fft.py
    for k, a in enumerate(bars):
      lua = a == "lua"
      ax.barh(k, secs(sets, a), height=.72, color="white" if lua else
              COLOR[a], ec=COLOR["fft"] if lua else "none", hatch="////"
              if lua else None, lw=1)
      if not lua:
        ax.plot(0, k, marker=MARK[a], color=COLOR[a], ms=6, mec="white",
                mew=1, clip_on=False, zorder=3)
      ax.text(secs(sets, a), k, " %.2f" % secs(sets, a), va="center",
              color=INK, fontsize=8.5)
    ax.invert_yaxis()
    ax.set_xlim(0, 1.3 * max(secs(sets, a) for a in bars))
    ax.set_xticks([]); ax.set_yticks(range(len(bars)))
    names = LABEL | dict(lua="... the same FFT, ported to LuaJIT")
    ax.set_yticklabels([names[a] for a in bars] if named else [],
                       color=INK, fontsize=8.5)
    ax.tick_params(length=0, pad=8)
    ax.set_title(title, loc="left", color=INK, fontsize=9.5, pad=4)
    for sp in ax.spines.values(): sp.set_visible(False)

  ax = fig.add_subplot(gs[0, 0])             # regression, single goal
  lines(ax, REG, False, j=7, off=(15, 32))
  top = max(mu(s, a) for s in REG for a in ARMS)
  ax.set_ylim(0, max(1.15, 1.05 * top))
  ax.set_title("Regression, %d single-goal sets. Error relative to\n"
               "just predicting the mean; lower is better" % len(REG),
               loc="left", color=INK, fontsize=10, pad=8)
  firsts(ax, (.025, .62), REG)
  note(ax, (.03, .97), "mean:  balsa(30) %.2f   balsa(1) %.2f\n"
       "FFT %.2f   FFT, no bins %.2f" % tuple(grand(REG, a) for a in ARMS))

  axes = []
  for j, (group, sets) in enumerate(OPT.items()):
    ax = fig.add_subplot(gs[0, j + 1], sharey=axes[0] if axes else None)
    axes.append(ax)
    under = dict(j=1, at=(.03, .71), words="best of 5\nrandom test rows")
    place = {0: under, 1: under, 2: under}   # under each yellow box
    lines(ax, sets, True, **place.get(j, {}))
    ax.set_ylim(0, 1.05 * max(mu(s, a) for g in OPT.values() for s in g
                              for a in ARMS + ["rand"]))
    if j: ax.tick_params(labelleft=False)
    firsts(ax, (.04, .97), sets)
    ax.set_title("Optimization, %s (%d sets); gap, lower is better\n"
                 "means: balsa(30) %.2f  balsa(1) %.2f  FFT %.2f\n"
                 "no bins %.2f  random %.2f"
                 % (group, len(sets), *[grand(sets, a)
                                        for a in ARMS + ["rand"]]),
                 loc="left", color=INK, fontsize=9, pad=8)
  allopt = [s for g in OPT.values() for s in g]
  timing([.66, .805, .13, .12], REG,
         "total runtime (secs, 1 core), regression",
         True)
  timing([.82, .805, .13, .12], allopt,
         "total runtime (secs, 1 core), optimization", False)

  keys = [plt.Line2D([], [], color=SOFT, lw=1.3, ls=(0, (4, 3)),
                     label="standard error of the mean (same colours)")]
  fig.legend(handles=keys, loc="upper left", bbox_to_anchor=(.006, .815),
             ncol=2, frameon=False, labelcolor=SOFT, fontsize=8.5,
             handlelength=3.2, columnspacing=1.5)
  n = len(data)
  fig.suptitle("FFT (depth 5) against balsa: %d moot sets, %dx2 "
               "cross-validation, %d runs" % (n, REPEATS, 2 * REPEATS * n),
               x=.012, y=.985, ha="left", color=INK, fontsize=15,
               fontweight="bold")
  fig.text(.012, .935,
    "Solid = mean of a set's %d runs; dashed = standard error of that mean "
    "(sd / sqrt(runs)). Sets sorted by balsa(30) in each panel.\n"
    "Optimization: y is d2h over all goals; train on 45 random labels, "
    "label the model's top 5 test rows, keep the best.\n"
    "Gap: 0 = the best row there is, 1 = an average row.\n"
    "Runtime: CPU seconds to bin, fit and predict, summed over all %d runs "
    "on all sets (balsa is LuaJIT; the FFT is plain Python, run in %s)."
    % (2 * REPEATS, 2 * REPEATS, data[REG[0]]["python"]),
    color=SOFT, fontsize=9, linespacing=1.55, va="top")
  fig.savefig(PDF, facecolor="white")
  print("reg  ", "  ".join("%s %.3f" % (a, grand(REG, a)) for a in ARMS))
  for group, sets in OPT.items():
    print("%-8s" % group, "  ".join("%s %.3f" % (a, grand(sets, a))
                                   for a in ARMS + ["rand"]))
  for name, sets in (("reg", REG), ("opt", allopt)):
    print("secs", name, "  ".join("%s %.2f" % (a, secs(sets, a))
                                  for a in ARMS + ["lua"]))
  print(PDF)

if __name__ == "__main__":
  if "-h" in sys.argv: sys.exit(print(__doc__))
  if "--run" in sys.argv: everything()       # PyPy can do this part
  else: draw(json.load(open(JSON)) if "--plot" in sys.argv else everything())
