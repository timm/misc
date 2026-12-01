#!/usr/bin/env python3
"check.py paper.pdf [repo/] : claim map integrity from the PDF; with repo, also make targets and code lines"
import re, os, subprocess, sys, collections
txt = subprocess.run(["pdftotext", sys.argv[1], "-"], capture_output=True, text=True).stdout
txt = re.sub(r"-\n(?=[a-z])", "", txt).replace("\n", " ")        # undo hyphen/line wraps
repo = sys.argv[2] if len(sys.argv) > 2 else None
Ks = re.findall(r"\[(K\d+)\]", txt)
Cs = re.findall(r"\[(C\d+): ([^;\]]*); ([^\]]*)\]", txt)
ids = [c for c, _, _ in Cs]
words = re.findall(r"\((C\d+|\?\?)\)", txt)                       # \wording{C1} -> (C1)
codes = re.findall(r"code: (\S+) L(\d+)(?:-(\d+))?", txt)          # \code{f}{a-b}
caps = {a or b for a, b in re.findall(r"((?:Table|Figure) \d+):|((?:sub)*section [\d.]+)", txt)}
bad, carried, targets = [], collections.Counter(), {"install"}
if "[Artifact]" not in txt: bad.append("no [Artifact] url")
for k, n in collections.Counter(Ks + ids).items():
  if n > 1: bad.append(f"{k} defined {n} times")
for c, ks, evs in Cs:
  for k in re.split(r",\s*", ks):
    if k not in Ks: bad.append(f"{c} carries undefined result '{k}'")
    carried[k] += 1
  if "(make" not in evs: bad.append(f"{c} cites no evidence")
  for e, t in re.findall(r"([^,(]+?) \(make ([\w-]+)\)", evs):
    if e.strip() not in caps: bad.append(f"{c} cites missing evidence '{e.strip()}'")
    targets.add(t)
for k in Ks:
  if not carried[k]: bad.append(f"{k} carried by no claim (coverage note?)")
for c in words:
  if c not in ids: bad.append(f"wording tags undefined claim '{c}'")
if repo:
  for t in sorted(targets):
    if subprocess.run(["make", "-n", "-C", repo, t], capture_output=True).returncode:
      bad.append(f"no rule for 'make {t}' in {repo}")
  for f, a, b in codes:
    p = os.path.join(repo, f)
    if not os.path.isfile(p): bad.append(f"code file {f} missing"); continue
    if sum(1 for _ in open(p)) < int(b or a): bad.append(f"code pointer {f} L{a}-{b} past end of file")
print(f"{len(Ks)} results, {len(Cs)} claims, {len(words)} wordings, "
      f"{len(targets)} make targets, {len(codes)} code pointers")
print("\n".join(bad) or "ok"); sys.exit(bool(bad))
