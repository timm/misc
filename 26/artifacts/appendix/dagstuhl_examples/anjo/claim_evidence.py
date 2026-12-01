#!/usr/bin/env python3
"""Structural claim–evidence extraction for the claim-evidence-map skill.

Reads a paper (PDF or text), locates the artifact appendix, parses the
"(Cn)" major claims and "(En)" experiments with their section/figure/table
references and commands, resolves referenced files against one or more
artifact directories, and emits JSON + Markdown. Standard library only;
requires the `pdftotext` binary (poppler-utils) for PDF input.

The semantic part (does the script measure what the claim says?) is left to
the skill; this tool only produces the traceable structure and flags
mechanical mismatches.
"""

from __future__ import annotations

import argparse
import datetime as dt
import difflib
import json
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

VERSION = "0.2"

APPENDIX_HEADING = r"^\s*(?:[A-Z]|\d+)?\s*Artifact (?:Evaluation )?Appendix\s*$"
SUBHEADING = re.compile(r"^\s*[A-Z]\.\d+(?:\.\d+)?\s+\S")
CLAIM_START = re.compile(r"^\s*(?:•\s*)?\(C(\d+)\)\s*:?\s*(.*)$")
# An experiment definition starts with "Experiment (En)" or a bullet "• (En)";
# a bare "(En)" at line start is a wrapped reference inside a claim.
EXPERIMENT_START = re.compile(
    r"^\s*(?:Experiment\s+\(E(\d+)\)|•\s*\(E(\d+)\))\s*:?\s*(.*)$"
)
BULLET = re.compile(r"^\s*•\s*")
EXP_REF = re.compile(r"\(\s*(E\d+(?:\s*(?:[&,]|and|–|-)\s*E?\d+)*)\s*\)")
EXP_TOKEN = re.compile(r"E?(\d+)")
FIGURE = re.compile(r"\bFig(?:ure|\.)\s*(\d+)")
TABLE = re.compile(r"\bTable\s*(\d+)")
SECTION = re.compile(r"\b(?:Section|§)\s*(\d+(?:\.\d+)*)")
TIME_COST = re.compile(
    r"[\[(]\s*(~?\s*\d+[^\])]*?(?:sec|min|hour|h\b|compute|human)[^\])]*)[\])]",
    re.IGNORECASE,
)
SHELL_LINE = re.compile(r"^\s*\$\s+(.*)$")
MAKE_TARGET = re.compile(r"\bmake\s+([\w][\w./-]*)")
RESULTS_MARKER = re.compile(r"\[Results?\]", re.IGNORECASE)
CONTINUATION = re.compile(r"\bexperiments?\s+\(E\d+", re.IGNORECASE)
TRAILING_PUNCT = ".,;:"
FILE_TOKEN = re.compile(
    r"(?<![\w/])((?:\.{1,2}/)?[\w-]+(?:/[\w.-]+)*\.(?:sh|py|pdf|csv|txt|md|json|yml|yaml|nix|toml|cfg|ini)|"
    r"(?:\.{1,2}/)?(?:tests?|scripts?|artifacts?|artifact_evaluation|benchmarks?|data|plotgen)/[\w./-]+)"
)
FILE_NUMBER = re.compile(r"(?:fig(?:ure)?|tab(?:le)?)[_-]?(\d+)", re.IGNORECASE)
MANUAL_HINT = re.compile(
    r"\b(interactiv\w*|manual\w*|by hand|follow(?:ing)? the instructions? on|project page|external)\b",
    re.IGNORECASE,
)
QUANT_HINT = re.compile(
    r"(\d+(?:\.\d+)?\s*(?:×|x\b|%|ms|µs|μs|us|ns|s\b|MB|GB|KB|GiB|MiB|cycles)|"
    r"\b(?:faster|slower|overhead|outperform\w*|reduc\w+|improv\w+|speedup|slowdown|"
    r"no slowdown|less than|at most|at least|within|on average|comparable|negligible|"
    r"discover\w*|found|uncover\w*|supports?)\b)",
    re.IGNORECASE,
)
SECTION_HEADING = re.compile(r"^(\d+(?:\.\d+)?)\s+([A-Z][^\n]{2,80})$")
IGNORED_DIRS = {".git", "node_modules", "__pycache__"}


def paper_to_text(path: Path) -> str:
    if path.suffix.lower() == ".pdf":
        exe = shutil.which("pdftotext")
        if not exe:
            sys.exit("pdftotext not found; install poppler-utils or pass a .txt file")
        # Reading order (no -layout) keeps two-column text in column order.
        out = subprocess.run(
            [exe, "-enc", "UTF-8", str(path), "-"],
            check=True, capture_output=True, text=True,
        )
        return out.stdout
    return path.read_text(encoding="utf-8", errors="replace")


def join_lines(parts: list[str]) -> str:
    """Join wrapped lines; drop a line-end hyphen only when the next line starts lowercase."""
    out = ""
    for s in parts:
        s = s.strip()
        if not s:
            continue
        if out.endswith("-") and s[:1].islower():
            out = out[:-1] + s
        elif out:
            out += " " + s
        else:
            out = s
    return out


def exp_start(line: str):
    m = EXPERIMENT_START.match(line)
    if not m:
        return None
    return (m.group(1) or m.group(2)), m.group(3)


def strip_token(tok: str) -> str:
    return tok.rstrip(TRAILING_PUNCT)


def despace(cmd: str) -> str:
    """Undo letter-spaced monospace text from pdftotext ('t e s t s / r e p r o d u c e . py')."""
    parts = cmd.split()
    if len(parts) < 4 or sum(len(p) == 1 for p in parts) < 0.6 * len(parts):
        return cmd
    out: list[str] = [parts[0]]
    merged = [False]
    for p in parts[1:]:
        if merged[-1] or len(out[-1]) == 1:
            out[-1] += p
            merged[-1] = True
        else:
            out.append(p)
            merged.append(False)
    return " ".join(out)


def make_targets(text: str) -> list[str]:
    """'make <target>' occurrences that look like build targets, not prose ('the claims we make for')."""
    out = []
    for m in MAKE_TARGET.finditer(text):
        t = strip_token(m.group(1))
        before = text[max(0, m.start() - 12):m.start()].lower()
        if t and (re.search(r"[._/\d-]", t) or re.search(r"(run|execute|type|\$|`)\s*$", before)):
            out.append(t)
    return out


def file_tokens(text: str, commands: list[str]) -> set[str]:
    tokens = {strip_token(t) for t in FILE_TOKEN.findall(text)}
    for c in commands:
        tokens.update(strip_token(t) for t in FILE_TOKEN.findall(c))
        tokens.update(strip_token(p) for p in c.split() if p.startswith("./"))
    return {t for t in tokens if t}


def shell_commands(lines: list[str], text: str) -> list[str]:
    commands = [despace(c.group(1).strip()) for l in lines if (c := SHELL_LINE.match(l))]
    for t in make_targets(text):
        cmd = f"make {t}"
        if cmd not in commands:
            commands.append(cmd)
    return commands


def find_appendix(lines: list[str], heading_re: str) -> int | None:
    pat = re.compile(heading_re)
    hits = [i for i, l in enumerate(lines) if pat.match(l)]
    return hits[-1] if hits else None


def expand_exp_refs(text: str) -> list[str]:
    ids: set[int] = set()
    for m in EXP_REF.finditer(text):
        nums = [int(n) for n in EXP_TOKEN.findall(m.group(1))]
        if not nums:
            continue
        if re.search(r"[–-]", m.group(1)) and len(nums) == 2:
            ids.update(range(nums[0], nums[1] + 1))
        else:
            ids.update(nums)
    return [f"E{n}" for n in sorted(ids)]


def refs(text: str) -> dict:
    return {
        "sections": sorted(set(SECTION.findall(text)), key=lambda s: [int(x) for x in s.split(".")]),
        "figures": sorted({int(n) for n in FIGURE.findall(text)}),
        "tables": sorted({int(n) for n in TABLE.findall(text)}),
    }


def collect_blocks(lines: list[str], start_re: re.Pattern) -> dict[str, dict]:
    """Collect '(Cn)' blocks; a block ends at a blank line, bullet, experiment start or subheading."""
    blocks: dict[str, dict] = {}
    cur: dict | None = None
    for i, raw in enumerate(lines):
        line = raw.rstrip()
        m = start_re.match(line)
        if m:
            cur = {"id": m.group(1), "lines": [m.group(2)], "line": i}
            blocks.setdefault(cur["id"], cur)  # first definition wins
            continue
        if cur is None:
            continue
        if not line.strip() or SUBHEADING.match(line) or exp_start(line) or BULLET.match(line):
            cur = None
            continue
        cur["lines"].append(line)
    for b in blocks.values():
        b["end"] = b["line"] + len(b["lines"])
        text = join_lines(b.pop("lines"))
        b["text"] = text
        b["truncated"] = not text.endswith((".", ")", "]"))
    return blocks


def find_continuation(app_lines: list[str], start: int, taken: set[int]) -> tuple[str, int | None]:
    """A claim cut by a column/page break resumes later as an orphan paragraph naming its experiment."""
    for i in range(start, len(app_lines)):
        line = app_lines[i]
        if exp_start(line) or (SUBHEADING.match(line) and "A.4.2" in line):
            break
        if i in taken or CLAIM_START.match(line) or not CONTINUATION.search(line):
            continue
        # walk back to the paragraph start, forward to its end
        lo = i
        while lo - 1 > start and app_lines[lo - 1].strip() and (lo - 1) not in taken \
                and not SUBHEADING.match(app_lines[lo - 1]) and not CLAIM_START.match(app_lines[lo - 1]):
            lo -= 1
        hi = i
        while hi + 1 < len(app_lines) and app_lines[hi + 1].strip() and not SUBHEADING.match(app_lines[hi + 1]) \
                and not CLAIM_START.match(app_lines[hi + 1]) and not exp_start(app_lines[hi + 1]):
            hi += 1
        return join_lines(app_lines[lo:hi + 1]), lo
    return "", None


def parse_claims(app_lines: list[str]) -> list[dict]:
    blocks = collect_blocks(app_lines, CLAIM_START)
    taken = {i for b in blocks.values() for i in range(b["line"], b["end"])}
    out = []
    for cid, b in sorted(blocks.items(), key=lambda kv: int(kv[0])):
        text = b["text"]
        continuation = None
        if b["truncated"] and not expand_exp_refs(text):
            cont, at = find_continuation(app_lines, b["end"], taken)
            if cont:
                continuation = {"text": cont, "appendix_line": at}
                text = text + " […] " + cont
        r = refs(text)
        out.append({
            "id": f"C{cid}",
            "text": text,
            "experiments": expand_exp_refs(text),
            **r,
            "truncated": b["truncated"] and continuation is None,
            "continuation": continuation,
            "appendix_line": b["line"],
        })
    return out


def parse_shared(app_lines: list[str], claims: list[dict], experiments: list[dict]) -> dict:
    """Commands and files named in the appendix outside any claim/experiment block (set-up, workflow preamble)."""
    taken: set[int] = set()
    for e in experiments:
        taken.update(range(e["appendix_line"], e["_end"]))
    for c in claims:
        taken.add(c["appendix_line"])
    free = [l for i, l in enumerate(app_lines) if i not in taken and not CLAIM_START.match(l)]
    text = join_lines(free)
    commands = shell_commands(free, text)
    return {"commands": commands, "file_tokens": sorted(file_tokens(text, commands))}


def parse_experiments(app_lines: list[str]) -> list[dict]:
    # Experiments may span blank lines; collect from a start to the next start/subheading.
    starts = [(i, exp_start(l)) for i, l in enumerate(app_lines)]
    starts = [(i, m) for i, m in starts if m]
    exps: dict[str, dict] = {}
    for idx, (i, (eid, head)) in enumerate(starts):
        end = starts[idx + 1][0] if idx + 1 < len(starts) else len(app_lines)
        body = []
        for l in app_lines[i + 1:end]:
            if SUBHEADING.match(l) or CLAIM_START.match(l):
                break
            body.append(l.rstrip())
        if eid in exps and len(body) <= len(exps[eid]["_body"]):
            continue  # keep the richer block if an id is defined twice
        exps[eid] = {"_head": head, "_body": body, "line": i, "_end": i + 1 + len(body)}
    out = []
    for eid, e in sorted(exps.items(), key=lambda kv: int(kv[0])):
        head = e["_head"]
        body = e["_body"]
        text = join_lines([head] + body)
        # Files named after a [Results] marker are outputs, not entry points.
        howto, _, results = text.partition("[Results]") if RESULTS_MARKER.search(text) else (text, "", "")
        commands = shell_commands(body, howto)
        title_m = re.match(r"\[([^\]]+)\]", head)
        r = refs(text)
        time_m = TIME_COST.search(head) or TIME_COST.search(text)
        entry = file_tokens(howto, commands)
        outputs = file_tokens(results, []) - entry
        out.append({
            "id": f"E{eid}",
            "title": title_m.group(1) if title_m else head.split(":")[0][:80],
            "text": text,
            "time_cost": time_m.group(1).strip() if time_m else None,
            **r,
            "commands": commands,
            "file_tokens": sorted(entry),
            "output_tokens": sorted(outputs),
            "manual_hints": sorted({h.lower() for h in MANUAL_HINT.findall(text)}),
            "appendix_line": e["line"],
            "_end": e["_end"],
        })
    return out


class ArtifactIndex:
    def __init__(self, roots: list[Path]):
        self.roots = roots
        self.files: list[Path] = []
        # os.walk uses dirent types, so no per-file stat (matters on network/OneDrive mounts).
        for root in roots:
            for dirpath, dirnames, filenames in os.walk(root):
                dirnames[:] = [d for d in dirnames if d not in IGNORED_DIRS]
                self.files.extend(Path(dirpath, f) for f in filenames)
        self.by_name: dict[str, list[Path]] = {}
        for p in self.files:
            self.by_name.setdefault(p.name, []).append(p)
        self.make_targets = self._make_targets()

    def _make_targets(self) -> dict[str, list[Path]]:
        targets: dict[str, list[Path]] = {}
        for p in self.files:
            if p.name in ("Makefile", "GNUmakefile") or p.suffix == ".mk":
                try:
                    for line in p.read_text(errors="replace").splitlines():
                        m = re.match(r"^([\w./-]+)\s*:(?!=)", line)
                        if m:
                            targets.setdefault(m.group(1), []).append(p)
                except OSError:
                    pass
        return targets

    def rel(self, p: Path) -> str:
        for root in self.roots:
            try:
                return f"{root.name}/{p.relative_to(root)}"
            except ValueError:
                continue
        return str(p)

    def resolve(self, token: str) -> dict:
        clean = token.lstrip("./")
        # exact relative path under any root (also try dropping the first component,
        # since appendices often prefix the repository name).
        candidates = [clean]
        if "/" in clean:
            candidates.append(clean.split("/", 1)[1])
        for c in candidates:
            for root in self.roots:
                p = root / c
                if p.exists():
                    return {"token": token, "resolved": [self.rel(p)], "method": "path"}
        name = Path(clean).name
        if name in self.by_name:
            return {"token": token, "resolved": sorted(self.rel(p) for p in self.by_name[name])[:5], "method": "basename"}
        stem = Path(name).stem
        if stem:
            hits = sorted({self.rel(p) for p in self.files if p.stem.startswith(stem) and p.suffix in (".py", ".sh", ".R", ".ipynb")})
            if hits:
                return {"token": token, "resolved": hits[:5], "method": "stem-prefix"}
        close = difflib.get_close_matches(name, list(self.by_name), n=3, cutoff=0.6)
        suggestions = sorted({self.rel(p) for c in close for p in self.by_name[c]})[:3]
        return {"token": token, "resolved": [], "method": "unresolved", "suggestions": suggestions}

    def resolve_make(self, target: str) -> dict:
        hits = self.make_targets.get(target, [])
        if hits:
            return {"token": f"make {target}", "resolved": sorted(self.rel(p) for p in hits)[:5], "method": "make-target"}
        return self.resolve(target)


def paper_claim_candidates(body_lines: list[str]) -> list[dict]:
    """Noisy candidate list of quantitative/comparative sentences by section."""
    section = "front-matter"
    paragraphs: list[tuple[str, str]] = []
    buf: list[str] = []
    for line in body_lines:
        s = line.strip()
        hm = SECTION_HEADING.match(s)
        if hm:
            if buf:
                paragraphs.append((section, join_lines(buf)))
                buf = []
            section = f"{hm.group(1)} {hm.group(2).strip()}"
            continue
        if s.lower() == "abstract":
            section = "Abstract"
            continue
        if not s:
            if buf:
                paragraphs.append((section, join_lines(buf)))
                buf = []
            continue
        buf.append(s)
    if buf:
        paragraphs.append((section, join_lines(buf)))
    out = []
    for sec, para in paragraphs:
        for sent in re.split(r"(?<=[.!?])\s+(?=[A-Z(])", para):  # noqa: E501
            sent = sent.strip()
            if len(sent) < 40 or len(sent) > 400:
                continue
            if not re.search(r"\d", sent):
                continue
            if re.search(r"\[\d+\]\s*$", sent) or sent.startswith(("Figure", "Table")):
                continue
            if QUANT_HINT.search(sent) and re.search(r"\b(we|our|[A-Z][a-zA-Z]+)\b", sent):
                out.append({"section": sec, "sentence": sent})
    return out


def build_checks(claims, experiments, shared) -> list[dict]:
    checks = []
    exp_ids = {e["id"] for e in experiments}
    claimed = {eid for c in claims for eid in c["experiments"]}
    shared_ok = any(r["resolved"] for r in shared["references"])
    for c in claims:
        if not c["experiments"]:
            checks.append({"type": "claim-without-experiment", "severity": "error", "subject": c["id"],
                           "message": "Claim cites no experiment."})
        for eid in c["experiments"]:
            if eid not in exp_ids:
                checks.append({"type": "experiment-undefined", "severity": "error", "subject": c["id"],
                               "message": f"Claim cites {eid}, which is not defined in the appendix."})
        if c["truncated"]:
            checks.append({"type": "claim-text-truncated", "severity": "info", "subject": c["id"],
                           "message": "Claim text ends mid-sentence in extracted text (column/page break); verify in PDF."})
        if c["continuation"]:
            checks.append({"type": "claim-text-continued", "severity": "info", "subject": c["id"],
                           "message": f"Claim text was split by a page/column break; continuation taken from appendix text line {c['continuation']['appendix_line']}. Verify in PDF."})
    for r in shared["references"]:
        if not r["resolved"]:
            checks.append({"type": "unresolved-reference", "severity": "warning", "subject": "shared",
                           "message": f"Not found in artifact: {r['token']}" + (" (closest: " + ", ".join(r["suggestions"]) + ")" if r.get("suggestions") else "")})
    for e in experiments:
        if e["id"] not in claimed:
            checks.append({"type": "experiment-without-claim", "severity": "warning", "subject": e["id"],
                           "message": "Experiment is not cited by any claim."})
        for r in e["references"]:
            if r["resolved"]:
                continue
            msg = f"Not found in artifact: {r['token']}"
            if r.get("suggestions"):
                msg += " (closest: " + ", ".join(r["suggestions"]) + ")"
            checks.append({"type": "unresolved-reference", "severity": "warning", "subject": e["id"], "message": msg})
        for r in e["outputs"]:
            if not r["resolved"]:
                checks.append({"type": "output-not-shipped", "severity": "info", "subject": e["id"],
                               "message": f"Result file {r['token']} is not in the artifact (expected if generated at run time)."})
        if not e["commands"] and not e["file_tokens"]:
            if shared_ok:
                checks.append({"type": "shared-entry-point", "severity": "info", "subject": e["id"],
                               "message": "No experiment-specific command; relies on the shared entry point: " + ", ".join(shared["commands"] or shared["file_tokens"])})
            else:
                checks.append({"type": "no-entry-point", "severity": "warning", "subject": e["id"],
                               "message": "No command or file named for this experiment."})
        if e["manual_hints"]:
            checks.append({"type": "manual-or-external-step", "severity": "info", "subject": e["id"],
                           "message": "Wording suggests manual/external steps: " + ", ".join(e["manual_hints"])})
        text_nums = set(e["figures"]) | set(e["tables"])
        file_nums = {int(n) for r in e["references"] + e["outputs"] for p in r["resolved"] for n in FILE_NUMBER.findall(Path(p).name)}
        if text_nums and file_nums and text_nums.isdisjoint(file_nums):
            checks.append({"type": "figure-table-number-drift", "severity": "warning", "subject": e["id"],
                           "message": f"Appendix text cites {sorted(text_nums)} but resolved script names carry {sorted(file_nums)}."})
        if e["time_cost"] is None:
            checks.append({"type": "no-time-cost", "severity": "info", "subject": e["id"],
                           "message": "No time/resource cost stated."})
    return checks


def parse_review(review_md: str, review_file: str) -> dict | None:
    """Per-claim verdicts from the hand-written review table (first cell 'Cn', verdict cell starts with ✔/⚠/❌)."""
    if not review_md:
        return None
    verdicts = {}
    for line in review_md.splitlines():
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        if len(cells) >= 2 and re.fullmatch(r"C\d+", cells[0]):
            for cell in reversed(cells[1:]):
                if cell[:1] in "✔⚠❌":
                    verdicts[cells[0]] = {"verdict": cell[0], "note": cell[1:].strip()}
                    break
    return {"file": review_file, "verdicts": verdicts}


def render_md(data: dict, review_md: str = "") -> str:
    L = []
    L.append(f"# Claim–evidence map (structural): {data['inputs']['paper']}")
    L.append("")
    L.append(f"Generated by `anjo/claim_evidence.py` v{VERSION} on {data['generated_at']}. "
             "Structural extraction only — the `review` block is to be filled by the claim-evidence-map skill.")
    L.append("")
    a = data["appendix"]
    L.append(f"Appendix: {'found at text line ' + str(a['start_line']) if a['found'] else 'NOT FOUND'}; "
             f"artifact roots: {', '.join(data['inputs']['artifact_roots'])}")
    L.append("")
    sh = data["shared_entry_points"]
    if sh["commands"] or sh["file_tokens"]:
        L.append("## Shared entry points (named outside individual experiments)")
        L.append("")
        for c in sh["commands"]:
            L.append(f"- `{c}`")
        for r in sh["references"]:
            L.append(f"- `{r['token']}` → " + (", ".join(f"`{p}`" for p in r["resolved"]) if r["resolved"] else "not found"))
        L.append("")
    L.append("## Appendix claims")
    L.append("")
    L.append("| Claim | Text (trimmed) | Experiments | Sections | Figures | Tables |")
    L.append("|---|---|---|---|---|---|")
    for c in data["claims"]:
        t = c["text"][:160] + ("…" if len(c["text"]) > 160 else "")
        L.append(f"| {c['id']} | {t} | {', '.join(c['experiments']) or '—'} | {', '.join(c['sections']) or '—'} | "
                 f"{', '.join(map(str, c['figures'])) or '—'} | {', '.join(map(str, c['tables'])) or '—'} |")
    L.append("")
    L.append("## Experiments and resolved evidence")
    L.append("")
    L.append("| Exp. | Title | Time | Cited by | Figures/Tables | Commands | Resolved files | Unresolved | Outputs |")
    L.append("|---|---|---|---|---|---|---|---|---|")
    cited = {}
    for c in data["claims"]:
        for eid in c["experiments"]:
            cited.setdefault(eid, []).append(c["id"])
    for e in data["experiments"]:
        ft = ", ".join([f"Fig {n}" for n in e["figures"]] + [f"Tab {n}" for n in e["tables"]]) or "—"
        cmds = "<br>".join(f"`{c}`" for c in e["commands"]) or ("_shared_" if not e["file_tokens"] and sh["commands"] else "—")
        res = sorted({p for r in e["references"] for p in r["resolved"]})
        unres = [r["token"] for r in e["references"] if not r["resolved"]]
        outs = [f"`{r['token']}`" + ("" if r["resolved"] else " (not shipped)") for r in e["outputs"]]
        L.append(f"| {e['id']} | {e['title']} | {e['time_cost'] or '—'} | {', '.join(cited.get(e['id'], [])) or '—'} | {ft} | {cmds} | "
                 f"{'<br>'.join(f'`{p}`' for p in res) or '—'} | {', '.join(f'`{u}`' for u in unres) or '—'} | {', '.join(outs) or '—'} |")
    L.append("")
    L.append("## Structural checks")
    L.append("")
    if not data["checks"]:
        L.append("None.")
    for ch in data["checks"]:
        icon = {"error": "❌", "warning": "⚠", "info": "ℹ"}[ch["severity"]]
        L.append(f"- {icon} **{ch['subject']}** {ch['type']}: {ch['message']}")
    L.append("")
    L.append("## Paper claim candidates (heuristic, to be pruned)")
    L.append("")
    secs = {s for c in data["claims"] for s in c["sections"]}
    shown = 0
    for cand in data["paper_claim_candidates"]:
        sec_num = cand["section"].split(" ")[0]
        if cand["section"] == "Abstract" or sec_num in secs or any(sec_num.startswith(s + ".") or s.startswith(sec_num) for s in secs):
            L.append(f"- [{cand['section']}] {cand['sentence']}")
            shown += 1
    L.append("")
    L.append(f"{shown} shown of {len(data['paper_claim_candidates'])} candidates (all in JSON).")
    L.append("")
    L.append("## Review (semantic; filled by the skill)")
    L.append("")
    if review_md:
        L.append(f"_Merged from `{data['inputs']['review_file']}`._")
        L.append("")
        L.append(review_md.rstrip())
    else:
        L.append("_Not yet performed._")
    return "\n".join(L) + "\n"


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--paper", required=True, type=Path, help="paper PDF or text")
    ap.add_argument("--appendix", type=Path, help="separate appendix PDF/text (default: locate inside paper)")
    ap.add_argument("--artifact", action="append", type=Path, required=True, help="artifact root (repeatable)")
    ap.add_argument("--appendix-heading", default=APPENDIX_HEADING, help="regex for the appendix heading line")
    ap.add_argument("--out", type=Path, required=True, help="output directory")
    ap.add_argument("--basename", default="claim-evidence", help="output file base name")
    args = ap.parse_args()

    paper_text = paper_to_text(args.paper)
    paper_lines = paper_text.splitlines()
    if args.appendix:
        app_lines = paper_to_text(args.appendix).splitlines()
        body_lines = paper_lines
        start = 0
        found = True
        source = str(args.appendix)
    else:
        start = find_appendix(paper_lines, args.appendix_heading)
        found = start is not None
        app_lines = paper_lines[start:] if found else []
        body_lines = paper_lines[:start] if found else paper_lines
        source = "in-paper" if found else "none"

    roots = [Path(os.path.normpath(p)) for p in args.artifact]
    for r in roots:
        if not r.is_dir():
            sys.exit(f"artifact root not found: {r}")
    index = ArtifactIndex(roots)

    claims = parse_claims(app_lines)
    experiments = parse_experiments(app_lines)
    shared = parse_shared(app_lines, claims, experiments)

    def resolve_all(commands: list[str], tokens: list[str]) -> list[dict]:
        refs_out, seen = [], set()
        for cmd in commands:
            mt = MAKE_TARGET.search(cmd)
            if mt and mt.group(1) not in seen:
                seen.add(mt.group(1))
                refs_out.append(index.resolve_make(mt.group(1)))
        for tok in tokens:
            if tok not in seen:
                seen.add(tok)
                refs_out.append(index.resolve(tok))
        return refs_out

    shared["references"] = resolve_all(shared["commands"], shared["file_tokens"])
    for e in experiments:
        e["references"] = resolve_all(e["commands"], e["file_tokens"])
        e["outputs"] = resolve_all([], e["output_tokens"])
        del e["_end"]

    exp_by_id = {e["id"]: e for e in experiments}
    shared_ok = any(r["resolved"] for r in shared["references"])
    links = []
    for c in claims:
        for eid in c["experiments"]:
            e = exp_by_id.get(eid)
            if e is None:
                status = "experiment-missing"
            elif not e["references"]:
                status = "shared-entry-point" if shared_ok else "no-entry-point"
            elif all(r["resolved"] for r in e["references"]):
                status = "resolved"
            else:
                status = "partially-resolved"
            links.append({"claim": c["id"], "experiment": eid, "status": status})

    checks = build_checks(claims, experiments, shared)
    json_path = args.out / f"{args.basename}.json"
    review_path = args.out / f"{args.basename}.review.md"
    # The semantic review is hand-written in the companion file and merged on every run.
    review_md = review_path.read_text(encoding="utf-8") if review_path.exists() else ""
    data = {
        "generated_by": "anjo/claim_evidence.py",
        "version": VERSION,
        "generated_at": dt.date.today().isoformat(),
        "inputs": {
            "paper": str(args.paper),
            "appendix_source": source,
            "artifact_roots": [str(r) for r in roots],
            "artifact_file_count": len(index.files),
            "review_file": str(review_path),
        },
        "appendix": {"found": found, "start_line": start if found else None,
                     "subheadings": [l.strip() for l in app_lines if SUBHEADING.match(l)][:40]},
        "claims": claims,
        "experiments": experiments,
        "shared_entry_points": shared,
        "links": links,
        "checks": checks,
        "paper_claim_candidates": paper_claim_candidates(body_lines),
        "review": parse_review(review_md, str(review_path)),
    }
    args.out.mkdir(parents=True, exist_ok=True)
    json_path.write_text(json.dumps(data, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
    (args.out / f"{args.basename}.md").write_text(render_md(data, review_md), encoding="utf-8")
    print(f"{len(claims)} claims, {len(experiments)} experiments, {len(checks)} checks -> {args.out}/{args.basename}.{{json,md}}")


if __name__ == "__main__":
    main()
