#!/usr/bin/env python3
"""Validate Triple-A claim maps and render them as the Claim Trace page.

A claim map (schema ``triple-a/claim-map@1``) records, for one paper, the
artifact appendix's major claims, its experiments, the result-bearing figures,
tables and sections of the paper, the links between them, and reviewer
findings. See ``../references/schema.md``.

This script has three commands:

* ``validate`` checks structure and referential integrity (errors) and derives
  mechanical link checks, such as paper results no experiment reproduces
  (reported, not fatal).
* ``render`` validates, attaches the derived checks and summary statistics,
  and injects all maps into the HTML template as one self-contained page.
* ``checklist`` writes a Markdown worksheet listing every claim with its
  experiments, evidence and related findings, for verification by a person.

Only the Python standard library is used.

Examples
--------
Validate every map in the examples collection::

    python3 .claude/skills/claim-evidence-map/scripts/claim_map.py validate \
        appendix-paper-examples/claim-maps

Render the page::

    python3 .claude/skills/claim-evidence-map/scripts/claim_map.py render \
        appendix-paper-examples/claim-maps \
        --out appendix-paper-examples/claim-maps/index.html

Write the human verification worksheet::

    python3 .claude/skills/claim-evidence-map/scripts/claim_map.py checklist \
        appendix-paper-examples/claim-maps \
        --out appendix-paper-examples/claim-maps/claim-verification.md
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from datetime import date
from pathlib import Path
from typing import Any

SCHEMA_ID = "triple-a/claim-map@1"
SKILL_DIR = Path(__file__).resolve().parent.parent
DEFAULT_TEMPLATE = SKILL_DIR / "assets" / "claim-trace.html"
DATA_TOKEN = "__CLAIM_MAP_DATA__"

SEVERITIES = ("critical", "warning", "note", "strength")
EVIDENCE_KINDS = ("figure", "table", "section")
ID_PATTERN = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._#-]*$")


class MapErrors(Exception):
    """Raised when a claim map has structural errors."""

    def __init__(self, path: Path, errors: list[str]) -> None:
        super().__init__(f"{path}: {len(errors)} error(s)")
        self.path = path
        self.errors = errors


# --------------------------------------------------------------------------- #
# Loading
# --------------------------------------------------------------------------- #


def collect_paths(inputs: list[str]) -> list[Path]:
    """Expand directories to their ``*.json`` files, sorted by name."""
    paths: list[Path] = []
    for raw in inputs:
        path = Path(raw)
        if path.is_dir():
            paths.extend(sorted(path.glob("*.json")))
        elif path.is_file():
            paths.append(path)
        else:
            raise SystemExit(f"error: no such file or directory: {raw}")
    if not paths:
        raise SystemExit("error: no claim-map JSON files found")
    return paths


def load_map(path: Path) -> dict[str, Any]:
    try:
        with path.open(encoding="utf-8") as handle:
            data = json.load(handle)
    except json.JSONDecodeError as exc:
        raise MapErrors(path, [f"invalid JSON: {exc}"]) from exc
    if not isinstance(data, dict):
        raise MapErrors(path, ["top-level value must be an object"])
    return data


# --------------------------------------------------------------------------- #
# Structural validation
# --------------------------------------------------------------------------- #


def _require(obj: dict[str, Any], key: str, kind: type | tuple[type, ...], where: str, errors: list[str]) -> Any:
    if key not in obj:
        errors.append(f"{where}: missing required field '{key}'")
        return None
    value = obj[key]
    if value is not None and not isinstance(value, kind):
        errors.append(f"{where}.{key}: expected {getattr(kind, '__name__', kind)}")
        return None
    return value


def _check_page(page: Any, where: str, first: int, last: int, errors: list[str]) -> None:
    if not isinstance(page, int):
        errors.append(f"{where}: page must be an integer (printed page number)")
    elif first and last and not first <= page <= last:
        errors.append(f"{where}: page {page} is outside the paper's pages {first}-{last}")


def validate_structure(data: dict[str, Any]) -> list[str]:
    errors: list[str] = []

    if data.get("schema") != SCHEMA_ID:
        errors.append(f"schema: expected '{SCHEMA_ID}'")
    _require(data, "example_id", str, "map", errors)

    paper = _require(data, "paper", dict, "map", errors) or {}
    for key in ("title", "short_title", "venue", "doi"):
        _require(paper, key, str, "paper", errors)
    pages = _require(paper, "pages", dict, "paper", errors) or {}
    first, last = pages.get("first", 0), pages.get("last", 0)
    if not (isinstance(first, int) and isinstance(last, int) and 0 < first <= last):
        errors.append("paper.pages: need integer 'first' <= 'last'")
        first = last = 0

    appendix = _require(data, "appendix", dict, "map", errors) or {}
    apx_pages = _require(appendix, "pages", dict, "appendix", errors) or {}
    for key in ("first", "last"):
        if key in apx_pages:
            _check_page(apx_pages[key], f"appendix.pages.{key}", first, last, errors)
    for i, section in enumerate(appendix.get("sections") or []):
        where = f"appendix.sections[{i}]"
        _require(section, "id", str, where, errors)
        _require(section, "present", bool, where, errors)

    seen: dict[str, str] = {}

    def register(item: dict[str, Any], where: str) -> str | None:
        item_id = _require(item, "id", str, where, errors)
        if item_id is None:
            return None
        if not ID_PATTERN.match(item_id):
            errors.append(f"{where}.id: '{item_id}' has characters outside [A-Za-z0-9._#-]")
        if item_id in seen:
            errors.append(f"{where}.id: '{item_id}' already used by {seen[item_id]}")
        seen[item_id] = where
        return item_id

    evidence = _require(data, "evidence", list, "map", errors) or []
    claims = _require(data, "claims", list, "map", errors) or []
    experiments = _require(data, "experiments", list, "map", errors) or []
    findings = _require(data, "findings", list, "map", errors) or []

    evidence_ids, claim_ids, experiment_ids = set(), set(), set()
    for i, item in enumerate(evidence):
        where = f"evidence[{i}]"
        if (item_id := register(item, where)) is not None:
            evidence_ids.add(item_id)
        if item.get("kind") not in EVIDENCE_KINDS:
            errors.append(f"{where}.kind: expected one of {', '.join(EVIDENCE_KINDS)}")
        _require(item, "label", str, where, errors)
        _require(item, "caption", str, where, errors)
        _check_page(item.get("page"), f"{where}.page", first, last, errors)
        if isinstance(item.get("elided"), dict):
            _require(item["elided"], "quote", str, f"{where}.elided", errors)

    for i, item in enumerate(claims):
        where = f"claims[{i}]"
        if (item_id := register(item, where)) is not None:
            claim_ids.add(item_id)
        _require(item, "text", str, where, errors)
        _check_page(item.get("page"), f"{where}.page", first, last, errors)
        _require(item, "experiments", list, where, errors)
        _require(item, "cites", list, where, errors)

    for i, item in enumerate(experiments):
        where = f"experiments[{i}]"
        if (item_id := register(item, where)) is not None:
            experiment_ids.add(item_id)
        _require(item, "title", str, where, errors)
        _require(item, "description", str, where, errors)
        _check_page(item.get("page"), f"{where}.page", first, last, errors)
        _require(item, "evidence", list, where, errors)
        _require(item, "commands", list, where, errors)
        _require(item, "expected", str, where, errors)
        time = _require(item, "time", dict, where, errors) or {}
        _require(time, "text", str, f"{where}.time", errors)
        for key in ("compute_seconds", "human_seconds"):
            if key in time and not isinstance(time[key], (int, float)):
                errors.append(f"{where}.time.{key}: expected a number of seconds")

    def check_refs(values: Any, allowed: set[str], where: str, target: str) -> None:
        for value in values or []:
            if value not in allowed:
                errors.append(f"{where}: unknown {target} id '{value}'")

    for i, item in enumerate(claims):
        check_refs(item.get("experiments"), experiment_ids, f"claims[{i}].experiments", "experiment")
        check_refs(item.get("cites"), evidence_ids, f"claims[{i}].cites", "evidence")
    for i, item in enumerate(experiments):
        check_refs(item.get("evidence"), evidence_ids, f"experiments[{i}].evidence", "evidence")
        check_refs(item.get("evaluates"), claim_ids, f"experiments[{i}].evaluates", "claim")

    all_ids = evidence_ids | claim_ids | experiment_ids
    finding_ids: set[str] = set()
    for i, item in enumerate(findings):
        where = f"findings[{i}]"
        finding_id = _require(item, "id", str, where, errors)
        if finding_id in finding_ids:
            errors.append(f"{where}.id: duplicate finding id '{finding_id}'")
        finding_ids.add(finding_id)
        if item.get("severity") not in SEVERITIES:
            errors.append(f"{where}.severity: expected one of {', '.join(SEVERITIES)}")
        _require(item, "summary", str, where, errors)
        check_refs(item.get("targets"), all_ids, f"{where}.targets", "claim/experiment/evidence")
        for j, citation in enumerate(item.get("citations") or []):
            _check_page(citation.get("page"), f"{where}.citations[{j}].page", first, last, errors)
            _require(citation, "quote", str, f"{where}.citations[{j}]", errors)

    return errors


# --------------------------------------------------------------------------- #
# Derived link checks
# --------------------------------------------------------------------------- #


def derive_checks(data: dict[str, Any]) -> list[dict[str, Any]]:
    """Mechanical checks computed from the links alone, grouped by check code."""
    claims = data["claims"]
    experiments = data["experiments"]
    evidence = data["evidence"]
    by_experiment = {e["id"]: e for e in experiments}

    groups: dict[str, dict[str, Any]] = {}

    def add(code: str, message: str, target: str) -> None:
        group = groups.setdefault(code, {"code": code, "message": message, "targets": []})
        if target not in group["targets"]:
            group["targets"].append(target)

    claimed_experiments = {x for c in claims for x in c["experiments"]}
    reached = {ev for e in experiments for ev in e["evidence"]}

    for claim in claims:
        if not claim["experiments"]:
            add("claim-without-experiment", "Claims that name no experiment", claim["id"])
        produced = {ev for x in claim["experiments"] for ev in by_experiment[x]["evidence"]}
        for cited in claim["cites"]:
            if cited not in produced:
                add("cited-not-reproduced", "Evidence a claim cites that none of its experiments produces", f"{claim['id']}→{cited}")

    for experiment in experiments:
        if experiment["id"] not in claimed_experiments:
            add("experiment-without-claim", "Experiments no claim relies on", experiment["id"])
        if not experiment["evidence"]:
            add("experiment-without-evidence", "Experiments that point to no figure, table or section", experiment["id"])
        if not experiment.get("expected"):
            add("no-expected-result", "Experiments with no stated expected result", experiment["id"])
        evaluates = experiment.get("evaluates")
        if evaluates is not None:
            back = {c["id"] for c in claims if experiment["id"] in c["experiments"]}
            if set(evaluates) != back:
                add("evaluates-mismatch", "Experiments whose “use this to evaluate” line disagrees with the claims", experiment["id"])

    for item in evidence:
        if item["id"] not in reached and not item.get("elided"):
            add("evidence-unreached", "Paper results no experiment reproduces", item["id"])
        if item.get("elided"):
            add("evidence-elided", "Paper results the appendix deliberately leaves out", item["id"])

    for section in data["appendix"].get("sections") or []:
        if not section.get("present"):
            add("appendix-section-missing", "Template sections absent from the appendix", section["id"])

    return list(groups.values())


def summarize(data: dict[str, Any]) -> dict[str, Any]:
    experiments = data["experiments"]
    evidence = data["evidence"]
    reached = {ev for e in experiments for ev in e["evidence"]}
    countable = [item for item in evidence if not item.get("elided")]
    severities = {s: 0 for s in SEVERITIES}
    for finding in data["findings"]:
        severities[finding["severity"]] += 1
    return {
        "claims": len(data["claims"]),
        "experiments": len(experiments),
        "evidence_total": len(countable),
        "evidence_reached": sum(1 for item in countable if item["id"] in reached),
        "evidence_elided": len(evidence) - len(countable),
        "compute_seconds": sum(e["time"].get("compute_seconds", 0) for e in experiments),
        "human_seconds": sum(e["time"].get("human_seconds", 0) for e in experiments),
        "findings": severities,
    }


# --------------------------------------------------------------------------- #
# Commands
# --------------------------------------------------------------------------- #


def check_all(paths: list[Path]) -> tuple[list[dict[str, Any]], bool]:
    maps: list[dict[str, Any]] = []
    ok = True
    for path in paths:
        try:
            data = load_map(path)
            errors = validate_structure(data)
            if errors:
                raise MapErrors(path, errors)
        except MapErrors as exc:
            ok = False
            print(f"FAIL {exc.path}", file=sys.stderr)
            for error in exc.errors:
                print(f"  error: {error}", file=sys.stderr)
            continue

        data["derived"] = derive_checks(data)
        data["stats"] = summarize(data)
        maps.append(data)

        stats = data["stats"]
        print(
            f"ok   {path}  claims={stats['claims']} experiments={stats['experiments']} "
            f"reached={stats['evidence_reached']}/{stats['evidence_total']} "
            f"findings={sum(stats['findings'].values())}"
        )
        for group in data["derived"]:
            print(f"  check {group['code']}: {', '.join(group['targets'])}")
    return maps, ok


def cmd_validate(args: argparse.Namespace) -> int:
    _, ok = check_all(collect_paths(args.maps))
    return 0 if ok else 1


def cmd_render(args: argparse.Namespace) -> int:
    maps, ok = check_all(collect_paths(args.maps))
    if not ok:
        print("error: fix the errors above before rendering", file=sys.stderr)
        return 1

    template_path = Path(args.template)
    template = template_path.read_text(encoding="utf-8")
    if template.count(DATA_TOKEN) != 1:
        print(f"error: template must contain {DATA_TOKEN} exactly once", file=sys.stderr)
        return 1

    payload = {"generated": date.today().isoformat(), "schema": SCHEMA_ID, "maps": maps}
    # Keep the JSON inert inside <script type="application/json">.
    blob = json.dumps(payload, ensure_ascii=False, separators=(",", ":")).replace("</", "<\\/")
    out = Path(args.out)
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(template.replace(DATA_TOKEN, blob), encoding="utf-8")
    print(f"wrote {out} ({len(maps)} map(s))")
    return 0


VERDICTS = (
    ("Supported", "the paper's evidence backs the claim as worded."),
    ("Partly supported", "it holds only under a condition, variant or configuration the claim leaves out."),
    ("Unsupported", "the paper's evidence does not back the claim, or contradicts it."),
    ("Can't verify", "the evidence the claim relies on is not in the paper (e.g. an unresolved citation)."),
)


def _md(text: str) -> str:
    """Escape the few characters that change meaning in running Markdown."""
    return text.replace("\\", "\\\\").replace("*", "\\*")


def _pages(values: list[int]) -> str:
    unique = sorted(set(values))
    if not unique:
        return ""
    return ("p. " if len(unique) == 1 else "pp. ") + ", ".join(str(p) for p in unique)


def _page_range(pages: dict[str, int]) -> str:
    if pages["first"] == pages["last"]:
        return f"p. {pages['first']}"
    return f"pp. {pages['first']}–{pages['last']}"


def _duration(seconds: float) -> str:
    seconds = round(seconds)
    if seconds < 60:
        return f"{seconds} s"
    if seconds < 3600:
        minutes, rest = divmod(seconds, 60)
        return f"{minutes} min {rest} s" if rest else f"{minutes} min"
    hours, rest = divmod(seconds, 3600)
    minutes = round(rest / 60)
    return f"{hours} h {minutes} min" if minutes else f"{hours} h"


def checklist_markdown(maps: list[dict[str, Any]], maps_dir: str) -> str:
    total = sum(len(m["claims"]) for m in maps)
    out: list[str] = []
    add = out.append

    add("# Claim verification worksheet")
    add("")
    add(
        f"Every major claim from the artifact appendices in `{maps_dir}`, for a person to check against the papers. "
        f"{total} claims across {len(maps)} papers. Generated on {date.today().isoformat()} by "
        "`claim_map.py checklist`; regenerating refuses to overwrite a filled-in copy unless `--force` is given."
    )
    add("")
    add("## How to verify a claim")
    add("")
    add("1. Open the paper PDF at the appendix page shown and confirm the quoted claim matches the printed text.")
    add("2. Confirm the experiments and paper evidence listed are the ones the appendix names; note any the map missed.")
    add("3. Read the cited figures, tables and sections in the paper body, and the points to check.")
    add("4. Tick one verdict and write the reason with page numbers. Judge the paper's evidence only; running the artifact is a separate step.")
    add("")
    add("Verdicts:")
    add("")
    for name, meaning in VERDICTS:
        add(f"- **{name}**: {meaning}")
    add("")
    add("Verifier: ______________________  Date: ____________")
    add("")
    add("## Papers")
    add("")
    add("| Paper | Venue | Claims | PDF | Appendix |")
    add("|---|---|---|---|---|")
    for m in maps:
        p = m["paper"]
        pdf = f"`appendix-paper-examples/{p['local_pdf']}`" if p.get("local_pdf") else "–"
        add(f"| [{p['short_title']}](#{_anchor(p['short_title'])}) | {p['venue']} | {len(m['claims'])} | {pdf} | {_page_range(m['appendix']['pages'])} |")

    for m in maps:
        p, a, apx = m["paper"], m["artifact"], m["appendix"]
        by_id = {x["id"]: x for x in m["claims"] + m["experiments"] + m["evidence"]}
        reached = {ev for e in m["experiments"] for ev in e["evidence"]}

        add("")
        add("---")
        add("")
        add(f"## {p['short_title']}")
        add("")
        add(f"**{_md(p['title'])}**  ")
        add(f"{', '.join(p['authors'])}  ")
        add(f"{p['venue']} · paper DOI `{p['doi']}` · artifact DOI `{a['doi']}` · appendix {_page_range(apx['pages'])}")
        add("")

        unreached = [e for e in m["evidence"] if e["id"] not in reached and not e.get("elided")]
        elided = [e for e in m["evidence"] if e.get("elided")]
        general = [f for f in m["findings"] if not f["targets"] and f["severity"] != "strength"]
        if unreached or elided or general:
            add("Paper-level points to check:")
            add("")
            for e in unreached:
                add(f"- [ ] {e['label']} (p. {e['page']}) is a result in the paper that no claim's experiment reproduces. Confirm, or note which claim it belongs to.")
            for e in elided:
                add(f"- [ ] {e['label']} (p. {e['page']}) is left out by the authors: “{_md(e['elided']['quote'])}” (p. {e['elided']['page']}). Confirm the justification holds.")
            for f in general:
                add(f"- [ ] {f['severity'].capitalize()} {f['id']}: {_md(f['summary'])}")
            add("")

        for claim in m["claims"]:
            title = f"{claim['id']} · {claim['label']}" if claim.get("label") else claim["id"]
            add(f"### {p['short_title']} {title}")
            add("")
            add(f"Appendix p. {claim['page']}")
            add("")
            add(f"> {_md(claim['text'])}")
            add("")

            add("**Tested by**")
            add("")
            if not claim["experiments"]:
                add("- *The claim names no experiment.*")
            for xid in claim["experiments"]:
                e = by_id[xid]
                time = e["time"]["text"]
                add(f"- **{e['id']} {_md(e['title'])}** ({_md(time)}, appendix p. {e['page']})"
                    + (" — interactive" if e.get("interactive") else ""))
                if e["commands"]:
                    add(f"  - Run: {', '.join('`' + c + '`' for c in e['commands'])}")
                if e.get("expected"):
                    add(f"  - Expected result, as stated: “{_md(e['expected'])}”")
                else:
                    add("  - Expected result: *not stated in the appendix.*")
            add("")

            add("**Evidence in the paper**")
            add("")
            produced = [ev for xid in claim["experiments"] for ev in by_id[xid]["evidence"]]
            evidence_ids = list(dict.fromkeys(claim["cites"] + produced))
            if not evidence_ids:
                add("- *No figure, table or section is linked.*")
            for vid in evidence_ids:
                v = by_id[vid]
                how = []
                if vid in claim["cites"]:
                    how.append("cited by the claim")
                if vid in produced:
                    how.append("produced by " + ", ".join(x for x in claim["experiments"] if vid in by_id[x]["evidence"]))
                add(f"- {v['label']}, §{v['section']}, p. {v['page']} ({'; '.join(how)}): {_md(v['caption'])}")
            add("")

            related_ids = {claim["id"], *claim["experiments"], *evidence_ids}
            related = [f for f in m["findings"] if f["severity"] != "strength" and related_ids & set(f["targets"])]
            if related:
                add("**Points to check** (from the claim map's findings)")
                add("")
                for f in related:
                    cited = _pages([c["page"] for c in f.get("citations") or []])
                    add(f"- {f['severity'].capitalize()} {f['id']} ({', '.join(t for t in f['targets'] if t in related_ids)}): "
                        f"{_md(f['summary'])}" + (f" See {cited}." if cited else ""))
                add("")

            add("**Verification**")
            add("")
            add(f"- [ ] Quoted claim matches the appendix (p. {claim['page']})")
            add("- [ ] Linked experiments and evidence match what the appendix names")
            add("- Verdict (tick one):")
            for name, _ in VERDICTS:
                add(f"  - [ ] {name}")
            add("- Pages checked:")
            add("- Reason:")
            add("")

    return "\n".join(out).rstrip() + "\n"


def _anchor(heading: str) -> str:
    return re.sub(r"[^a-z0-9 -]", "", heading.lower()).strip().replace(" ", "-")


def cmd_checklist(args: argparse.Namespace) -> int:
    out = Path(args.out)
    if out.exists() and not args.force:
        print(f"error: {out} exists and may hold a verifier's notes; pass --force to overwrite", file=sys.stderr)
        return 1
    maps, ok = check_all(collect_paths(args.maps))
    if not ok:
        print("error: fix the errors above before generating the worksheet", file=sys.stderr)
        return 1
    source = ", ".join(args.maps)
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(checklist_markdown(maps, source), encoding="utf-8")
    print(f"wrote {out} ({sum(len(m['claims']) for m in maps)} claims)")
    return 0


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    sub = parser.add_subparsers(dest="command", required=True)

    validate = sub.add_parser("validate", help="check claim maps and print derived link checks")
    validate.add_argument("maps", nargs="+", help="claim-map JSON files or directories")
    validate.set_defaults(func=cmd_validate)

    render = sub.add_parser("render", help="validate and render the Claim Trace HTML page")
    render.add_argument("maps", nargs="+", help="claim-map JSON files or directories")
    render.add_argument("--out", required=True, help="output HTML path")
    render.add_argument("--template", default=str(DEFAULT_TEMPLATE), help="HTML template path")
    render.set_defaults(func=cmd_render)

    checklist = sub.add_parser("checklist", help="write a Markdown worksheet for verifying every claim by hand")
    checklist.add_argument("maps", nargs="+", help="claim-map JSON files or directories")
    checklist.add_argument("--out", required=True, help="output Markdown path")
    checklist.add_argument("--force", action="store_true", help="overwrite an existing worksheet")
    checklist.set_defaults(func=cmd_checklist)
    return parser


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    return args.func(args)


if __name__ == "__main__":
    sys.exit(main())
