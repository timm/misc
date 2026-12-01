---
name: claim-evidence-map
description: Build a claim–evidence map for a paper with an artifact appendix — extract the appendix's major claims and experiments verbatim, link them to the paper's result figures, tables and sections, record page-cited findings where claims, expectations and evidence disagree, then validate and render the Claim Trace visualization. Use when asked to link paper claims to artifact evidence, check an appendix's claim coverage, compare appendices, or visualize/critique an artifact appendix (Triple-A use cases 3, 5 and 7).
---

# Claim–evidence map

Produces `L` in the Triple-A notation `P, A ⇒ L`: a JSON claim map per paper plus the rendered Claim Trace page. The map is evidence, not opinion — every text field is quoted from the paper and every finding cites a printed page.

## Inputs

- The paper PDF (with in-paper appendix) or the paper plus a separate appendix PDF. In this repository, look the paper up in `appendix-paper-examples/examples.json` (`paper.local_pdf`, `paper.local_appendix`, `appendix_form`).
- The venue's appendix standard if known (for EuroSys 2022: `appendix-paper-specifications/eurosys22_artifact_appendix_instructions.md`).

## Outputs

- `appendix-paper-examples/claim-maps/<example-id>.json` — one map per paper, schema in [references/schema.md](references/schema.md).
- `appendix-paper-examples/claim-maps/index.html` — the Claim Trace page for all maps in that folder.
- `appendix-paper-examples/claim-maps/claim-verification.md` — a worksheet listing every claim for a person to verify (verdicts: Supported, Partly supported, Unsupported, Can't verify).

## Workflow

1. **Read the whole paper, not only the appendix.** Mismatches live between the appendix and the evaluation section. Read every page of the PDF (the Read tool takes `pages`, at most 20 per call). Extract text for exact quoting — e.g. `uv run --no-project --with pypdf==5.1.0 python -c ...` into the scratchpad — and check extracted text against the rendered page where layout (math, ligatures, hyphenation) may have garbled it.

2. **Record the appendix as written.** Fill `appendix`: printed page range, the template sections present or absent, and the access, hardware, software, set-up, workflow and reusability text, quoted. Put commands in `workflow.commands` exactly as printed (normalize only typographic minus signs and letter-spaced code).

3. **Extract claims verbatim.** One entry per major claim, keeping the authors' IDs (`C1`, …). Keep the full sentence including its "we show this in experiment (E1) … Figure 3" pointer. `experiments` lists the experiments the claim names; `cites` lists the paper evidence the claim names. If the appendix has no claim IDs, assign `C1…` in order and say so in `provenance.method`.

4. **Extract experiments verbatim.** Title, stated time (`time.text` as printed, plus `compute_seconds` / `human_seconds` converted), description, commands, output locations, and the expected result. Set `expected` to `null` when the appendix gives none — do not paraphrase a figure caption into an expectation. If the experiment says "use this to evaluate claim (C1)", record `evaluates`.

5. **Inventory the paper's evidence.** Every result-bearing figure and table, plus result sections that have no figure (bug reports, robustness runs, use cases). Leave out design and architecture diagrams, API tables and variant tables. Captions verbatim; `page` is the printed proceedings page, not the PDF index. Mark results the authors explicitly leave out of the artifact with `elided` and their quote.

6. **Link only what the appendix states.** `claims[].experiments`, `claims[].cites` and `experiments[].evidence` come from explicit statements. If a link is plausible but unstated (a script that probably also produces Table 3), leave it unlinked and write a finding with "Uncertain:" in its detail.

7. **Cross-check against the paper and write findings.** Use [references/review-rubric.md](references/review-rubric.md). For each claim compare its numbers, conditions and scope with the evaluation text, the experiment's expected result, and the stated hardware and software. Every finding needs a severity, a category, the IDs it concerns, a one-sentence summary, and citations `{page, quote}` copied exactly. Record at least one `strength` when the appendix does something worth copying.

8. **Validate, then render.** From the repository root:

   ```bash
   uv run --no-project --python 3.11.9 python .claude/skills/claim-evidence-map/scripts/claim_map.py validate appendix-paper-examples/claim-maps
   uv run --no-project --python 3.11.9 python .claude/skills/claim-evidence-map/scripts/claim_map.py render appendix-paper-examples/claim-maps --out appendix-paper-examples/claim-maps/index.html
   ```

   `validate` fails on structural errors (unknown IDs, pages outside the paper, missing fields) and prints derived link checks: claims with no experiment, experiments no claim uses, results no experiment reproduces, missing expected results, absent template sections. Derived checks are facts about the links — review each one, and turn the ones that matter into findings rather than repeating them all.

9. **Prepare human verification.** Generate the worksheet; it refuses to overwrite an existing, possibly filled-in copy unless `--force` is passed:

   ```bash
   uv run --no-project --python 3.11.9 python .claude/skills/claim-evidence-map/scripts/claim_map.py checklist appendix-paper-examples/claim-maps --out appendix-paper-examples/claim-maps/claim-verification.md
   ```

10. **Publish or hand over.** The rendered HTML is self-contained (fonts from Google Fonts); publish it as an Artifact when the result is meant for others, and report counts, critical findings and anything marked uncertain.

## Rules

- Never invent a claim, link, number, command or page. Missing information is recorded as `null`, an absent section, or a finding.
- Quote, don't paraphrase, in `text`, `description`, `expected`, `caption`, appendix fields and citations. Summaries and details in findings are your words.
- Keep severities honest: *critical* only when an evaluator following the appendix would reach a different verdict than the claim states.
- Reading figures by eye is not a citation. Quote the text or a printed data label; if only the plot shows it, say "read from the figure" in the detail.
- Keep one map per paper and keep IDs stable across edits so page links (`index.html#<example-id>/<ID>`) keep working.
- Changing the page design means editing `assets/claim-trace.html`; changing the data contract means updating `references/schema.md`, `scripts/claim_map.py` and the existing maps together.
