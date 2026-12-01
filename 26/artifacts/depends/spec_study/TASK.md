# Task: write ONE paper in the claim-lineage DSL (SPEC v1.0) and log every point where the SPEC fails

Inputs: the SPEC (/Users/timm/gits/Agentic-Aritfact-Appendicies/anjo/language/SPEC.md), the checker (node /Users/timm/gits/Agentic-Aritfact-Appendicies/anjo/language/check.js FILE.dsl), the paper PDF. No artifact package is provided; do not add `artifact:` lines. Read the PDF with `pdftotext -layout` (use -f/-l per page for line numbers). Run nothing except pdftotext and check.js.

Do NOT bend the notation to make things fit. Where the SPEC cannot express something, write the nearest legal line, mark it with `-- SPECFAIL:<class>` at the end of the gloss, and log it. The point of the study is the log.

## Steps
1. Read the paper. List its major claims: abstract claims, contributions, each RQ's headline finding, key numbers.
2. Write `<slug>.dsl` following the SPEC strictly: header (paper:, title:, venue:, system: if any, name: lines), then the tree. Use the SPEC's verbs, relations, families, locus tokens exactly. Every claim gets a locus with page and, where possible, line.
3. Run check.js on it. Fix parse errors. Refinement warnings that come from a genuine mismatch between the SPEC and the paper are NOT to be fixed by distortion: leave the line, keep the warning, log it.
4. Write `<slug>.fail.json`:
{"paper":"<slug>","kind":"<method kind given>","n_claims":N,"n_expressible_clean":k,
 "fails":[{"claim":"<claim text, <=25 words>","locus":"p.. l..","class":"<class>","nearest_dsl":"<the line you wrote>","what_is_missing":"<one sentence>","proposal":"<one sentence: what SPEC change would fix it>"}],
 "checker_warnings":[...verbatim...],
 "new_measures_used":[...], "new_verbs_wanted":[...], "notes":"one line"}

## Failure classes (use exactly these; add a new one only if none fits and say so)
NO-VERB          no verb in the SPEC list fits the claim's direction (e.g. characterize, correlate, predict, recommend, validate, replicate, refute, propose)
NO-MEASURE       no measure or family fits (e.g. precision, recall, F1, AUC, kappa, alpha, effect size, odds ratio, R², theme, count of participants)
NO-SUBJECT       the subject is not one capitalised system: several treatments, a population, a dataset, a practice, "developers"
MULTI-BASELINE   comparison against more than one baseline; `vs Name` takes one
NO-NUMBER        the finding is qualitative (a theme, a taxonomy, a quote, a category) and is evidenced, so `?` is wrong
POPULATION       sample/population and its size have no slot (n=42 developers, 3,000 PRs, 12 projects)
STATISTICS       the evidence is a test/effect size/CI/model fit (p, d, Cliff's, Scott-Knott, kappa, χ², CFI) with no slot
CONDITION-RULE   §5 rule 2 (parent args ⊆ child args) blocks the natural tree
DIRECTION        the claim has no direction (a correlation, a description) but every verb implies one
LOCUS            page/line cannot be given (arXiv vs camera-ready, two-column, figure-only)
EVIDENCE-KIND    evidence is not an artifact file: transcripts, coding sheets, human raters, survey instrument, pre-registration
INSTRUMENT       the contribution is an instrument/questionnaire/taxonomy, not a measured property
HUMAN-SUBJECT    the "system" is people; roles, seniority, gender, culture are the varied factors
OTHER            say what

Reply with only: n_claims, n_expressible_clean, and a count per failure class.
