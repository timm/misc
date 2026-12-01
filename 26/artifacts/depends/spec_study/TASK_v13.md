# Task: write ONE paper in the claim-lineage DSL (SPEC v1.3) and log every point where the SPEC fails

Inputs: the SPEC v1.2 (/Users/timm/gits/timm/misc/26/artifacts/depends/spec_study/SPEC_v1.3.md; read the v1.0 base at /Users/timm/gits/Agentic-Aritfact-Appendicies/anjo/language/SPEC.md first, then SPEC_v1.1.md, then SPEC_v1.2.md, then SPEC_v1.3.md; later files override earlier ones), the checker (node /Users/timm/gits/timm/misc/26/artifacts/depends/spec_study/language/check_v13.js FILE.dsl), the paper PDF. No artifact package is provided; do not add `artifact:` lines. Read the PDF with `pdftotext -layout` (use -f/-l per page for line numbers). Run nothing except pdftotext and check.js.

Do NOT bend the notation to make things fit. Where the SPEC cannot express something, write the nearest legal line, mark it with `-- SPECFAIL:<class>` at the end of the gloss, and log it. The point of the study is the log.

## Steps
1. Read the paper. List its major claims: abstract claims, contributions, each RQ's headline finding, key numbers.
2. USE the v1.1 and v1.2 constructs where they fit (stat: lines incl. sd= iqr= median= spread= vs=; {A,B} subjects with member children; variadic vs incl. condition levels `vs mysql`; k/n values; `shown`; key=Subject args; independent-of; novel; saturating-in; family: and pop: headers; n=; ns; coded:; because:/unless:/assume:; v1.3: `~` hedge marker, citation refs vs [n], best-of vs max{A,B}, measure-as-value, peaks-at, defines:, artifact: cite / oracle, stat q90= margin= level= pooled=, ordinal values none/rare/some/often/most/all, goal vs refs). Write `<slug>.dsl` following SPEC v1.3 strictly: header (paper:, title:, venue:, system: if any, name: lines), then the tree. Use the SPEC's verbs, relations, families, locus tokens exactly. Every claim gets a locus with page and, where possible, line.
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

## Round-2, round-3 and round-4 additions
- NULL-RESULT is now a listed class (v1.1 has `no-effect-on` and `ns`; log NULL-RESULT only if those still do not fit).
- Log a failure ONLY when v1.3 cannot express the claim. If v1.1, v1.2 or v1.3 expresses it, do not log it, even if v1.0 would have failed.
- Also record in fail.json: "v11_used": {"stat":k,"set_subject":k,"variadic_vs":k,"family":k,"pop":k,"n":k,"ns":k,"coded":k,"new_verb":k,"new_relation":k} — how many times each v1.1 construct was used. This measures whether v1.1 is carrying the paper. Also record "v12_used": {"member_child":k,"condition_vs":k,"kofn":k,"shown":k,"key_subject":k,"independent_of":k,"novel":k,"stat_new":k} for the v1.2 constructs, and "v13_used": {"hedge":k,"cite_ref":k,"best_of":k,"mexpr_value":k,"peaks_at":k,"defines":k,"cite_or_oracle":k,"stat_v13":k,"ordinal":k,"goal_vs":k} for the v1.3 constructs.
- Read TASK2_because.md in the same directory; where the paper explains a mechanism, add a `because:` line (and `unless:`/`assume:` where the paper gives them). Count them under "because": k. Do not log a failure for a missing mechanism; that is the paper's choice.
