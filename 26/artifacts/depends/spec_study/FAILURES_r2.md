# Round 2 — Testing and Analysis (ICSE 2026), 10 papers, written against SPEC v1.1

| paper | kind | claims | clean | fails |
|---|---|---|---|---|
| citywalk | LLM unit-test generation | 118 | 112 | 6 |
| dyma_fuzz | firmware fuzzing | 63 | 60 | 3 |
| e_test | test-suite evolution | 83 | 73 | 5 |
| hybrid_fault (PyTation) | mutation testing, Python | 57 | 53 | 4 |
| misbehavior_forecasting (Foresee) | ADS testing | 60 | 55 | 5 |
| mutdafny | mutation of specifications | 79 | 71 | 9 |
| on_interaction_effects (MuoFuzz) | empirical fuzzing study | 33 | 26 | 7 |
| on_the_flakiness | industrial flaky tests | 89 | 61 | 9 |
| online_bayesian (Holmes) | probabilistic-program debugging | 53 | 38 | 16 |
| precise_static (dyels) | smart-contract static analysis | 52 | 42 | 10 |
| **total** | | **687** | **591 (86%)** | **84** |

Round 1 under v1.0: 607 claims, 179 clean (29%). Round 2 under v1.1: 86% clean. v1.1 carried the papers: `stat:` 91, set subjects 59, variadic `vs` 43, `family:` 44, `pop:` 28, `n=` 132, `ns` 14, `coded:` 5, new verbs 76, new relations 12. Mechanism lines (task 2): `because:` 84, `unless:` 30, `assume:` 19; every paper used them.

## Failures by class (84)
| class | n | root cause | v1.2 fix |
|---|---|---|---|
| OTHER: set-member refinement | 14 | `{A,B}` parent refined by a child about A alone; or a baseline's own number under the comparison | checker rule 5: child subject may be a member/subset of the parent set, or the parent's `vs` comparator |
| OTHER: same-system condition comparison | 8 | hana vs mysql, phase=generation vs analysis, benchmark vs benchmark, "reaches X's 24 h level" | `vs` accepts a condition level (`vs mysql`, `vs phase=analysis`); `key=Subject[config]` argument for reference levels |
| OTHER: k-of-n wins | 5 | "better in 9/13 programs" | value `k/n` |
| STATISTICS: dispersion, per-baseline p, effect bands | 11 | sd, IQR, median, ±, which baseline a p belongs to, "medium" d | stat items `sd= iqr= median= mean= spread= vs= correction=`; `effect=d=medium` already legal |
| NO-NUMBER: evidenced qualitative | 9 | shown by an example, a figure, a quote; not coded, not `?` | value `shown` (needs a locus) |
| OTHER: rule 3 on a baseline's limitation | 3 | `<` under `increase` when the subject is the baseline | rule 3 skips children whose subject has role baseline |
| OTHER: `≤ +122%` (up to) | 1 | envelope with no low end | rule 3 accepts a `+`-signed bound |
| OTHER: evidence counts under a perception summary | 8 | Likert counts under `trust`, part-of counts | rule 1: prevalence measures (count, share, themes) may sit under any quantified parent as evidence |
| NULL-RESULT / CONDITION-RULE | 4 | `no-effect-on` is factor-first and cannot refine the measure's goal | write `f1(X) independent-of temperature`; relation already parsed, now documented |
| NO-VERB novelty | 1 | "first to" | verb `novel` |
| DIRECTION saturating | 1 | diminishing returns | relation `saturating-in` |
| NO-MEASURE diversity | 1 | | `diversity`, `entropy` in prevalence |
| LOCUS | 2 | two-column line ambiguity; figure-only | locus token `c1`/`c2`; figure-only stays a gap |
| POPULATION | 1 | `pop:` Name not usable as an argument | `pop=Name` key argument |
| OTHER: coded without rater count | 2 | | `raters=?` |
| OTHER: ratio unit "per 241 LoC" | 1 | | unit text is free; write `per 241 LoC` |
| STATISTICS: stat belonging to a chain link | 1 | | not fixed; residual |

## Effect of v1.2 on the round-2 files (checker warnings)
72 → 18 (citywalk 3→0, flakiness 20→1, Holmes 20→0, dyels 9→0, E-Test 16→14). Round-1 files unchanged (795→737 overall incl. round 2; no regressions).

## Cross-paper merges seen
`improve(precision)` shared by 4 papers, `improve(recall)` by 5, `reduce(time)`/`propose(...)` by 2 each: the system-free goal layer merges across tools as designed.

## Paper-internal inconsistencies surfaced by `!` lines (not SPEC failures)
31 across 10 papers, e.g. MuoFuzz "0.9%" vs table 0.41%; E-Test "57% over 54%" vs table 0.27/0.26; Foresee "DriveFuzz found none" vs Table 5; MutDafny p-value printed without its minus sign.
