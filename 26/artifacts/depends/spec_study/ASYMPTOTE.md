# Does the claim-lineage grammar stabilise across SE areas?

Four ICSE 2026 research areas, 10 papers each, read in order. Each area was written against the spec produced by the previous one; after each area the spec was extended just enough to express what failed. Counting rules, applied the same way to all four: a syntax form is one new alternative in a BNF production (loosenings such as `n=?` do not count); a glossary item is one new entry in a closed list (verbs, relations, families, roles, evidence classes, stat items, locus tokens, reserved value words); a checker rule is a refinement rule added or changed.

| after area | claims | spec tested | failures per 100 claims | spec produced | new syntax forms | new glossary items | checker rules changed |
|---|---|---|---|---|---|---|---|
| 1 Human and social | 607 | v1.0 | 76 | v1.1 | 10 | 37 | 1 |
| 2 Testing and analysis | 687 | v1.1 | 12 | v1.2 | 5 | 10 | 3 |
| 3 AI for SE | 919 | v1.2 | 4.4 | v1.3 | 6 | 11 | 2 |
| 4 Formal methods | 1101 | v1.3 | 3.5 | v1.4 (proposed) | 9 | 8 | 2 |

Area 4's rate excludes 8 failures caused by a checker bug (percentile `q100` rejected); with them it is 4.2.

## Glossary change by list
| list | 1 | 2 | 3 | 4 |
|---|---|---|---|---|
| verbs | +8 | +1 | 0 | 0 |
| measure families | +8 | 0 | 0 | 0 |
| name roles | +3 | 0 | 0 | 0 |
| relations | +5 | +1 | +1 | +1 (⊇) |
| evidence classes | +6 | 0 | +2 | +1 (proof) |
| stat items | +7 | +7 | +4 | +2 (over, agg) |
| locus tokens | 0 | +1 | 0 | +2 (alg, def) |
| reserved value words | 0 | 0 | +4 | +2 (all, any) |

## Syntax forms added
- **1 Human and social (10):** stat: and coded: details; family:, pop:, paper-version: headers; {A,B} subjects; variadic vs; n= argument; ns and quoted values.
- **2 Testing and analysis (5):** condition level and key=level as vs references; key=Subject argument; k/n value; shown value.
- **3 AI for SE (6):** `~` hedge marker; defines: detail; vs on goals; citation reference; best-of reference; measure expression as value.
- **4 Formal methods (9):** union and intersection in set subjects; configured set members; best-of as subject; measure expression as argument (ratios, gaps); threshold predicate argument; negated relation; asymptotic O/Θ/Ω value; `proved` value; `?` on a relation that is asserted but not evidenced.

Earlier drafts of this report gave area 3 five forms; the recount under the rule above adds `vs` on goals, which v1.3 implemented.

## Measures: open vocabulary
| area | distinct measures used | first seen in this area | in the spec's family table | family: headers written by papers |
|---|---|---|---|---|
| 1 | 120 | 120 | 32 | 0 |
| 2 | 220 | 195 | 33 | 44 |
| 3 | 246 | 178 | 26 | 64 |
| 4 | 253 | 156 | 30 | 61 |
649 distinct measure names over 40 papers. New names per area fall slowly (195, 178, 156) but show no sign of stopping.

## Reading
- **Coverage of an unseen area plateaued.** The previous spec expressed 29%, 86%, 96%, 96% of a new area's claims cleanly before any change. The last two areas cost the same small amount.
- **Closed vocabulary converged.** Verbs, families and roles have not changed since area 2. Relations add one per area. Stat items shrink 7, 7, 4, 2.
- **Syntax did not converge.** Forms went 10, 5, 6, 9. Each area brought its own evidence culture, and each culture needed a few new forms:
  - human studies: surveys, statistics, coding;
  - testing: benchmark wins, condition comparisons;
  - AI for SE: hedged claims, cited findings;
  - formal methods: proofs, complexity bounds, set algebra over proved results.
  Formal methods raised the count because proof is a new kind of evidence, not a new measure.
- **One of the nine formal-methods forms was already wanted earlier.** Negated relations first failed in area 2 (CITYWALK's "not necessarily correlated"); that failure was logged but not fixed until now.
- **Measure names are open-class.** They behave like nouns in English: every area brings more. The spec handles them with per-paper family: headers; what is missing is a shared registry.

## Verdict
The happy case holds for coverage and for closed vocabulary. It does not hold for syntax: the grammar keeps growing by roughly 5 to 10 forms each time a new kind of evidence appears. So far, about 96% of an unseen area's claims are expressible without change. A fifth area with yet another evidence culture, such as requirements engineering (stakeholder elicitation) or software architecture (design rationale), would tell whether syntax growth keeps tracking evidence cultures or starts to fall.
