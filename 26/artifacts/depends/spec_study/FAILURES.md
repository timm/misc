# SPEC v1.0 against 10 ICSE 2026 Human-and-Social-Aspects papers

One reader per paper wrote the paper in the claim-lineage DSL strictly, ran check.js, and logged every point where the notation could not express the claim (classes in TASK.md). Files: icse26_human/<slug>.dsl and .fail.json; checker output in checker_summary.txt.

## Executive summary

**607 claims across 10 papers; 179 (29%) expressible cleanly in SPEC v1.0; 462 logged failures.** Systems papers earlier: ~95% clean. The notation was built for one system, one baseline, one number, one figure. Human-and-social SE papers have none of those as the common case.

**Five failures account for 67% of the log:** STATISTICS 143, NO-SUBJECT 42, MULTI-BASELINE 41, NO-MEASURE 53, POPULATION 35. One class the taxonomy lacked appeared on its own in two papers: NULL-RESULT, 'no significant effect' has no relation.

## Failures by class and paper kind

| paper | kind | claims | clean | STATISTICS | NO-SUBJECT | MULTI-BASELINE | NO-MEASURE | POPULATION | NO-VERB | NO-NUMBER | EVIDENCE-KIND | INSTRUMENT | HUMAN-SUBJECT | DIRECTION | LOCUS | CONDITION-RULE | NULL-RESULT | OTHER |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| developer_reactions_to_protestware | case study, qualitative (protestwa | 25 | 8 | 2 | 8 | 3 | 1 | 2 | 0 | 0 | 1 | 1 | 0 | 1 | 1 | 2 | 0 | 0 |
| from_gains_to_strains_modeling_dev | survey + structural equation model | 51 | 14 | 16 | 1 | 0 | 0 | 1 | 2 | 1 | 3 | 4 | 6 | 0 | 2 | 0 | 0 | 2 |
| group_versus_individual_review_req | MSR quantitative (Mozilla review d | 50 | 1 | 12 | 14 | 0 | 10 | 11 | 5 | 4 | 3 | 0 | 3 | 2 | 1 | 0 | 0 | 0 |
| improving_code_reviewer_recommenda | tool + industrial deployment (revi | 56 | 25 | 16 | 1 | 0 | 8 | 5 | 6 | 1 | 1 | 2 | 1 | 0 | 1 | 0 | 0 | 3 |
| negativity_in_self_admitted_techni | MSR + sentiment (SATD) | 37 | 8 | 4 | 1 | 1 | 1 | 3 | 3 | 2 | 2 | 2 | 1 | 1 | 2 | 1 | 0 | 0 |
| once_upon_a_team_investigating_bia | controlled LLM experiment (bias) | 82 | 14 | 52 | 13 | 33 | 2 | 2 | 2 | 2 | 1 | 1 | 1 | 0 | 1 | 0 | 0 | 0 |
| practitioner_views_on_mobile_app_a | interview study (accessibility) | 112 | 63 | 4 | 1 | 0 | 22 | 2 | 5 | 7 | 2 | 1 | 2 | 0 | 1 | 0 | 0 | 0 |
| staying_or_leaving_how_job_satisfa | survey + PLS-SEM (turnover) | 49 | 2 | 20 | 1 | 1 | 6 | 1 | 1 | 0 | 1 | 2 | 1 | 0 | 1 | 1 | 11 | 0 |
| the_software_infrastructure_attitu | questionnaire instrument developme | 75 | 25 | 9 | 1 | 1 | 1 | 1 | 4 | 4 | 1 | 1 | 1 | 3 | 1 | 1 | 0 | 1 |
| toxicity_ahead_forecasting_convers | prediction model (conversation der | 70 | 19 | 8 | 1 | 2 | 2 | 7 | 4 | 2 | 3 | 1 | 0 | 0 | 1 | 0 | 0 | 3 |
| **all** | | 607 | 179 | 143 | 42 | 41 | 53 | 35 | 32 | 23 | 18 | 15 | 16 | 7 | 12 | 5 | 11 | 9 |

## Checker

```
icse26_human/developer_reactions_to_protestware_in_o.dsl: ? — 91 statements (74 quantified), 0 artifact details, 8 !, 4 unquantified, 0 none, depth 3
icse26_human/from_gains_to_strains_modeling_develop.dsl: GenAI — 65 statements (49 quantified), 0 artifact details, 3 !, 2 unquantified, 0 none, depth 4
icse26_human/group_versus_individual_review_requests.dsl: ? — 57 statements (39 quantified), 0 artifact details, 0 !, 11 unquantified, 0 none, depth 4
icse26_human/improving_code_reviewer_recommendation.dsl: RevRecV2 — 83 statements (52 quantified), 0 artifact details, 4 !, 4 unquantified, 0 none, depth 2
icse26_human/negativity_in_self_admitted_technical_d.dsl: ? — 43 statements (31 quantified), 0 artifact details, 3 !, 3 unquantified, 0 none, depth 4
icse26_human/once_upon_a_team_investigating_bias_in.dsl: ? — 94 statements (73 quantified), 0 artifact details, 7 !, 8 unquantified, 0 none, depth 4
icse26_human/practitioner_views_on_mobile_app_access.dsl: ? — 112 statements (96 quantified), 0 artifact details, 0 !, 5 unquantified, 0 none, depth 4
icse26_human/staying_or_leaving_how_job_satisfaction.dsl: ? — 92 statements (80 quantified), 0 artifact details, 4 !, 2 unquantified, 0 none, depth 5
icse26_human/the_software_infrastructure_attitude_sc.dsl: SIAS — 75 statements (60 quantified), 0 artifact details, 1 !, 5 unquantified, 0 none, depth 4
icse26_human/toxicity_ahead_forecasting_conversation.dsl: LtM — 70 statements (58 quantified), 0 artifact details, 2 !, 1 unquantified, 0 none, depth 4
```

Every file parses. Warnings are of two kinds: 'not in the family table (allowed)' (the SPEC permits new measures but the checker cannot be told a new family, so every child of a new-family measure also fails rule 1), and rule-2 argument mismatches where the paper's natural tree drops a parent condition.

## What each class looks like (one example each, verbatim from the logs)

- **NO-SUBJECT** (developer_reactions_to_prote): "Developers engage in protestware discussions comparably to security-vulnerability discussions." → `engagement(discussion, Protestware) ? vs Vulnerability @ §1 p3 l24-25 -- ... -- SPECFAIL:NO-SUBJECT` — The subject is two npm packages pooled (colors.js + es5-ext) and the baseline is two pooled vulnerabilities; the SPEC's subject is one capitalised system and it
- **MULTI-BASELINE** (developer_reactions_to_prote): "Protestware discussions spread faster on GitHub than vulnerability discussions in the early stages." → `engagement(discussion, github, Protestware) ? vs Vulnerability @ abstract p1 l28-29 §1 p3 l27-29 §4.1 p8 l39-42 p9 l33-3` — Compared against two baselines (ua-parser, log4j) at three horizons; the direction (faster) is known but there is no single magnitude, so the line degrades to ?
- **NO-MEASURE** (developer_reactions_to_prote): "Engagement is measured as developers and posts engaged within one, seven and fourteen days." → `explain(engagement)` — No SPEC family covers counts of people or posts; a new family (engagement: developers, posts) is allowed by §3 but the checker cannot know it, so every child li
- **POPULATION** (developer_reactions_to_prote): "The qualitative dataset is 684 coded posts (578 colors.js, 106 es5-ext) filtered from 1,640." → `posts(protestware, coded, Protestware) = 684 posts @ abstract p1 l31-32 §4.2 table2 p10 l11 p10 l18-19 -- ... -- SPECFAI` — The sample size that every RQ2 percentage is a share of has no slot; it is written as if it were a measured finding.
- **STATISTICS** (developer_reactions_to_prote): "Inter-coder agreement: kappa 0.73, 0.80, 0.75, 0.67, 0.67, 0.78 across the six coding dimensions (moderate)." → `kappa(coding) ∈ [0.67, 0.80] @ §4.2 p10 l35-38 -- ... -- SPECFAIL:STATISTICS` — Kappa is a statistic about the coders, not a property of any system; it is written as a measure with no subject under an invented family reliability.
- **EVIDENCE-KIND** (developer_reactions_to_prote): "Coding was done by three researchers with pilot, individual coding and round-table consensus on 139 posts." → `note: the evidence is three human coders, a code schema and round-table consensus over 139 uncertain posts ... -- SPECFA` — The evidence for every RQ2 number is human raters and a code schema; no artifact class (rule, script, test, data, ...) names a coding sheet, a rater or a consen
- **INSTRUMENT** (developer_reactions_to_prote): "A taxonomy of five themes: dissemination and response, stance, reputation, communicative styles, rights and et" → `themes(protestware, Protestware) = {dissemination, stance, reputation, style, rights-ethics} @ abstract p1 l30-33 §1 p4 ` — The contribution is the taxonomy itself (an instrument, the paper's stated first-large-scale contribution), not a measured value; a set value makes it look like
- **CONDITION-RULE** (developer_reactions_to_prote): "Among the 32% who expressed a stance, 21% were opposing and 11% favorable." → `posts(protestware, stance=opposing, Protestware) = 21% (child of posts(protestware, stance=expressed, Protestware) = 32%` — Narrowing a key's value (stance=expressed to stance=opposing) is the natural refinement but rule 2 requires the parent's argument to reappear verbatim, so the c
- **DIRECTION** (developer_reactions_to_prote): "Opposing stances co-occur with direct and offensive/toxic styles; favorable stances with direct styles." → `style(protestware, stance=opposing, Protestware) ∈ {direct, offensive} @ §1 p3 l42-44 §4.2 p11 l4-10 fig3 p12 l6 §5 p18 ` — An association between two categorical variables has no direction and no single number; the set value reads as a fact about one variable, not a co-occurrence.
- **LOCUS** (developer_reactions_to_prote): "Opposing stances co-occur with direct and offensive/toxic styles (cell counts only in Fig. 3)." → `style(protestware, stance=opposing, Protestware) ∈ {direct, offensive} @ ... fig3 p12 l6 ...` — The co-occurrence counts exist only inside Figure 3 (a graphic pdftotext does not extract) and no line of text prints them; also every p/l locus in this file is
- **OTHER** (from_gains_to_strains_modeli): "Burnout is not associated with role, organization size or seniority (H4a unsupported; all OLS β n.s.)" → `burnout(developers, genai, GenAI) depends-on none @ §6.2 table4 p8 l45 p8 l57-60 -- H4a unsupported: OLS β coder −0.06, ` — Null result: no relation says 'independent of'; `depends-on none` puts a word in the value slot to fake a relation, and the three tested variables and their n.s
- **HUMAN-SUBJECT** (from_gains_to_strains_modeli): "Organizational pressure is higher for frequent coders (OLS β=0.51, BH-adjusted p<.05)" → `organizational-pressure(developers, genai, GenAI) increasing-in coder @ §6.2 table4 p8 l47 p8 l61-63 -- H4b: OLS β=0.51,` — The varied factor is the respondent's role; `coder` is a population stratum written as if it were a benchmark argument, and the coefficient, correction and p ha
- **NO-VERB** (from_gains_to_strains_modeli): "Contribution 2: the first explanatory model of GenAI as demand amplifier vs resource enabler, extending JD–R" → `model(burnout, jdr, genai, GenAI) ? @ §1 p2 l18-23 abstract p1 l17-30 -- contribution 2: "the first explanatory model of` — The verb is 'propose/extend a theory'; `provide(model)` with `?` reads as an unmeasured guarantee, although the model's fit is measured elsewhere in the tree.
- **NO-NUMBER** (from_gains_to_strains_modeli): "Three AI-induced workflow shifts: euphoria to stress; apprenticeship to copy-paste; productivity to hidden col" → `themes(developers, genai, workflow-shifts, GenAI) = 3 shifts @ §8.1 p9 l45-72 p10 l4-15 -- from euphoria to stress; from` — Three qualitative themes evidenced by quotes; `= 3 shifts` counts them, which is not the finding, and `?` would wrongly say unevidenced.
- **NULL-RESULT** (staying_or_leaving_how_job_s): "H2 not supported: work-life balance has no direct effect on turnover intentions (beta -0.02, p 0.81)" → `path(intention, worklife) = -0.02 @ table5 p8 l11 -- direct effect; SE 0.07; t -0.23; 95% CI [-0.14, 0.12]; p 0.81; f² 0` — The claim is an absence of effect; `= -0.02` asserts a magnitude the paper does not claim and no relation means 'not significant'.

## Proposals from the readers, grouped

**STATISTICS** (143):
- Add a statistics slot on a statement (kappa=0.75, p<0.001, d=0.4) separate from the measure and value.
- Statistics slot on a statement (test=chi2 p<0.001) separate from measure/value.
- Allow a statistics payload after a trend value, e.g. `increasing-in job-demands (β=0.398, ci=[0.313,0.483], p<.001, n=442)`, with named fiel
- Add an `effect`/`weight` payload and let `vs` name a sibling factor of the same model, not only a baseline system.

**NO-SUBJECT** (42):
- Allow a subject to be a declared set of cases (name: set Protestware = {Colors, Es5ext}) whose per-member statements may nest under it.
- Allow a corpus/population subject role and a distribution value (stance ~ {none 68%, opposing 21%, favorable 11%}).
- Corpus subject role and distribution value, as above.
- Corpus subject role; a quantifier value (most, few) with a defined threshold.

**MULTI-BASELINE** (41):
- Let vs take a list (vs Uaparser, Log4j) and let a relation stand without a value (> ? vs ...) to mean direction known, magnitude unstated.
- Same as above: multi-baseline vs and a value-less relation.
- Multi-baseline vs and a way to nest per-member evidence under a set subject.
- Allow `vs {effort, importance}` (a set after vs) or a `max-over construct` relation.

**NO-MEASURE** (53):
- Add a header line family: engagement — developers, posts (and likewise discourse, abandonment, reliability, popularity) that the checker rea
- Add 'odds-ratio' as a relation or a unit with its own semantics ('OR 0.70 vs Individual').
- 'odds-ratio' unit plus significance flag.
- 'odds-ratio' unit and a per-predictor clause under the fit statement.

**POPULATION** (35):
- Add an n= or sample: slot on a statement (or a header population: line) that children inherit without being arguments.
- A sample: or n= slot on a statement that its percentage children inherit.
- A header `sample:` line (n, unit, frame, period, response rate) and an `n=` argument allowed on any quantified line so a number can carry it
- An 'n=' argument key with a defined meaning (sample size) and a 'replicate' verb for robustness checks.

**NO-VERB** (32):
- Add verbs `propose` and `extend` whose unquantified line is expected (no `?` flag) and whose children are the model's fit statistics.
- Add verb `recommend`, unquantified by design, with children pointing at the findings each recommendation rests on.
- Add direction-free verbs 'associate'/'correlate' and let a quantified child carry the statistic.
- Add a 'refute'/'rule-out' verb whose children are the tested mediators.

**NO-NUMBER** (23):
- A `theme` value kind (`themes(...) = {euphoria-to-stress, ...}`) with `quote:` detail lines (`quote: P191 p9 l54-56`) as the evidence class.
- A 'theme' value or a qualitative relation ('reported-by developers') distinct from '?'.
- 'theme' value; a 'learning'/'onboarding' measure in the usability family.
- 'theme' value.

**EVIDENCE-KIND** (18):
- Add artifact classes for human-process evidence: coders, codebook, instrument, transcript.
- Artifact classes `instrument`, `coding` and `raters` with a payload such as `= 90% jaccard (2 coders, 20% double-coded)`, and `quote:` detai
- A `taxonomy` value kind (categories with counts) and an artifact class `coding` carrying IRR and coder count; `!` should be allowed on a nod
- `coding` artifact class with a `saturation` payload; or a `none` marker for 'looked for and found no theme' parallel to `artifact: none`.

**INSTRUMENT** (15):
- Add a verb propose/define for instruments and taxonomies whose 'value' is a structure, not a quantity.
- A `psychometrics` family (alpha, cr, ave, htmt, vif, loading, kmo) with the instrument as a legal subject role (`name: instrument Survey — .
- As above.
- As above, with an `n/a` value distinct from `?`.

**HUMAN-SUBJECT** (16):
- Let the subject be a population with strata in brackets (`Developers[coder]` vs `Developers[non-coder]`) via a `population` name role, plus 
- Population strata as above; allow `increasing-in size (ordinal 1-4)` with a coding gloss field.
- Population subject with strata; statistics payload.
- As above.

**DIRECTION** (7):
- Add a relation associated-with (and a verb correlate) taking two measures and an optional statistic.
- Add a direction-free 'no difference' relation (e.g. '~ vs Name' with no value) plus an effect-size slot.
- A symmetric 'association' relation between two named variables ('herald ~ first-review-type = 0.513 cramers-v').
- Add a `no-effect` / `≈ null` relation and let a directional parent hold null children without `!`.

**LOCUS** (12):
- Allow a locus token figure-only and a header line pagination: arxiv|camera-ready so readers know which page numbering the loci follow.
- Allow a locus token such as `table5:size` and a `figure-only` marker meaning 'read from a graphic, no printed value'.
- As above.
- Allow several page/line pairs per statement, a column token, and a 'version:' header (arxiv or camera-ready).

**CONDITION-RULE** (5):
- Treat key=value refinement as adding when the child's value is declared a sub-category of the parent's (or let rule 2 compare keys, not key=
- Rule 2 should compare keys, with value hierarchies declared in the header.
- Allow a `generalises-to` child relation that relaxes rule 2 when the child replaces an argument by a broader term.
- Add a `via` argument or a `mediated-by` relation and exempt it from rule 1, so an antecedent line can sit under the outcome it reaches indir

**NULL-RESULT** (11):
- Add a relation `≈ 0` or `independent-of` meaning 'no significant effect', with p as a condition.
- A `≈ 0` / `independent-of` relation.
- A `≈ 0` / `independent-of` relation with p as a condition.
- A `≈ 0` / `independent-of` relation accepting a set of arguments.

**OTHER** (9):
- Add relation `independent-of {coder, size, seniority}` for null results, with a statistics payload for the n.s. coefficients and the correct
- Relation `independent-of {coder, size, seniority}`.
- Define `÷14` (or `1/14×`) as the canonical spelling of an N-fold reduction, or state that `-N×` means 'divided by N'.
- Same as the p90 entry.

## New measures used (top)

unit ×5, reliability ×4, fit ×3, participants ×3, validity ×3, sample ×3, importance ×3, themes ×2, kappa ×2, abandonment ×2, workload ×2, variance-explained ×2, loadings ×2, factors ×2, practice ×2, agreement ×2, fraction ×2, instrument ×2, dataset ×2, engagement ×1, developers ×1, posts ×1, discourse ×1, style ×1, pvalue ×1, repos ×1, popularity ×1, commits ×1, stars ×1, contributors ×1

## Verbs wanted

recommend ×8, characterize ×6, propose ×5, validate ×5, replicate ×3, associate ×2, define ×2, correlate ×1, compare ×1, extend ×1, associate/correlate ×1, refute/rule-out ×1, describe ×1, deploy ×1, refute ×1
