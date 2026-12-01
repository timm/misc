# Claim lineage DSL — proposal for v1.1 (after 10 ICSE 2026 human-and-social papers)

Evidence: `FAILURES.md` (607 claims, 29% clean under v1.0, 462 logged failures, checker runs in `checker_summary.txt`). Systems papers (EuroSys 2022 ×3) were ~95% clean under v1.0. Every change below is tied to a failure class and its count; nothing is added on taste.

Design constraint kept: the tree stays the unit, statements stay one-line, verb goals stay system-free so they merge across papers, `!` and `?` keep their meaning.

---

## 1. Changes, ranked by failures removed

| # | change | fixes | count |
|---|---|---|---|
| 1 | `stat:` detail line (test, effect size, CI, p, n, fit) under any statement | STATISTICS | 143 |
| 2 | Subject may be a **treatment set** `{A, B, C}` or a **population** `Developers[senior]`; `vs` takes a list | NO-SUBJECT, MULTI-BASELINE, HUMAN-SUBJECT | 99 |
| 3 | `family:` header lines declare new families, so the checker's rule 1 works for them; six SE families seeded | NO-MEASURE | 53 |
| 4 | `n=` is a reserved argument; `pop:` header lines describe populations (who, n, sampling) | POPULATION | 35 |
| 5 | Verbs: `characterize`, `correlate`, `predict`, `recommend`, `validate`, `propose`, `replicate`, `refute` | NO-VERB, DIRECTION | 39 |
| 6 | Relations: `correlates-with`, `predicts`, `no-effect-on`, `mediated-by`, `moderated-by`; value token `ns` | NULL-RESULT, DIRECTION | 18 |
| 7 | Quoted **coded values** with a mandatory `coded:` detail (raters, n, agreement) | NO-NUMBER | 23 |
| 8 | Artifact classes: `transcript`, `codebook`, `instrument`, `prereg`, `dataset`, `model`; `paper-version:` header and page-space token | EVIDENCE-KIND, INSTRUMENT, LOCUS | 45 |
| 9 | Rule 2 relaxed for `key=value`: a child may **narrow** a parent's value (`stance=expressed` → `stance=opposing`) | CONDITION-RULE | 5 |

Estimated clean rate after 1–9 on the same 10 papers: 85–90%. Residual: OTHER (9) and a few LOCUS cases where a figure is the only locus.

---

## 2. BNF: before and after

### Header (before)
```ebnf
header-line = "paper:" id | "title:" text | "venue:" text | "system:" Name
            | "name:" role ws Name ws "—" ws text
            | "paper-file:" path | "artifact-dir:" path | "appendix:" text
            | "note:" text ;
role        = "system" | "baseline" | "benchmark" | "config" | "term" ;
```
### Header (after)
```ebnf
header-line = "paper:" id | "title:" text | "venue:" text | "system:" Name
            | "paper-version:" text                         (* "arXiv 2601.01514v1" or "ACM DL"; sets the page space *)
            | "name:" role ws Name ws "—" ws text
            | "family:" word ws "—" ws measure { "," ws measure }   (* declare a measure family; §3 *)
            | "pop:" Name ws "—" ws text ws "n=" number [ ws "sampling=" word ]   (* a population *)
            | "paper-file:" path | "artifact-dir:" path | "appendix:" text
            | "note:" text ;
role        = "system" | "baseline" | "benchmark" | "config" | "term"
            | "population" | "treatment" | "instrument" ;   (* NEW: people, practices, questionnaires are Names too *)
```

### Statements (before)
```ebnf
statement   = goal | quantified | unquantified ;
goal        = verb "(" mexpr ")" ;
quantified  = mexpr ws relation ws value [ ws unit ] [ ws "vs" ws Name ] ;
unquantified= mexpr ws "?" [ ws "vs" ws Name ] ;
mexpr       = measure "(" arg { "," ws arg } ")" ;
arg         = word | key "=" word | subject ;
subject     = Name [ "[" config { "," config } "]" ] ;
verb        = "improve" | "reduce" | "increase" | "bound" | "preserve"
            | "provide" | "enable" | "explain" | "find" ;
relation    = "=" | "≈" | "<" | ">" | "≤" | "≥" | "∈" | "∝"
            | "decreasing-in" | "increasing-in" | "depends-on" ;
value       = number | signed | range | set | word | "?" ;
```
### Statements (after)
```ebnf
statement   = goal | quantified | unquantified ;
goal        = verb "(" mexpr ")" ;
quantified  = mexpr ws relation ws value [ ws unit ] [ ws "vs" ws refs ] ;
unquantified= mexpr ws "?" [ ws "vs" ws refs ] ;
refs        = subject { "," ws subject } ;                  (* vs is variadic; first is the primary reference *)
mexpr       = measure "(" arg { "," ws arg } ")" ;
arg         = word | key "=" word | "n=" number | subject ;  (* n= reserved: sample size of this statement *)
subject     = Name [ "[" config { "," config } "]" ]
            | "{" Name { "," ws Name } "}" ;                 (* treatment set: a claim made of all of them *)
verb        = "improve" | "reduce" | "increase" | "bound" | "preserve"
            | "provide" | "enable" | "explain" | "find"
            | "characterize" | "correlate" | "predict" | "recommend"
            | "validate" | "propose" | "replicate" | "refute" ;
relation    = "=" | "≈" | "<" | ">" | "≤" | "≥" | "∈" | "∝"
            | "decreasing-in" | "increasing-in" | "depends-on"
            | "correlates-with" | "predicts" | "no-effect-on"
            | "mediated-by" | "moderated-by" ;
value       = number | signed | range | set | word | "?" | "ns"   (* ns = tested, not significant; needs a stat: line *)
            | quoted ;                                        (* coded category; needs a coded: line *)
```

### Details (before)
```ebnf
detail      = indent [ "!" ws ] "artifact:" ws class ws path [ ws "=" ws payload ] [ ws "(" text ")" ] NL
            | indent "note:" ws text NL ;
class       = "rule" | "script" | "test" | "bin" | "plot" | "data" | "run" | "doc" | "ext" | "none" ;
```
### Details (after)
```ebnf
detail      = indent [ "!" ws ] "artifact:" ws class ws path [ ws "=" ws payload ] [ ws "(" text ")" ] NL
            | indent "stat:" ws stat-item { ws stat-item } NL      (* NEW *)
            | indent "coded:" ws "raters=" number ws "n=" number [ ws "agreement=" number ] [ ws text ] NL   (* NEW *)
            | indent "note:" ws text NL ;
stat-item   = "test=" word | "p" ("<"|"=") number | "effect=" word "=" number
            | "ci=" range | "n=" number | "fit=" word "=" number | "model=" word ;
class       = "rule" | "script" | "test" | "bin" | "plot" | "data" | "run" | "doc" | "ext" | "none"
            | "transcript" | "codebook" | "instrument" | "prereg" | "dataset" | "model" ;   (* NEW *)
```

### Refinement rule 2 (before)
> the parent's arguments (system excluded) all appear among the child's, in the same order

### Refinement rule 2 (after)
> the parent's word arguments all appear among the child's, in the same order; a parent `key=value` may appear in the child with a **narrower** value of the same key (a partition), or unchanged. `n=` is exempt.

---

## 3. Glossary: before and after

### Measure families
Before (7): performance, overhead, footprint, correctness, safety, generality, usability.

After (13): the seven, plus
| family | measures seeded |
|---|---|
| `quality` | precision, recall, f1, auc, mcc, accuracy, brier |
| `agreement` | kappa, alpha, icc, percent-agreement |
| `psychometrics` | cfi, tli, rmsea, srmr, cronbach, omega, ave, cr, loading, htmt |
| `effect` | beta, path, odds, rrr, coef, r2, f2, d, cliffs, delta |
| `process` | turnaround, time-to-first-review, workload, participation, churn, engagement |
| `prevalence` | share, count, frequency, rate, themes, posts |
| `perception` | attitude, satisfaction, burnout, intention, enjoyment, trust |
| `fairness` | disparity, parity, selection-odds, assignment-risk |

Papers may declare more with `family:`; the checker reads the declaration.

### Verbs
Before: improve reduce increase bound preserve provide enable explain find.
After: + characterize (no direction; description or taxonomy), correlate, predict, recommend, validate (an instrument or model), propose (an instrument, taxonomy, definition), replicate, refute.

### Relations
Before: = ≈ < > ≤ ≥ ∈ ∝ decreasing-in increasing-in depends-on.
After: + correlates-with, predicts, no-effect-on, mediated-by, moderated-by.

### Values
Before: number, signed, range, set, word, `?`.
After: + `ns` (tested, not significant), quoted coded category (with `coded:`).

### Name roles
Before: system baseline benchmark config term.
After: + population, treatment, instrument.

### Locus tokens
Before: C3 E3 §4.2 fig4 table1 p648 l15-18 abstract.
After: unchanged; page space set once by `paper-version:` so arXiv and proceedings pages are not mixed.

### Artifact classes
Before: rule script test bin plot data run doc ext none.
After: + transcript, codebook, instrument, prereg, dataset, model.

---

## 4. Worked rewrites (one failing line per top class, v1.0 → v1.1)

**STATISTICS** (protestware, p10 l35-38)
```
v1.0  kappa(coding) ∈ [0.67, 0.80] @ §4.2 p10 l35-38 -- SPECFAIL:STATISTICS
v1.1  kappa(coding, n=6) ∈ [0.67, 0.80] @ §4.2 p10 l35-38 -- six coding dimensions
        stat: test=cohen-kappa n=684 effect=kappa=0.73
```

**NO-SUBJECT / MULTI-BASELINE** (protestware, p3 l27-29)
```
v1.0  engagement(discussion, github, Protestware) ? vs Vulnerability @ §1 p3 -- SPECFAIL:MULTI-BASELINE
v1.1  pop: Developers — GitHub and social-media posters on the two incidents n=684 sampling=filtered-from-1640
      engagement(discussion, github, early, Protestware) > 1× vs Vulnerability @ §1 p3 l27-29 §4.1 p8 l39-42
        ! engagement(discussion, github, day=1, Protestware) < 1× vs Vulnerability @ table1 p9 -- Table 1 contradicts the text at day one
```

**POPULATION** (protestware, p10 l11)
```
v1.0  posts(protestware, coded, Protestware) = 684 posts @ table2 p10 l11 -- SPECFAIL:POPULATION
v1.1  pop: Posts — coded discussion posts n=684 sampling=keyword-filtered-from-1640
      posts(coded, n=684, {Colorsjs, Es5ext}) = {578, 106} @ table2 p10 l11
```

**NULL-RESULT** (turnover, table5 p8 l11)
```
v1.0  path(intention, worklife) = -0.02 @ table5 p8 l11 -- SPECFAIL:NULL-RESULT
v1.1  worklife no-effect-on intention @ table5 p8 l11 -- H2 not supported
        stat: model=pls-sem effect=beta=-0.02 ci=[-0.14, 0.12] p=0.81 n=286
```

**NO-NUMBER** (burnout, §8.1 p9-10)
```
v1.0  themes(developers, genai, workflow-shifts, GenAI) = 3 shifts @ §8.1 -- SPECFAIL:NO-NUMBER
v1.1  characterize(workflow(genai))
        workflow(genai, shift, Developers) = "euphoria to stress" @ §8.1 p9 l45-72
          coded: raters=2 n=6 agreement=0.81 participant quotes P191 P291
        workflow(genai, shift, Developers) = "apprenticeship to copy-paste" @ §8.1 p10 l4-15
          coded: raters=2 n=4
```

**NO-MEASURE** (Mozilla, table4 p7)
```
v1.0  regressions(revision, odds, firefox, GroupReview) = 0.70× vs Individual @ table4 p7 -- SPECFAIL:NO-MEASURE
v1.1  family: effect — beta, odds, coef
      odds(regression, firefox, GroupReview) = 0.70 vs Individual @ table4 p7 l10 p7 l47-50
        stat: model=logistic effect=coef=-0.36 p<0.001 n=3212
```

**MULTI-SYSTEM headline** (LLM bias, RQ1)
```
v1.0  selection(candidate, nigerian, GPT4) ... three separate lines, headline unexpressible
v1.1  odds(selection, nigerian, {GPT4, Claude3, Llama3}) > 1 vs UnitedStates @ table1 p6 -- all three models
        stat: model=logistic effect=odds=1.46 ci=[1.1, 1.9] p<0.01
```

---

## 5. What v1.1 still does not do

- **Warrant and rebuttal** remain glosses. CEA4 has no slot. A `why:` detail line was considered and left out: it is prose either way, and nothing checks it.
- **Qualitative depth.** `coded:` records that a category was coded and by whom; it does not carry the codebook structure. Papers with 40-node taxonomies get 40 lines.
- **Figure-only loci.** Twelve claims exist only as a bar in a figure. `fig4` is the locus; no line number is possible.
- **Merging across papers** gets harder as verbs grow: `characterize(workflow)` in two papers merges only if both chose the same argument words. The `family:` and `pop:` headers help readers, not the merger.

---

## 6. Checker changes implied

`dsl.js`: parse `family:`, `pop:`, `paper-version:` headers; `stat:` and `coded:` details; `{...}` subjects; variadic `vs`; `n=` exemption in rule 2; key=value narrowing in rule 2; new verbs, relations, `ns`, quoted values. `check.js`: a `?` with a `stat:` line is not "unquantified"; a quoted value without `coded:` is a warning; `ns` without `stat:` is a warning.
