# Claim lineage DSL — specification v1.1 (consolidated)

v1.0 (anjo/language/SPEC.md, 2026-09-16) plus the changes from the 10-paper human-and-social study (SPEC_v1.1_proposal.md). Everything from v1.0 not restated here is unchanged: file structure, indentation, refinement rules 1, 3, 4, loci, `!`/`?` markers, merging.

## 1. Header
```ebnf
header-line = "paper:" id | "title:" text | "venue:" text | "system:" Name
            | "paper-version:" text                (* "arXiv 2601.01514v1" or "ACM DL"; fixes the page space *)
            | "name:" role ws Name ws "—" ws text
            | "family:" word ws "—" ws measure { "," ws measure }     (* declare a measure family *)
            | "pop:" Name ws "—" ws text ws "n=" number [ ws "sampling=" word ]
            | "paper-file:" path | "artifact-dir:" path | "appendix:" text
            | "note:" text ;
role        = "system" | "baseline" | "benchmark" | "config" | "term"
            | "population" | "treatment" | "instrument" ;
```

## 2. Tree and details
```ebnf
node        = indent [ "!" ws ] statement [ ws "@" ws loci ] [ ws "--" ws text ] NL
              { deeper node | deeper detail } ;
detail      = indent [ "!" ws ] "artifact:" ws class ws path [ ws "=" ws payload ] [ ws "(" text ")" ] NL
            | indent "stat:" ws stat-item { ws stat-item } NL
            | indent "coded:" ws "raters=" number ws "n=" number [ ws "agreement=" number ] [ ws text ] NL
            | indent "note:" ws text NL ;
stat-item   = "test=" word | "p" ("<"|"=") number | "effect=" word "=" number
            | "ci=" range | "n=" number | "fit=" word "=" number | "model=" word ;
class       = "rule" | "script" | "test" | "bin" | "plot" | "data" | "run" | "doc" | "ext" | "none"
            | "transcript" | "codebook" | "instrument" | "prereg" | "dataset" | "model" ;
```
A `stat:` line belongs to the statement above it and holds the test, effect size, interval, sample size or model fit that licenses the value. A `coded:` line belongs to a quoted (coded) value and says who coded it, over how many units, with what agreement.

## 3. Statements
```ebnf
statement   = goal | quantified | unquantified ;
goal        = verb "(" mexpr ")" ;
quantified  = mexpr ws relation ws value [ ws unit ] [ ws "vs" ws refs ] ;
unquantified= mexpr ws "?" [ ws "vs" ws refs ] ;
refs        = subject { "," ws subject } ;                  (* variadic; first is the primary reference *)
mexpr       = measure "(" arg { "," ws arg } ")" ;
arg         = word | key "=" word | "n=" number | subject ;
subject     = Name [ "[" config { "," config } "]" ]
            | "{" Name { "," ws Name } "}" ;                 (* a claim made of all named treatments *)
verb        = "improve" | "reduce" | "increase" | "bound" | "preserve" | "provide" | "enable" | "explain" | "find"
            | "characterize" | "correlate" | "predict" | "recommend" | "validate" | "propose" | "replicate" | "refute" ;
relation    = "=" | "≈" | "<" | ">" | "≤" | "≥" | "∈" | "∝" | "decreasing-in" | "increasing-in" | "depends-on"
            | "correlates-with" | "predicts" | "no-effect-on" | "mediated-by" | "moderated-by" ;
value       = number | signed | range | set | word | "?" | "ns" | quoted ;
```
`ns` = tested and not significant; requires a `stat:` line. A quoted value is a coded category; requires a `coded:` line. `n=` is the sample size of that statement and is exempt from refinement rule 2.

## 4. Measure families
The seven v1.0 families plus:
| family | measures |
|---|---|
| quality | precision, recall, f1, auc, mcc, accuracy, brier |
| agreement | kappa, alpha, icc, percent-agreement |
| psychometrics | cfi, tli, rmsea, srmr, cronbach, omega, ave, cr, loading, htmt |
| effect | beta, path, odds, rrr, coef, r2, f2, d, cliffs, delta |
| process | turnaround, time-to-first-review, workload, participation, churn, engagement |
| prevalence | share, count, frequency, rate, themes, posts |
| perception | attitude, satisfaction, burnout, intention, enjoyment, trust |
| fairness | disparity, parity, selection-odds, assignment-risk |
A paper declares further families with `family:`; the checker reads them.

## 5. Refinement rule 2 (revised)
The parent's word arguments all appear among the child's, in the same order. A parent `key=value` may appear in the child unchanged or with a narrower value of the same key. `n=` is exempt.

## 6. Verbs, by use
improve/reduce/increase/bound: a directed change or limit. preserve/provide/enable: a property kept or given. explain: what a quantity depends on. find: defects or instances discovered. characterize: a description or taxonomy with no direction. correlate/predict: an association or a predictive relation, not causal. recommend: a practitioner recommendation. validate: an instrument, model or method shown to measure what it claims. propose: an instrument, taxonomy or definition offered. replicate/refute: a prior result repeated or contradicted (name it with `vs`).
