# Claim lineage DSL — language specification (v1.3, consolidated)

A notation for writing what a paper claims as one nested tree: from a goal any paper in the field could share (*improve performance*), through ever more specific statements (*of VMs*, *of VM start-up*, *of cold start-up*), down to the number a figure reports, the statistics that license it, the mechanism that explains it, and the artifact that produces it. Read top-down, the tree explains a paper in a few lines; read bottom-up, it shows exactly which evidence supports which sentence.

This file merges v1.0 (`anjo/language/SPEC.md`, 2026-09-16) with the changes made after testing it on 30 ICSE 2026 papers: v1.1 (human and social aspects), v1.2 (testing and analysis, plus mechanism lines), v1.3 (AI for SE). It replaces reading those files in order. §14 lists changes proposed after a fourth area (formal methods) that are **not** yet implemented. §15 gives the version history.

**Checker.** `node language/check_v13.js FILE.dsl [FILE.dsl ...]` (parser `language/dsl_v13.js`) enforces everything in §1–§12. The browser viewer `anjo/language/zoom.html` still uses the v1.0 parser.

---

## 1. Two examples

A systems paper:
```
paper: eurosys2022-isolating-at-the-hardware-limit-with-virtines
title: Isolating Functions at the Hardware Limit with Virtines
system: Wasp
name: system Wasp — runtime that creates and runs virtines
name: baseline vmrun — the bare VM-entry instruction; the hardware floor
name: benchmark echo — minimal echo server booted inside a virtine
name: config cache — reuse a pooled, pre-created context
name: config async — clean the reused context asynchronously

improve(performance)
  improve(performance(vm))
    reduce(latency(vm, start))
      reduce(latency(vm, start, cold))
        latency(vm, start, cold, echo, Wasp) < 1 ms @ C3 E3 §4.2 fig4 p648-649
          latency(vm, start, cold, echo, Wasp) < 300 µs @ p649 l15-18 -- entry + recv + send
          artifact: rule Makefile:fig4_data l124-128
          artifact: data data_example/gold/data/fig4/echo-server.csv
      reduce(latency(vm, start, warm))
        latency(vm, start, warm, Wasp[cache,async]) ≈ 1.04× vs vmrun @ C4 E4 §5.2 fig8 p650-651
          artifact: data data_example/gold/data/fig8/wasp_create_cache_async.csv = 0.99× vs vmrun (median of 1000)
          ! artifact: data data_example/gold/data/fig8/wasp_create_cache_async.csv = 1.13× vs vmrun (mean; one cold trial of 1.79M cycles)
```

An empirical SE paper, using statistics, populations, a mechanism and a hedge:
```
paper: icse2026-example
title: A worked example
paper-version: arXiv 2601.00000v1
system: Tool
name: system Tool — the proposed test generator
name: baseline Base — the prior generator
pop: Projects — open-source Java projects n=40 sampling=convenience
family: coverage — branch, line

improve(coverage)
  improve(branch(tests))
    branch(tests, pop=Projects, Tool) > 12% vs Base @ §5.1 table3 p7 l12-15
      stat: test=wilcoxon p<0.01 effect=cliffs=0.41 n=40
      because: size(search-space, method) decreasing-in slicing @ §3 p4 → branch(tests) > 0 @ table3 p7
    branch(tests, pop=Projects, Tool) ≈ 0 vs Base -- on projects under 1K LoC
    ~ branch(tests, Tool) increasing-in project-size @ §6 p9 -- two data points
```

Each line is one statement or one detail. Indentation makes a statement a refinement of the line above. Goal lines name no system and can be shared with other papers; lines below them add a subject, a number, and evidence.

---

## 2. File structure and header

```ebnf
file        = header NL tree ;
header      = { header-line NL } ;
header-line = "paper:" id | "title:" text | "venue:" text | "system:" Name
            | "paper-version:" text                                  (* "arXiv 2601.01514v1" or "ACM DL": fixes page and line numbers *)
            | "name:" role ws Name ws "—" ws text                     (* legend entry, §4 *)
            | "family:" word ws "—" ws measure { "," ws measure }     (* declare a measure family, §5 *)
            | "pop:" Name ws "—" ws text ws "n=" ( number | "?" ) [ ws "sampling=" word ]   (* a population or sample *)
            | "paper-file:" path | "artifact-dir:" path | "appendix:" text
            | "note:" text ;
role        = "system" | "baseline" | "benchmark" | "config" | "term"
            | "population" | "treatment" | "instrument" ;

tree        = { node } ;
node        = indent [ "!" ws ] [ "~" ws ] statement [ ws "@" ws loci ] [ ws "--" ws text ] NL
              { deeper node | deeper detail } ;
detail      = indent [ "!" ws ] "artifact:" ws class ws path [ ws "=" ws payload ] [ ws "(" text ")" ] NL   (* §8 *)
            | indent "stat:" ws stat-item { ws stat-item } NL                                             (* §8 *)
            | indent "coded:" ws "raters=" ( number | "?" ) ws "n=" number [ ws "agreement=" number ] [ ws text ] NL
            | indent "defines:" ws ( quoted | text ) NL                                                   (* a definition the paper proposes *)
            | indent [ "!" ws ] [ "~" ws ] ( "because:" | "unless:" | "assume:" ) ws chain NL             (* §9 *)
            | indent "note:" ws text NL ;
```

Indentation is two spaces per level; a child may not skip a level. A node's children are the lines indented one level deeper: further statements (refinements) and details. Blank lines and lines starting with `#` are ignored. A `pop:` header also registers its Name with role `population`. A `family:` header adds its measures to the family table for that file.

---

## 3. Statements

```ebnf
statement   = goal | quantified | unquantified ;
goal        = verb "(" ( family | mexpr ) ")" [ ws "vs" ws refs ] ;   (* no system, no number; vs names prior work *)
quantified  = mexpr ws relation ws value [ ws unit ] [ ws "vs" ws refs ] ;
unquantified= mexpr ws "?" [ ws "vs" ws refs ] ;                      (* asserted, quantified by nobody *)

mexpr       = measure "(" arg { "," ws arg } ")" ;
arg         = word | key "=" word | key "=" subject | "n=" number | subject ;
subject     = Name [ "[" config { "," config } "]" ]
            | "{" Name { "," ws Name } "}" ;                          (* all named treatments together *)

refs        = ref { "," ws ref } ;                                    (* variadic; the first is the primary reference *)
ref         = subject                                                 (* another system *)
            | level | key "=" level                                   (* a level of one of this statement's arguments *)
            | "[" digits { "," ws digits } "]"                        (* citation keys *)
            | ( "max" | "min" ) "{" subject { "," ws subject } "}" ;  (* the strongest / weakest of these, per condition *)

verb        = "improve" | "reduce" | "increase" | "bound" | "preserve" | "provide" | "enable" | "explain" | "find"
            | "characterize" | "correlate" | "predict" | "recommend" | "validate" | "propose"
            | "replicate" | "refute" | "novel" ;
relation    = "=" | "≈" | "<" | ">" | "≤" | "≥" | "∈" | "∝"
            | "decreasing-in" | "increasing-in" | "depends-on" | "saturating-in" | "peaks-at"
            | "correlates-with" | "predicts" | "no-effect-on" | "independent-of"
            | "mediated-by" | "moderated-by" | "updated-by" ;
value       = number | signed | range | set | word | "?"
            | "ns"                                                    (* tested, not significant; needs stat: *)
            | quoted                                                  (* a coded category; needs coded: *)
            | number "/" number                                       (* k of n: wins in 9/13 programs *)
            | "shown"                                                 (* evidenced by an example, figure or quote, not counted; needs a locus *)
            | mexpr ;                                                 (* compare two measures: helpfulness(X) < accuracy(X) *)
range       = "[" number "," ws number "]" ;
set         = "{" word { "," ws word } "}" ;
quoted      = '"' text '"' | "“" text "”" ;
number      = digits [ "." digits ] [ "K" | "M" ] ;
unit        = "cycles" | "µs" | "ms" | "s" | "%" | "×" | "MB" | "GB/s" | "LoC" | "person-hour" | noun | "per" ws number ws noun ;
```

**Measure.** The quantity asserted, lower-case. A family name (§5) may stand in for a measure at the upper levels; specific measures refine it.

**Arguments.** Comma-separated words, general first: the object (`vm`, `tests`), the operation (`start`, `attach`), qualifiers (`cold`, `generated`), a benchmark (`echo`, `defects4j`), conditions as `key=value` (`threads=24`, `llm=gpt4o`). Every argument is one word or a hyphenated compound. Three argument forms carry extra meaning:
- `n=42` is the sample size of that statement. It is exempt from refinement rule 2.
- `pop=Name` cites a `pop:` header. The statement's `n=` may not exceed that population's size.
- `key=Subject[config]` names a reference point: `time(coverage, reach=AFLpp[24h], Tool) = 15 h`.

**Subject.** The system under evaluation: one capitalised word, always the last argument. A configuration goes in brackets, never in the name: `Wasp[snapshot]`, `SafePM[noasan]`. Benchmarks and targets are lower-case arguments. A set subject `{Gpt4o, Mistral}` makes one claim about all its members together; its children may be about any member or subset (§6 rule 5).

**References (`vs`).** A capitalised reference is another system, spelled as the paper spells it (`vs Native`, `vs PMDK`). Several references are comma-separated; the first is primary, and `stat: vs=Name` says which one a test belongs to. A lower-case reference is a level of one of the statement's own arguments: `share(pass, benchmark=hana, Tool) < 0.56 vs mysql` or `vs phase=analysis`. `vs [3, 15]` names cited work. `vs max{A, B, C}` compares with whichever is strongest in each condition.

**Goals** are the upper levels: no system, no number. Identical goals from different papers merge (§11). Use the paper's direction:

| verb | use |
|---|---|
| improve, reduce, increase, bound | a directed change or a limit |
| preserve, provide, enable | a property kept or given |
| explain | what a quantity depends on |
| find | defects or instances discovered |
| characterize | a description or taxonomy with no direction |
| correlate, predict | an association or a predictive relation, not causal |
| recommend | a practitioner recommendation |
| validate | an instrument, model or method shown to measure what it claims |
| propose | an instrument, taxonomy or definition offered |
| replicate, refute | a prior result repeated or contradicted; name it with `vs` |
| novel | the paper claims to be first; `vs` names what came before |

**Quantified statements** carry the paper's number, unit and reference. Relative values are signed percentages (`-12%`) or factors (`1.5×`). Ranges are the envelope of the children (`∈ [1.16, 2.00]×`). Trends name the variable (`decreasing-in n`, `saturating-in budget`, `peaks-at lambda=0.1`). Null results put the measure first: `f1(ETest) independent-of temperature`. Never write a subjective word as a value ("acceptable", "reasonable"). If no source gives a number, write `?`; if the paper shows it without counting, write `shown`.

**Ordinal words.** For an evidenced but uncounted prevalence ("rarely", "most"), use `none`, `rare`, `some`, `often`, `most` or `all` with share, count, frequency or rate.

---

## 4. Names

The header's `name:` lines are the legend for every non-obvious word. Roles:

| role | what it names |
|---|---|
| system | the subject |
| baseline | what it is compared with |
| benchmark | what is run |
| config | a bracketed variant |
| term | the paper's own vocabulary |
| population | people, projects or artifacts studied (usually declared with `pop:`) |
| treatment | an intervention given to a population |
| instrument | a questionnaire, scale or coding scheme |

Systems, baselines, benchmarks and configs are single words. If the paper uses a phrase, pick one word and gloss it. When a variant's name contains the system's name, separate the two: `SafePM w/o ASan` becomes `SafePM[noasan]`. The checker warns when a capitalised subject, baseline or config has no `name:` line.

---

## 5. Measure families

| family | measures |
|---|---|
| performance | latency, throughput, iops, speedup, bandwidth, amortization, slowdown, overhead |
| overhead | slowdown, overhead, latency, throughput, iops, amortization, space-overhead, memory |
| footprint | memory, size, space-overhead, tcb, image-size |
| correctness | regressions, errors, crash-consistency, use-cases, correctness |
| safety | attacks, detections, bugs, safety |
| generality | support, hypervisors, kernels, platforms |
| usability | effort, changes, loc |
| quality | precision, recall, f1, auc, mcc, accuracy, brier |
| agreement | kappa, alpha, icc, percent-agreement |
| psychometrics | cfi, tli, rmsea, srmr, cronbach, omega, ave, cr, loading, htmt |
| effect | beta, path, odds, rrr, coef, r2, f2, d, cliffs, delta |
| process | turnaround, time-to-first-review, workload, participation, churn, engagement |
| prevalence | share, count, frequency, rate, themes, posts, diversity, entropy, wins |
| perception | attitude, satisfaction, burnout, intention, enjoyment, trust |
| fairness | disparity, parity, selection-odds, assignment-risk |

The table is open. A paper adds a family or measures with a `family:` header. The checker warns about a measure found nowhere, and does not reject it. Measure names grow with every new area studied, so reuse before inventing.

---

## 6. Refinement

A child statement refines its parent when a reader can reach it from the parent by adding an argument, a subject, a number or a condition. Mechanically:

1. **Measure.** The child's measure equals the parent's or belongs to the parent's family. Exception: a prevalence measure (count, share, themes…) may sit under any quantified parent as its evidence.
2. **Arguments.** The parent's arguments (subject excluded) all appear among the child's, in the same order. A parent `key=value` is also matched by a child with the same key and a narrower value. A bare parent word `w` is matched by a child `w=value`, which binds the open slot. `n=` is ignored.
3. **Direction.** A `reduce` or `bound` parent has no child with `>`, `≥` or `increasing-in`. An `increase` parent has no child with `<`, `≤` or `decreasing-in`. Exceptions: a negative change under reduce (`> -20%`), a `+`-signed bound under increase (`≤ +122%`), and a child whose subject is a `name: baseline` (a limit of the baseline, not of the goal).
4. **Containment.** A quantified child sits inside its quantified parent's value: a point in a range, or a tighter bound. This is the reader's judgement and is not checked.
5. **Subject.** A child's subject is the parent's subject, a member or subset of the parent's `{…}` set, or the parent's first `vs` reference.

A goal may not sit under a quantified statement. A child that contradicts its parent stays in the tree, prefixed `!` (§10), so the disagreement is visible where it matters. Depth is free: each level answers "more specifically, what?" for the level above.

---

## 7. Loci

`@ …` says where in the paper the statement is made or its number printed. Space-separated tokens, any order:

| token | meaning |
|---|---|
| `C3`, `E3` | appendix claim or experiment id |
| `§4.2`, `§A.4.1` | section |
| `fig4`, `fig4b`, `table1` | figure, table |
| `p648`, `p648-649` | page(s), in the edition named by `paper-version:` |
| `l15-18` | line(s) in `pdftotext -layout` output of that page |
| `c1`, `c2` | column of a two-column page |
| `A.2`, `A.2.1` | appendix section |
| `abstract` | the abstract |

A `because:` link may carry its own locus, so a mechanism assembled from several places stays traceable link by link.

---

## 8. Evidence details

### artifact:
`artifact: <class> <path> [l<lines>] [= payload] [(note)]` says what produces or holds the evidence. Paths are repository-relative; `rule` paths name the Makefile target after a colon.

| class | points at | payload |
|---|---|---|
| rule | a build or run rule (`Makefile:fig8_data l136-156`) | — |
| script | the program that runs the experiment | — |
| test | a pass/fail test | `= 5 kernels` |
| bin | the measured binary | — |
| plot | how a figure is drawn from outputs | — |
| data | shipped results; the number read from them | `= 0.99× vs vmrun (median)` |
| run | an observed execution output (reserved for an execution step) | numbers |
| doc | a stated procedure or gap | — |
| ext | evidence outside the deposit | — |
| none | looked at that path and found nothing | — |
| transcript | interview or think-aloud transcripts | — |
| codebook | a qualitative coding scheme | — |
| instrument | a questionnaire or scale | — |
| prereg | a pre-registration | — |
| dataset | a released dataset | — |
| model | a released trained model | — |
| cite | a finding carried over from a cited study (`artifact: cite [89] = novices trust less`) | text |
| oracle | how a ground-truth reference was built (`(producers=3 kind=expert)`) | — |

A `data` payload with a value is the artifact's own number. When it disagrees with the paper's, prefix the line `!`.

### stat:
One line under the statement whose value it licenses. Items, space-separated:

```ebnf
stat-item   = "test=" word | "p" ( "<" | "=" | ">" ) number | "effect=" word "=" ( number | word )
            | "ci=" range | "n=" number | "fit=" word "=" number | "model=" word
            | "sd=" number | "iqr=" range | "median=" number | "mean=" number | "spread=" number
            | "q" digits "=" number                         (* percentile: q90=346, q100=max *)
            | "margin=" number | "level=" number            (* margin of error at a confidence level *)
            | "pooled=[" measure { "," measure } "]"        (* the value averages several measures *)
            | "vs=" Name | "correction=" word ;             (* which reference a test belongs to; multiple-comparison correction *)
```
Example: `stat: test=wilcoxon p<0.01 effect=cliffs=0.41 n=40 vs=Base correction=holm`. An effect-size band without a number is written as a word: `effect=d=medium`.

### coded:
`coded: raters=2 n=805 agreement=0.81` belongs to a quoted (coded) value and says who coded it, over how many units, with what agreement. `raters=?` records coding by an unstated number of people.

### defines:
`defines: "trust is the willingness to rely on an output"` records a definition the paper proposes, under a `propose(...)` goal.

---

## 9. Mechanisms: because, unless, assume

The tree says what is claimed and where the evidence is. These lines say why.

```ebnf
chain       = link { ws "→" ws link } [ ws "|" ws cond { "," ws cond } ] ;
link        = mexpr [ ws relation ws value [ ws unit ] ] [ ws "@" ws loci ] ;   (* system-free; no vs *)
```

- `because:` is the mechanism. Read `A → B` as "A, therefore B". It needs at least two links. Its last link must generalise the statement it sits under: same measure family, arguments a subsequence of the statement's, and a direction that does not oppose it.
- `unless:` is the condition under which the statement fails (a rebuttal).
- `assume:` is a premise the chain needs and the paper does not test. It may not restate the statement.
- Links name no system. A mechanism is a claim about a class, so two papers stating the same chain share a mechanism.
- `~ because:` marks a mechanism the paper only hypothesises. It does not count as evidenced.

```
slowdown(isolation, call) decreasing-in work @ §6.1 fig11 p652
  because: cost(isolation, call) = fixed @ §5.2 p650 → share(cost, call) decreasing-in work → slowdown(isolation, call) decreasing-in work
  assume: cost(isolation, call) independent-of work
  unless: exits(isolation, call) increasing-in io → cost(isolation, call) increasing-in io @ §6.3 p653
```

---

## 10. Markers and notes

- `!` before a statement or detail: this source disagrees with the parent or a sibling. The line stays where the disagreement is.
- `~` before a statement or mechanism: the paper hedges it ("may", "we hypothesise", two data points).
- `?` in the value position: asserted, quantified by nobody.
- `ns`: tested and not significant. `shown`: evidenced but not counted.
- `-- text` at the end of a statement: a short gloss.
- `note:` detail: anything longer.

Reading the flags off a tree gives the review:
- a `?` with no quantified child is an unmeasured claim;
- a `!` is a disagreement between paper, appendix and artifact;
- a `~` is a hedged claim or mechanism;
- a quantified statement with no `artifact:` above or below it is paper-only;
- a `none` is a gap in the deposit.

---

## 11. Merging across papers

Two nodes merge when their statements are identical after whitespace normalisation and neither names a subject. In practice these are goals, and `because:` chains, which are also system-free. Children of merged nodes are concatenated, so under `improve(recall)` the reader sees every paper's recall statements side by side, each labelled with its system. To make a merge happen, write the same goal; to prevent one, add an argument.

Goals used across papers so far include `improve(performance)`, `bound(overhead)`, `reduce(footprint)`, `preserve(correctness)`, `provide(safety)`, `find(bugs)`, `explain(performance)`, `improve(precision)`, `improve(recall)`, `reduce(time)`, `propose(...)`. Reuse before inventing.

---

## 12. Checker warnings

`check_v13.js` reports, per line:
- **Parsing:** unknown verb, relation, artifact class, role, stat item or locus token; unparsable statement, name, family or pop line; indentation errors.
- **Legend:** a subject, baseline, config or set member with no `name:` line; a `pop=` with no `pop:` header; a lower-case `vs` level that is not a level of the statement's arguments.
- **Values:** `ns` without `stat:`; a quoted value without `coded:`; `shown` without a locus; a k/n value with k > n; an `n=` larger than its population.
- **Refinement:** rules 1, 2, 3 and 5 of §6; a goal under a quantified statement; a goal naming a system.
- **Mechanisms:** a link naming a system; a `because:` with one link; a chain that does not end on its statement; an `assume:` restating its statement.
- **Vocabulary:** a measure found in no family. This is advice, not an error.

---

## 13. Open items

- `run:` evidence has no producer yet; an execution step would add it next to `data:` lines.
- Rule 4 (value containment) is not checked mechanically.
- Measure names do not converge: 649 distinct names over 40 papers. A shared registry is needed.
- The viewer `zoom.html` has not been updated past v1.0.

---

## 14. Proposed for v1.4 (not implemented)

From ten ICSE 2026 formal-methods papers. The v1.3 checker rejects these forms.

```ebnf
subject    += "{" member ws ( "∪" | "∩" ) ws member { ws ( "∪" | "∩" ) ws member } "}"   (* what either / both achieve *)
            | ( "max" | "min" ) "{" member { "," ws member } "}" ;                        (* best-of as a subject *)
member      = Name [ "[" config { "," config } "]" ] ;                                    (* set members may carry configs *)
arg        += mexpr                                                     (* ratio(accuracy(X), accuracy(Y)) *)
            | measure "(" word ")" ws relation ws number ;                (* threshold: count(ncf) ≤ 9 *)
relation   += "⊇" | "not-" relation ;                                   (* containment of result sets; negation *)
value      += ( "O" | "Θ" | "Ω" ) "(" text ")"                          (* asymptotic bound *)
            | "proved" ;                                                (* established by derivation; needs a locus *)
quantified += mexpr ws relation ws value [ ws unit ] ws "?" ;            (* relation asserted, not evidenced *)
```
- Evidence class `proof` (`artifact: proof theorem1 p10 l25-31`).
- Stat items `over=` (number of fits summarised) and `agg=` (how a value aggregates a condition, `agg=ratio-of-means:llm`).
- Locus tokens `alg1`, `def1`.
- Argument levels `all` and `any` (`k=all`: holds at every level).
- Rule 1: children of `recommend` and `validate` goals may use any measure family.
- Rule 5: a child's subject may be a member of the parent's `max{}` or `min{}`.
- `coded: n=?` allowed.

---

## 15. Version history

| version | tested on | main additions |
|---|---|---|
| 1.0 | three systems papers | tree, goals, loci, artifact classes, refinement rules 1–4, merging |
| 1.1 | 10 human and social papers | `stat:`, `coded:`, `family:`, `pop:`, `paper-version:`; set subjects; variadic `vs`; `n=`; `ns` and quoted values; 8 verbs, 5 relations, 8 families, 3 roles, 6 classes |
| 1.2 | 10 testing and analysis papers | `because:`/`unless:`/`assume:`; condition levels in `vs`; `key=Subject`; k/n and `shown` values; 7 stat items; `c1`/`c2`; `novel`, `saturating-in`; rules 1, 3 revised and rule 5 added |
| 1.3 | 10 AI-for-SE papers | `~` hedge; `defines:`; `vs` on goals; citation and best-of references; measure as value; `peaks-at`; `cite`, `oracle`; 4 stat items; ordinal words; `pop: n=?`; rule 2 revised; population-size check |
| 1.4 (proposed) | 10 formal-methods papers | see §14 |

Delta measurements across the four areas are in `ASYMPTOTE.md`. Per-round failure logs are in `FAILURES.md`, `FAILURES_r2.md` and each area's `*.fail.json`.
