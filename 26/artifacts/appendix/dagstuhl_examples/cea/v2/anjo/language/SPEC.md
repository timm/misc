# Claim lineage DSL — language specification (v1.0)

A notation for writing what a paper claims as one nested tree: from a goal any paper in the field could share (*improve performance*), through ever more specific statements (*of VMs*, *of VM start-up*, *of cold start-up*), down to the number a figure reports and the script, data file or execution result in the artifact that produces it. Read top-down, the tree explains a paper in a few lines; read bottom-up, it shows exactly which experiment supports which sentence.

Written 2026-09-16, replacing v0.3. Papers are described directly in this notation; there is no separate review report.

**Files.** One `anjo/claims/<example-id>.dsl` per paper (`example-id` from `appendix-paper-examples/examples.json`). The viewer `anjo/language/zoom.html` parses these files in the browser (list in `anjo/language/papers.js`) and merges the trees of all papers where their statements coincide. Nothing else is generated.

---

## 1. One example, top to bottom

```
paper: eurosys2022-isolating-at-the-hardware-limit-with-virtines
title: Isolating Functions at the Hardware Limit with Virtines
system: Wasp
name: system Wasp — runtime that creates and runs virtines
name: term virtine — a function run in its own minimal hardware-virtualised context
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
          artifact: plot plotgen/fig4-boot-milestones.py
          artifact: data data_example/gold/data/fig4/echo-server.csv
      reduce(latency(vm, start, warm))
        latency(vm, start, warm, Wasp[cache,async]) ≈ 1.04× vs vmrun @ C4 E4 §5.2 fig8 p650-651
          artifact: rule Makefile:fig8_data l136-156
          artifact: data data_example/gold/data/fig8/wasp_create_cache_async.csv = 0.99× vs vmrun (median of 1000)
          ! artifact: data data_example/gold/data/fig8/wasp_create_cache_async.csv = 1.13× vs vmrun (mean; one cold trial of 1.79M cycles)
```

Each line is one statement; indentation makes it a refinement of the line above. The first three levels name no system and can therefore be shared with other papers. The fourth introduces `Wasp` and a number; the lines below it point at the paper (`@ …`) and the artifact (`artifact:`).

---

## 2. File structure

```ebnf
file        = header NL tree ;
header      = { header-line NL } ;
header-line = "paper:" id | "title:" text | "venue:" text | "system:" Name
            | "name:" role ws Name ws "—" ws text          (* legend entry, §4 *)
            | "paper-file:" path | "artifact-dir:" path | "appendix:" text
            | "note:" text ;
role        = "system" | "baseline" | "benchmark" | "config" | "term" ;

tree        = { node } ;
node        = indent [ "!" ws ] statement [ ws "@" ws loci ] [ ws "--" ws text ] NL
              { deeper node | deeper detail } ;
detail      = indent [ "!" ws ] "artifact:" ws class ws path [ ws "=" ws payload ] [ ws "(" text ")" ] NL
            | indent "note:" ws text NL ;
```

Indentation is two spaces per level. A node's children are the lines indented one level deeper: further statements (refinements) and details (`artifact:`, `note:`). Blank lines and lines starting with `#` are ignored.

---

## 3. Statements

```ebnf
statement   = goal | quantified | unquantified ;
goal        = verb "(" mexpr ")" ;                          (* no system, no number *)
quantified  = mexpr ws relation ws value [ ws unit ] [ ws "vs" ws Name ] ;
unquantified= mexpr ws "?" [ ws "vs" ws Name ] ;             (* asserted, never measured *)

mexpr       = measure "(" arg { "," ws arg } ")" ;
arg         = word | key "=" word | subject ;
subject     = Name [ "[" config { "," config } "]" ] ;      (* capitalised; at most one, last *)

verb        = "improve" | "reduce" | "increase" | "bound" | "preserve"
            | "provide" | "enable" | "explain" | "find" ;
relation    = "=" | "≈" | "<" | ">" | "≤" | "≥" | "∈" | "∝"
            | "decreasing-in" | "increasing-in" | "depends-on" ;
value       = number | signed | range | set | word | "?" ;
range       = "[" number "," ws number "]" ;
set         = "{" word { "," ws word } "}" ;
number      = digits [ "." digits ] [ "K" | "M" ] ;
unit        = "cycles" | "µs" | "ms" | "s" | "%" | "×" | "MB" | "GB/s" | "LoC" | "person-hour" | noun ;
```

**Measure.** The quantity asserted, lower-case. A *family* name may stand in for a measure at the upper levels (`performance`, `overhead`, `footprint`, `correctness`, `safety`, `generality`, `usability`); the specific measures below refine it:

| Family | Measures |
|---|---|
| `performance` | `latency`, `throughput`, `iops`, `speedup`, `bandwidth`, `amortization` |
| `overhead` | `slowdown`, `overhead`, `latency`, `throughput`, `space-overhead`, `memory` (relative to a baseline) |
| `footprint` | `memory`, `size`, `space-overhead`, `tcb` |
| `correctness` | `regressions`, `errors`, `crash-consistency`, `use-cases` |
| `safety` | `attacks`, `detections`, `bugs`, `safety` |
| `generality` | `support`, `hypervisors`, `kernels`, `platforms` |
| `usability` | `effort`, `changes`, `loc` |

The table is open: add a measure by using it; add a family only when no existing one fits. The viewer warns about unknown measures rather than rejecting them.

**Arguments.** Comma-separated words, general first: the object (`vm`, `memory`, `isolation`), the operation (`start`, `attach`, `insert`), qualifiers (`cold`, `warm`, `attached`), a benchmark (`echo`, `fib`, `xfstests`), conditions as `key=value` (`n=0`, `image=16MB`, `threads=24`). Every argument is one word or a hyphenated compound; the header's `name:` lines gloss the ones a reader cannot guess.

**Subject.** The system under evaluation, a single capitalised word (`Wasp`, `SafePM`, `VMSH`), always the last argument. A configuration goes in brackets, never into the name: `Wasp[snapshot]`, `SafePM[noasan]`, `VMSH[ioregionfd]`. Baselines are also single words after `vs`, spelled as the paper spells them (`vs Native`, `vs vmrun`, `vs PMDK`, `vs Qemu`). Benchmarks and targets are lower-case arguments, not part of the subject (`throughput(http, Wasp)`, not `throughput(Wasp-http)`; `bugs(pmdk, SafePM)`). When the paper's own name for a variant contains the system name (`SafePM w/o ASan`, `vmsh-blk`), separate the two: `SafePM[noasan]`, `VMSH[blk]`.

**Verb statements** are the upper levels. They carry no system and no number, so identical verb statements from different papers merge in the viewer. Use the paper's own direction: `reduce(latency(vm, start))` when the paper lowers something, `bound(overhead(…))` when it shows a cost stays acceptable, `preserve(…)` for a property kept, `provide(…)` for a guarantee given, `explain(…)` for a characterisation (what a cost depends on), `find(…)` for defects discovered.

**Quantified statements** carry the paper's number with its unit and, for comparisons, the baseline. Relative values are signed percentages (`-12%`) or factors (`1.5×`); ranges are the envelope of the children (`∈ [1.16, 2.00]×`); trends name the variable (`decreasing-in n`, `increasing-in image-size`, `depends-on mode`). Never write a subjective word as a value ("acceptable", "reasonable"): if no source gives a number, the statement is unquantified (`?`).

---

## 4. Names

The header's `name:` lines are the legend for every non-obvious word in the tree. Roles: `system` (the subject), `baseline` (what it is compared to), `benchmark` (what is run), `config` (a bracketed variant), `term` (the paper's vocabulary, e.g. *virtine*). Systems, baselines, benchmarks and configs are single words; if the paper uses a phrase, pick one word and gloss it (`name: benchmark pmembench — PMDK's persistent-index microbenchmark`).

---

## 5. Refinement

A child statement refines its parent when a reader can reach it from the parent by *adding*: an argument, a system, a number, a condition. Mechanically:

1. the child's measure equals the parent's, or belongs to the parent's family;
2. the parent's arguments (system excluded) all appear among the child's, in the same order;
3. a `reduce`/`bound` parent has no child with `>`, `≥` or `increasing-in`; an `increase` parent none with `<`, `≤` or `decreasing-in` — except when the value is a negative change (`> -20%` is a bound on a drop);
4. a quantified child sits inside its quantified parent's value (a point in a range, a tighter bound).

The viewer checks 1–3 and lists violations under *Well-formedness*. Rule 4 is the reader's judgement. A child that contradicts its parent — a number outside the bound, the opposite direction — stays in the tree, prefixed `!` (§7), so the disagreement is visible where it matters.

Depth is free. Two papers may descend at different rates; what matters is that each level answers "more specifically, what?" for the level above.

---

## 6. Loci and artifact evidence

**Loci** (`@ …`) say where in the paper the statement is made or its number printed. Space-separated tokens, any order:

| Token | Meaning |
|---|---|
| `C3`, `E3` | appendix claim / experiment id |
| `§4.2`, `§A.4.1` | section |
| `fig4`, `table1` | figure, table (camera-ready numbering) |
| `p648`, `p648-649` | printed page(s) |
| `l15-18` | line(s) in `pdftotext -layout` output of that page |
| `abstract` | the abstract |

**Artifact details** (`artifact: <class> <path> [= payload] [(note)]`) say what in the deposit produces or holds the evidence. Paths are repository-relative; `rule:` paths name the Makefile target after a colon; line spans follow the path.

| Class | Points at | Payload |
|---|---|---|
| `rule` | a build/run rule (`Makefile:fig8_data l136-156`) | — |
| `script` | the program that runs the experiment | — |
| `test` | a pass/fail test (`tests/test_attach.py::test_attach_4_4`) | `= 5 kernels` |
| `bin` | the measured binary | — |
| `plot` | how a figure is drawn from outputs | — |
| `data` | shipped results; the number read from them when there is one | `= 0.99× vs vmrun (median)` |
| `run` | an observed execution output — reserved for an execution step | numbers |
| `doc` | a stated procedure or gap (`EVALUATION.md l162`) | — |
| `ext` | evidence outside the deposit (a clone at run time, a hosted service) | — |
| `none` | looked at that path (or `tree`) and found nothing | — |

A `data` payload with a value is the artifact's own number and belongs next to the paper's: when they agree the artifact reproduces the paper; when they do not, prefix the line `!`.

---

## 7. Markers and notes

- `!` before a statement or an artifact line: this source disagrees with the parent or with a sibling (a number outside the claimed bound, a different direction, a file the appendix names that does not exist). The line stays where the disagreement is.
- `?` in the value position: asserted, quantified by nobody.
- `-- text` at the end of a statement: a short gloss (which configuration, what was summed).
- `note:` detail lines: anything longer — a wording problem in the appendix, why something is not measured.

Reading the flags off a tree gives the review: a `?` with no quantified child is an unmeasured claim; a `!` is a disagreement between paper, appendix and artifact; a quantified statement with no `artifact:` detail is paper-only; a `none` is a gap in the deposit.

---

## 8. Merging across papers

The viewer builds one forest from all files. Two nodes merge when their statements are identical after whitespace normalisation and neither names a system — in practice the verb statements of §3. Children of merged nodes are concatenated, so under `reduce(latency(vm, start))` the reader sees every paper's start-up statements side by side, each labelled with its system. Statements with a system never merge. To make a merge happen, write the same verb statement; to prevent one, add an argument.

Upper levels used so far: `improve(performance)`, `bound(overhead)`, `reduce(footprint)`, `preserve(correctness)`, `provide(safety)`, `improve(generality)`, `improve(usability)`, `find(bugs)`, `explain(performance)`. Reuse before inventing.

---

## 9. Viewer

`anjo/language/zoom.html` fetches every path in `anjo/language/papers.js`, parses the files with the grammar above and shows the merged forest as a collapsible tree. A depth slider sets how many levels are open; each node can also be toggled. Paper chips filter the forest to one paper. Merged nodes show which systems sit below them. `!`, `?`, paper-only and `none` are shown as flags; parse and refinement problems appear under *Well-formedness* — fix the `.dsl`, not the page.

Browsers block `fetch` from `file://`; serve the repository root (`python3 -m http.server 8000`) and open `http://localhost:8000/anjo/language/zoom.html`, or drop `.dsl` files onto the page. Deep links: `zoom.html#depth=3&paper=<example-id>`.

---

## 10. Open items

- `run:` evidence has no producer yet; an execution step would add it next to `data:` lines.
- The family table (§3) is seeded from three systems papers; software-engineering and security papers will add measures (`precision`, `recall`, `leakage`) and possibly a family.
- Rule 4 of §5 (value containment) is not checked mechanically; the reader marks violations `!`.
