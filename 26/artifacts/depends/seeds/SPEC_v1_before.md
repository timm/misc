# SPEC v1.0 — BNF and glossary (before)

## BNF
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

## Glossary

### Verbs
verb        = "improve" | "reduce" | "increase" | "bound" | "preserve"
            | "provide" | "enable" | "explain" | "find" ;

### Relations
relation    = "=" | "≈" | "<" | ">" | "≤" | "≥" | "∈" | "∝"
            | "decreasing-in" | "increasing-in" | "depends-on" ;

### Units
unit        = "cycles" | "µs" | "ms" | "s" | "%" | "×" | "MB" | "GB/s" | "LoC" | "person-hour" | noun ;

### Name roles
role        = "system" | "baseline" | "benchmark" | "config" | "term" ;

### Measure families
| Family | Measures |
|---|---|
| `performance` | `latency`, `throughput`, `iops`, `speedup`, `bandwidth`, `amortization` |
| `overhead` | `slowdown`, `overhead`, `latency`, `throughput`, `space-overhead`, `memory` (relative to a baseline) |
| `footprint` | `memory`, `size`, `space-overhead`, `tcb` |
| `correctness` | `regressions`, `errors`, `crash-consistency`, `use-cases` |
| `safety` | `attacks`, `detections`, `bugs`, `safety` |
| `generality` | `support`, `hypervisors`, `kernels`, `platforms` |
| `usability` | `effort`, `changes`, `loc` |


### Locus tokens
| Token | Meaning |
|---|---|
| `C3`, `E3` | appendix claim / experiment id |
| `§4.2`, `§A.4.1` | section |
| `fig4`, `table1` | figure, table (camera-ready numbering) |
| `p648`, `p648-649` | printed page(s) |
| `l15-18` | line(s) in `pdftotext -layout` output of that page |
| `abstract` | the abstract |


### Artifact classes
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

