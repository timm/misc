# Claim lineage DSL — specification v1.3 (consolidated)

v1.2 (SPEC_v1.2.md) plus the changes from the 10-paper AI-for-SE study (icse26_ai4se/*.fail.json). Everything not restated is unchanged.

## 1. Header
```ebnf
header-line += "pop:" Name ws "—" ws text ws "n=" ( number | "?" ) [ ws "sampling=" word ] ;   (* size may be unstated *)
```

## 2. Tree and details
```ebnf
node        = indent [ "!" ws ] [ "~" ws ] statement [ ws "@" ws loci ] [ ws "--" ws text ] NL { deeper node | deeper detail } ;
detail     += indent [ "~" ws ] ( "because:" | "unless:" | "assume:" ) ws chain NL
            | indent "defines:" ws ( quoted | text ) NL ;          (* a definition the paper proposes *)
stat-item  += "q" digits "=" number                                (* percentile: q90=346 *)
            | "margin=" number | "level=" number                   (* margin of error at a confidence level *)
            | "pooled=[" measure { "," measure } "]" ;             (* value averages several measures *)
class      += "cite" | "oracle" ;
```
`~` marks a hedged statement or a hypothesised mechanism: the paper says "may", "we hypothesise", or shows two data points. A hedged `because:` does not earn CEA4. `artifact: cite [89] = text` records a finding carried over from a cited study. `artifact: oracle path (producers=3 kind=expert)` records how a ground-truth reference was built.

## 3. Statements
```ebnf
goal        = verb "(" mexpr ")" [ ws "vs" ws refs ] ;             (* novel/replicate/refute name prior work *)
ref        += "[" digits { "," ws digits } "]"                     (* citation keys *)
            | ( "max" | "min" ) "{" subject { "," ws subject } "}" ;   (* strongest/weakest of these, per condition *)
value      += mexpr ;                                               (* compare two measures: helpfulness(X) < accuracy(X) *)
relation   += "peaks-at" ;                                          (* unimodal: grir(edit, lambda) peaks-at lambda=0.1 *)
```

## 4. Glossary
Ordinal words for evidenced but uncounted prevalence: `none`, `rare`, `some`, `often`, `most`, `all`. Use them with share, count, frequency or rate when the paper gives a frequency word and no number.

## 5. Refinement rules
- Rule 2: a bare parent word `w` is satisfied by a child `w=value`; the child binds the open slot.
- New population check: a statement's `n=` may not exceed the size of the `pop=` it cites.
