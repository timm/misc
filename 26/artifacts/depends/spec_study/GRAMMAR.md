# Claim lineage DSL — grammar only (v1.3)

Extracted from SPEC.md. The §14 block is proposed v1.4 and is not implemented.

## §2. File structure and header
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
## §3. Statements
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
## §8. Evidence details
```ebnf
stat-item   = "test=" word | "p" ( "<" | "=" | ">" ) number | "effect=" word "=" ( number | word )
            | "ci=" range | "n=" number | "fit=" word "=" number | "model=" word
            | "sd=" number | "iqr=" range | "median=" number | "mean=" number | "spread=" number
            | "q" digits "=" number                         (* percentile: q90=346, q100=max *)
            | "margin=" number | "level=" number            (* margin of error at a confidence level *)
            | "pooled=[" measure { "," measure } "]"        (* the value averages several measures *)
            | "vs=" Name | "correction=" word ;             (* which reference a test belongs to; multiple-comparison correction *)
```
## §9. Mechanisms: because, unless, assume
```ebnf
chain       = link { ws "→" ws link } [ ws "|" ws cond { "," ws cond } ] ;
link        = mexpr [ ws relation ws value [ ws unit ] ] [ ws "@" ws loci ] ;   (* system-free; no vs *)
```
## §14. Proposed for v1.4 (not implemented)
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
