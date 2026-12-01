# Claim lineage DSL — specification v1.2 (consolidated)

v1.1 (SPEC_v1.1.md) plus the changes from the 10-paper testing-and-analysis study (FAILURES_r2.md) and task 2 (TASK2_because.md). Everything not restated is unchanged from v1.1 / v1.0.

## 1. Header — unchanged from v1.1

## 2. Tree and details
```ebnf
detail      = indent [ "!" ws ] "artifact:" ws class ws path [ ws "=" ws payload ] [ ws "(" text ")" ] NL
            | indent "stat:" ws stat-item { ws stat-item } NL
            | indent "coded:" ws "raters=" ( number | "?" ) ws "n=" number [ ws "agreement=" number ] [ ws text ] NL
            | indent [ "!" ws ] "because:" ws chain NL          (* mechanism: why the statement holds *)
            | indent "unless:" ws chain NL                        (* condition under which it fails *)
            | indent "assume:" ws chain NL                        (* untested premise *)
            | indent "note:" ws text NL ;
stat-item   = "test=" word | "p" ("<"|"="|">") number | "effect=" word "=" ( number | word )
            | "ci=" range | "n=" number | "fit=" word "=" number | "model=" word
            | "sd=" number | "iqr=" range | "median=" number | "mean=" number | "spread=" number
            | "vs=" Name | "correction=" word ;
chain       = link { ws "→" ws link } [ ws "|" ws cond { "," ws cond } ] ;
link        = mexpr [ ws relation ws value [ ws unit ] ] [ ws "@" ws loci ] ;   (* system-free; no vs *)
```
`vs=` in a `stat:` says which of a variadic `vs` list the test belongs to. `because:` needs two or more links; its last link generalises the statement it explains (same measure family, arguments a subsequence of the statement's, direction not opposed). `assume:` may not restate the statement.

## 3. Statements
```ebnf
quantified  = mexpr ws relation ws value [ ws unit ] [ ws "vs" ws refs ] ;
unquantified= mexpr ws "?" [ ws "vs" ws refs ] ;
refs        = ref { "," ws ref } ;
ref         = subject | level | key "=" level ;      (* a subject, or a level of one of the statement's arguments *)
arg         = word | key "=" word | key "=" subject | "n=" number | subject ;   (* key=Subject: a reference level, a population *)
verb       += "novel" ;                              (* first to do X; name the prior systems with vs *)
relation   += "independent-of" | "updated-by" | "saturating-in" ;
value      += number "/" number                      (* k of n: wins in k of n programs *)
            | "shown" ;                              (* evidenced by an example, figure or quote, not counted; needs a locus *)
```
A lower-case `vs` ref is a condition level: `share(pass, benchmark=hana) < 0.56 vs mysql`. A `key=Subject[config]` argument names a reference point: `time(coverage, reach=AFLpp[24h]) = 15 h`. `pop=Name` cites a `pop:` header. Null results are written measure-first: `f1(ETest) independent-of temperature`.

## 4. Measure families
v1.1 table; prevalence gains `diversity`, `entropy`, `wins`. Locus tokens gain `c1`/`c2` (column of a two-column page).

## 5. Refinement rules (revised)
- Rule 1 (measure): as before, plus a prevalence measure (count, share, themes…) may sit under any quantified parent as its evidence.
- Rule 2 (arguments): unchanged from v1.1.
- Rule 3 (direction): does not apply to a child whose subject is a `name: baseline`, nor to a `+`-signed bound (`≤ +122 %`).
- Rule 5 (subject, new): a child's subject may be the parent's subject, a member or subset of the parent's `{…}` set, or the parent's first `vs` comparator.

## 6. Verbs, by use
v1.1 list plus novel: the paper claims to be first; `vs` names what came before.
