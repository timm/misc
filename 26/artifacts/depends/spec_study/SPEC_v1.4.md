# Claim lineage DSL — specification v1.4 (proposed, not yet in the checker)

v1.3 plus the changes from the 10-paper formal-methods study (icse26_formal/*.fail.json). Checker repair made during the round: `q100` percentile rejected (v1.3 checker accepted two digits only); fixed in dsl_v13.js, not a spec change.

## Statements
```ebnf
subject    += "{" member ws ( "∪" | "∩" ) ws member { ... } "}"   (* what either / both achieve *)
            | ( "max" | "min" ) "{" member { "," ws member } "}" ;  (* best-of as a subject, not only as vs *)
member      = Name [ "[" config { "," config } "]" ] ;              (* set members may carry configs *)
arg        += mexpr                                               (* ratio(accuracy(X), accuracy(Y)), gap(...) *)
            | measure "(" word ")" ws relation ws number ;          (* threshold predicate: count(ncf) ≤ 9 *)
relation   += "not-" relation ;                                   (* negated trend or containment *)
value      += "O(" text ")" | "Θ(" text ")" | "Ω(" text ")"      (* asymptotic bound *)
            | "proved" ;                                          (* established by derivation; needs a locus *)
quantified += mexpr ws relation ws value [ unit ] ws "?" ;         (* relation asserted, not evidenced *)
```

## Glossary
- relation `⊇` (result-set containment; `not-⊇` for non-containment)
- artifact class `proof` (a mechanised or pen-and-paper proof: `artifact: proof theorem1 p10 l25-31`)
- stat items `over=` (number of fits summarised) and `agg=` (how a value aggregates a condition, `agg=ratio-of-means:llm`)
- locus tokens `alg1`, `def1`
- argument level words `all`, `any` (`k=all`: holds at every level)

## Refinement rules
- Rule 1: children of `recommend` and `validate` goals may use any measure family (they are evidence for a judgement).
- Rule 5: a child's subject may be a member of the parent's `max{}` / `min{}` comparator or subject.
- Loosening: `coded: n=?`.
