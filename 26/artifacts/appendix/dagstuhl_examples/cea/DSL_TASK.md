# Task: rebuild claims under DISCIPLINE.md for ONE paper, both sources, and compute coverage

Inputs (paths given in your task): DISCIPLINE.md (rules), the paper PDF, claim1 = claim-maps/<paper>.json (authors' artifact-appendix claims, with experiments and evidence ids), bob = cea/<paper>.json (paper-body reader claims). Read the PDF with `pdftotext -layout FILE -` and use `-f N -l N` per page to get line numbers. Run nothing else.

Produce three files in the output dir:

1. `registry.json`
{"paper_id":"<example_id>","treatments":[{"name":"<exact paper spelling>","kind":"system|variant|baseline|workload|tool|hardware","aliases":[...],"defined_at":"p<page> l<line>","note":""}],
 "measures":[{"name":"latency|throughput|overhead|slowdown|size|safety|count|time-to-port|...","units":["µs","ms","cycles","req/s","MB/s","×","%"],"note":"e.g. requests per second -> throughput [req/s]"}],
 "evidence":[{"id":"F13","label":"Figure 13","page":653}]}
Every noun used in any atom must be in treatments or measures. Names unique.

2. `claims_dsl.md` — one block per claim, BOTH sources, in this exact form:
```
claim1:<paper_id>:C7   scope=product   cea=<level from bob's read if same claim, else "n/a">
  quote: "<verbatim, [...] for omissions>"   ⊢ appendix p661 l12
  atoms:
    throughput(vs(virtine-http, native)) > -20% ⊢ F13 @ p653
bob:<paper_id>:C7   scope=product   cea=3
  quote: "..."   ⊢ p653 l56
  atoms:
    throughput(vs(virtine+snap-http, native)) = -12% | snapshots=on ⊢ F13 @ p653
```
Rules: one atom per relation; vs() variadic, treatment first; registry names only; canonical measure+unit; conditions after |; qualitative values in quotes and tagged `[vague]`; every atom has ⊢ locus with page. Add `scope` (product/method/law) and, for bob claims, the CEA level from cea/<paper>.json. Where a source's claim decomposes into several atoms, list them all joined by ∧ (one per line).

3. `coverage.json`
{"paper_id":"...","pairs":[{"claim1":"C7","bob":"C7","relation":"≡|⊨|⊭|silent","direction":"bob⊨claim1|claim1⊨bob|-","reason":"<one sentence naming the atoms>"}],
 "claim1_only":["C..."],"bob_only":["C..."],
 "vague_atoms":[{"source":"claim1","claim":"C1","atom":"overhead(vs(SafePM,PMDK)) = \"reasonable\""}],
 "summary":{"claim1_n":N,"bob_n":M,"equiv":a,"entails":b,"conflict":c,"silent_claim1":d,"silent_bob":e},
 "notes":"one line on what the appendix says that the body does not, and vice versa"}
Coverage relation (from DISCIPLINE.md §6): ≡ same atoms; ⊨ one side's atoms entail the other's (tighter value, extra conditions); ⊭ values conflict or a condition is dropped; silent = no atom on that measure/subject pair. A claim1 claim may map to several bob claims and vice versa; list every pair.

Reply with only the coverage summary object and the vague_atoms count.
