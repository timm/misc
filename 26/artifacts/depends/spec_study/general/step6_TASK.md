# Step 6 (Aristotle: cause, enthymeme, maxim) — write general laws from grouped claims

Input: one JSON file of "stems". A stem groups conclusions from several ICSE 2026 papers that share: approach (learning-based, dynamic-testing, analysis-and-verification, none = no system, human-and-practice), subject role (proposed tool, baseline, subject-model, none), and measure family (effectiveness, quality, cost, scale, correctness, robustness, generality, usability, prevalence, association, agreement, perception, fairness, design, validity). Each stem lists its instances: the original claim in the claim-lineage DSL (`raw`), its locus in the paper, its normalized direction (better, worse, more, less, assoc, null, parity, bounded, asserted), technique class, canonical measure, object class, and any because:/unless:/assume: lines the paper gave. Instance ids are `<area>/<paper-slug>:<line>`.

Steps 1-5 (already done): bare measurements were demoted to evidence; numbers dropped; systems and measures mapped to classes and families; directions normalized to better/worse; only stems supported by >= 3 papers kept.

## Your job: step 6
For each stem, write the smallest set of general LAWS (usually 1-3 per stem, 0 if the stem is only trite) that the instances jointly support. A law is an enthymeme:

  When C, [approach/technique class] [does something to] [measure family / measure] because M, unless R.

Rules:
1. **Induction.** Every law cites >= 2 independent papers among its instances (different slugs). Prefer laws that span >= 2 areas.
2. **Cause.** M comes from the instances' because: lines when present; mark `mechanism_source: paper` then. If you infer M from the claims and glosses, mark `mechanism_source: reader`. If no mechanism is supportable, write `M: none stated` and the law cannot be marked `interesting`.
3. **Contraries.** When the same stem has both better and worse (or more and less) instances, do not write two opposite laws. Find the condition that separates them and write one law with that condition in C or R. The `worse` instances are the rebuttal evidence.
4. **Honesty.** `stated_by_papers`: yes (some paper says the general form in words), implied (instances support it but no paper generalizes), reader (your synthesis beyond both). Never upgrade.
5. **Triteness filter.** Mark `interesting: false` for laws that only say "the proposed tool beats its baselines on its own metric", "this study observed a prevalence", or restate a design choice. Keep them in the file, but put them last. `interesting: true` needs at least one of: a condition that changes the direction, a mechanism, a denied default belief, or a cross-area pattern.
6. **DSL form.** Give each law in the claim-lineage DSL as a system-free goal plus mechanism lines, for example:
```
improve(effectiveness(proofs, approach=learning-based, decomposition=on))
  because: size(goal, subproofs) decreasing-in decomposition → effectiveness(proofs) increasing-in decomposition
  unless: effectiveness(proofs) = low | hard-theorems
```

Output: write JSON to the output path given, as a list of
{"law_id":"<approach>-<n>", "stem":"...", "law":"<one sentence enthymeme>", "C":"...", "technique_scope":["..."], "effect":"...", "M":"...", "mechanism_source":"paper|reader|none", "R":"...", "papers":["slug",...], "areas":["..."], "instances":["id",...], "counter_instances":["id",...], "stated_by_papers":"yes|implied|reader", "interesting":true|false, "why_interesting":"...", "dsl":"..."}
Reply with only: number of laws, number interesting, and the interesting laws' one-sentence text.
