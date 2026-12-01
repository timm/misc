# Claim lineage DSL v1.4 — examples

Real claims from the ten ICSE 2026 formal-methods papers that v1.3 could not express, rewritten in the proposed v1.4 forms (`SPEC_v1.4.md`, `SPEC.md` §14).

**Status.** None of these lines has been run through a checker: no v1.4 checker exists yet. They were written by hand against the v1.4 proposal. Each section shows the v1.3 line the paper's reader wrote (and why it failed), then the v1.4 line.

Paper sources, all under `spec_study/icse26_formal/`: Cobblestone, ProofCoop, CrossGuard (Enforcing Control Flow Integrity on DeFi Smart Contracts), Can SAT Solvers Keep Up, LoopSCC, ARTEMIS (Automating Requirements Formalization), HarnessLLM, Do Unit Proofs Work, HoarePrompt.

---

## 1. Union and intersection of subjects

**Paper:** Cobblestone. **v1.4 form:** `{A ∪ B}`, `{A ∩ B}`, with configured members.

Claim: all three Cobblestone versions together prove 58% of CoqGym100.

v1.3 (fails: `Name[c1,c2,c3]` reads as one combined configuration, not a union of runs):
```
success-rate(theorem, coq, oracle, pop=CoqGym100, Cobblestone[default,perfprems,perfdecomp]) = 58% vs Cobblestone
```
v1.4:
```
success-rate(theorem, coq, oracle, pop=CoqGym100, {Cobblestone ∪ Cobblestone[perfprems] ∪ Cobblestone[perfdecomp]}) = 58% vs Cobblestone @ fig13 p10 l8 c1
```

Claim: Cobblestone and PALM both prove the same 126 theorems.

v1.3 (fails: `{A, B}` cannot say "both" rather than "either"):
```
count(theorem, coq, proven-both, pop=All400, {Cobblestone, PALM}) = 126
```
v1.4:
```
count(theorem, coq, pop=All400, {Cobblestone ∩ PALM}) = 126 @ p8 l60-61 c1
```

---

## 2. Set containment and its negation

**Paper:** ProofCoop. **v1.4 form:** relation `⊇`, negated as `not-⊇`; evidence class `proof`.

Claim: in theory, union tactic prediction subsumes every single model's proofs; in practice it does not subsume the Diva combination.

v1.3 (fails: no containment relation, so the reader invented a measure with word values):
```
subsumption(proof-synthesis, coq, collaboration, proofs, single-model, ProofCoop[union]) = theoretical
! subsumption(proof-synthesis, coq, collaboration, proofs, diva, ProofCoop[union]) = partial vs Diva
```
v1.4:
```
proofs(coq, ProofCoop[union]) ⊇ proofs(coq, Proverbot9001) @ §3.1.1 p1330 l55-63 c2
  artifact: proof §3.1.1 p1330 l55-63
! proofs(coq, ProofCoop[union]) not-⊇ proofs(coq, Diva) @ §4.3 p1334 l41-49 c2
```

---

## 3. Best-of as the subject

**Paper:** ProofCoop. **v1.4 form:** `max{...}` in subject position (v1.3 allowed it only after `vs`).

Claim: the best individual model proves only 2,604 test theorems.

v1.3 (fails: the paper never names which model is best, so a named subject is a guess):
```
theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, Proverbot9001[best]) = 2604 theorems
```
v1.4:
```
theorems(proof-synthesis, coq, pop=CoqGymTest, max{Proverbot9001[per-project]}) = 2604 @ p1327 l26-27 c1 fig5 p1334
```
*Reader's interpretation:* the members are written as one Proverbot9001 per training project; the paper does not list them.

---

## 4. A threshold inside a count

**Paper:** CrossGuard. **v1.4 form:** argument `measure(word) relation number`.

Claim: 27 of 37 protocols have at most 9 non-trivial control flows.

v1.3 (fails: the threshold is smuggled into an opaque word):
```
share(protocols, control-flows, non-trivial, benign, pop=Protocols, n=37, ncf=at-most-9) = 27/37
```
v1.4:
```
share(protocols, benign, pop=Protocols, count(ncf) ≤ 9) = 27/37 @ p9 l49-52 c1
```

Claim: 28 protocols have gas overhead below 5%.
```
share(protocols, pop=Protocols, overhead(gas) < 5, CrossGuard) = 28/37 @ p10 l60-61 c2
```

---

## 5. A negated trend

**Paper:** Can SAT Solvers Keep Up. **v1.4 form:** `not-` before a relation.

Claim: more recent SAT solvers are not necessarily faster on Linux.

v1.3 (fails: `depends-on` loses the point, which is the denial of a monotone trend):
```
runtime(sat, linux, pop=Winners) depends-on solver-recency
```
v1.4:
```
runtime(sat, linux, pop=Winners) not-decreasing-in solver-year @ p9 c1 l76-78
```

---

## 6. Complexity bounds and proved results

**Papers:** LoopSCC, ARTEMIS. **v1.4 forms:** values `O(...)`, `Θ(...)`, `Ω(...)`; value `proved`; evidence class `proof`.

Claim: time for a high-order loop summary is O(T).

v1.3 (fails: `∝` asserts proportionality, which is stronger than an upper bound):
```
complexity(summary, scc, scc-order=high, time) ∝ values-in-interval
```
v1.4:
```
time(summary, scc, scc-order=high, LoopSCC) = O(T) @ §4.3.2 p11 l45-47
  artifact: proof §4.3.2 p10 l22-42
```

Claim: worst-case traces a user inspects fall from O(n) to O(log n).
```
effort(validation, traces, worst-case, ARTEMIS) = O(log n) vs LTLTalk @ §3.3 p5 l36-41
```

Claim: proxy generation always terminates.

v1.3 (fails: `shown` means evidenced by an example, not by a proof):
```
correctness(proxy-generation, terminates, ARTEMIS) = shown
```
v1.4:
```
correctness(proxy-generation, terminates, ARTEMIS) = proved @ §5.2 p7 l76-81
  artifact: proof §5.2 p7 l76-81
```

---

## 7. A relationship asserted but never measured

**Papers:** CrossGuard, HarnessLLM. **v1.4 form:** trailing `?` after a relation.

Claim: with more protected contracts identified, CrossGuard will only block more hacks (argued from the definition, never measured).

v1.3 (fails: written exactly like a measured trend):
```
attacks(blocked, hacks, CrossGuard) increasing-in protected-contracts
```
v1.4:
```
attacks(blocked, hacks, CrossGuard) increasing-in protected-contracts ? @ §7 p11 l10-17 c2
```

Claim: missing macro-generated functions has minimal impact on precision.
```
precision(scenarios, HarnessLLM[gpt41]) independent-of macro-generated-functions ? @ p10 l16-24 c2
```

---

## 8. A measure expression as an argument

**Papers:** Do Unit Proofs Work, ARTEMIS. **v1.4 form:** `mexpr` allowed as an argument.

Claim: unit proofs are about one tenth the size of the unit they verify.

v1.3 (fails: the 0.1 ratio between two measures cannot be written):
```
size(unit, loc, per=function-loc, pop=Proofs, Systematic) ≈ 0.1 ×
```
v1.4:
```
ratio(size(proof, loc), size(unit, loc), Systematic) ≈ 0.1 @ §5.2.1 p7 l62-64
```
*Reader's interpretation:* the proof-size measure is added to name the numerator.

Claim: ARTEMIS's accuracy lead over the best baseline grows with requirement complexity.

v1.3 (fails: the trend is on the gap, not on accuracy itself):
```
accuracy(translation, k=10, ARTEMIS[gemini]) increasing-in complexity vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT}
```
v1.4:
```
gap(accuracy(translation, k=10), ARTEMIS) increasing-in complexity vs max{DirectTL, Nl2spec, SynthTL} @ p10 l14-16
```
*Reader's interpretation:* three of the paper's eight baselines are listed for brevity.

---

## 9. New glossary items

**Papers:** HoarePrompt, CrossGuard. **v1.4 items:** argument level `all`, stat item `agg=`, locus token `alg1`.

Claim: no matter the choice of k, HoarePrompt beats the baselines by at least 23.7%.
```
mcc(correctness-classification, pilot, k=all, llm=llama70b, HoarePrompt) ≥ +23.7% vs max{Vanilla, ZeroShotCoT, Tester} @ p7 l58-59 c2
```

Claim: HoarePrompt improves MCC by 61% on average across four LLMs (a ratio of four-LLM means).
```
mcc(correctness-classification, cococlanel, pop=Pairs, HoarePrompt) = +61% vs ZeroShotCoT @ abstract p1 l40-43 c1
  stat: agg=ratio-of-means:llm n=645
```

Claim: the guard contract enforces the policies of Algorithm 1.
```
technique(cfi, smart-contracts, whitelisting, CrossGuard) ? @ §5.4 p5 alg1
```

---

## Summary of v1.4 constructs used

| construct | kind | example section |
|---|---|---|
| `{A ∪ B}`, `{A ∩ B}`, configured members | syntax | 1 |
| `⊇`, `not-⊇` | relation | 2 |
| `artifact: proof` | evidence class | 2, 6 |
| `max{...}` as subject | syntax | 3 |
| `measure(word) relation number` argument | syntax | 4 |
| `not-` relation | syntax | 5 |
| `O(...)`, `Θ(...)`, `Ω(...)` | value | 6 |
| `proved` | value | 6 |
| trailing `?` on a relation | syntax | 7 |
| `mexpr` as argument | syntax | 8 |
| `k=all`, `any` | glossary | 9 |
| `stat: agg=`, `over=` | glossary | 9 |
| `alg1`, `def1` loci | glossary | 9 |
