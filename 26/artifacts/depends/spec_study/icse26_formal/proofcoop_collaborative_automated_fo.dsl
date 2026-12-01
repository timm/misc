paper: proofcoop_collaborative_automated_fo
title: ProofCoop: Collaborative Automated Formal Verification
venue: ICSE 2026
paper-version: ACM DL camera-ready, printed pages 1327-1340 (PDF pages 1-14); two-column, c1/c2 = column
system: ProofCoop
name: system ProofCoop — proof-search-step-level collaboration of several Proverbot9001-style RNN tactic predictors inside one Coq proof search; six approaches
name: config union — union tactic prediction: round-robin union of every model's predicted tactics at each search node (the "ProofCoop" column of Fig 6)
name: config bidding — certainty bidding: tactics ordered by un-normalised confidence across all models
name: config voting — iterative ranked voting among models, ties broken by confidence
name: config stack — stack predictor: fine-tuned ModernBERT meta-model (22 layers, 149M parameters) ranks all models' predictions, top 10
name: config sharing — subgoal proof sharing: global cache of proven subgoals, two round-robin sets of full single-model searches
name: config local — local subgoal proofs ("cheap exploration"): depth-limited local search by every model at each newly opened subgoal
name: config all6 — Diva combination of all six ProofCoop approaches
name: config no-union — all6 without union tactic prediction
name: config no-local — all6 without local subgoal proofs
name: config no-sharing — all6 without subgoal proof sharing
name: config top3 — only the three best-performing component models
name: config geocoq-drc — the two weakest component models (trained on GeoCoq and distributed-reference-counting)
name: config vst-coq — two strong component models (trained on VST and Coq)
name: config eleven — the five component models plus six models trained on all of CoqGym (nullified weights; term lengths 15, 30, 45)
name: config automation — adds a dummy model emitting six automation tactics (easy, congruence, lia, eauto, firstorder, vm_compute) with a 1 s timeout
name: config models2 — combinations of two component models (averaged over all pairs)
name: config best — whichever single component model proves the most theorems
name: config compcert — Proverbot9001 trained on the CompCert project (likewise geocoq, vst, coq, drc = distributed-reference-counting)
name: baseline Diva — theorem-level combination of independent single-model searches [17]; the state of the art
name: baseline Gpass — Diva-style combination over training checkpoints [7]
name: baseline Proverbot9001 — RNN tactic-prediction depth-first proof search [66]; the component models
name: baseline Tok — TacTok variant [18]
name: baseline Tac — TacTok variant [18]
name: baseline ASTactic — CoqGym's tactic predictor [89]
name: baseline Passport — identifier-aware proof synthesis [67]
name: baseline CoqHammer — hammer automation for Coq, combined with ProofCoop's union approach
name: term ModelA — hypothetical model good at induction and simplification, poor at using context (§2.4)
name: term ModelB — hypothetical model good at using context, poor at induction (§2.4)
name: term coqgym-test — the 11,911-theorem CoqGym test set (26 projects)
name: term test500 — "500-test", a uniformly random 500-theorem subset of coqgym-test
name: term steps — average number of search steps per synthesised proof, the paper's efficiency proxy
name: term component-accuracy — how many theorems the component models prove individually
pop: CoqGym — theorems of 124 open-source Coq projects n=68501 sampling=benchmark
pop: CoqGymTest — theorems of the 26 held-out CoqGym projects n=11911 sampling=project-split
pop: Test500 — uniformly random representative subset of CoqGymTest n=500 sampling=random
pop: TrainTop5 — theorems of the 5 largest CoqGym training projects, used to train the component models n=29685 sampling=largest
family: collaboration — collaboration, approaches, proofs, subsumption, tradeoff, dominance, completeness
family: effectiveness — theorems, share, improvement
family: efficiency — steps, nodes, latency, size, scalability, overhead, time
family: contribution — contribution, theorems, subsumption
family: diversity — diversity, theorems, subsumption
family: improvement — improvement, theorems
family: baseline — baseline, theorems, time
family: generality — generality, applicability
family: integrity — integrity, leakage, gpu, api, availability
family: effort — effort
family: failures — failures, crashes

novel(collaboration(proof-synthesis, coq, models)) vs [7, 17]
  collaboration(proof-synthesis, coq, models, search-step, ProofCoop) = first vs Diva, Gpass @ abstract p1327 l20-21 c1 p1327 l42-44 c2 p1327 l48-56 c2 p1337 l53-56 c2 -- "for the first time demonstrating collaborative cooperation between models"; prior work combines models only at the whole-proof level
    because: search(combination, independent) = per-model @ §2.3 p1329 l36-43 c1 → proof(independent, complete) = absent @ p1329 l44-49 c1 → collaboration(proof-synthesis, coq, models) = needed

propose(collaboration(proof-synthesis, coq))
  approaches(proof-synthesis, coq, collaboration, ProofCoop) = 6 @ abstract p1327 l33-37 c1 p1328 l4-19 c1 p1328 l5-8 c2 §3 p1330 l58-66 c1 -- union, bidding, voting, stacking, subgoal sharing, local subgoal proofs; contribution 1 is their "conceptualization"
  proofs(proof-synthesis, coq, power-power, {ModelA, ModelB}) = shown @ §2.4 p1329 l65-79 c1 p1329 l6-79 c2 p1330 l29-53 c1 -- worked example: alternating induction/simplification and context rewrites reach Qed
    proofs(proof-synthesis, coq, power-power, ModelA) = none @ p1330 l47-49 c1
    proofs(proof-synthesis, coq, power-power, ModelB) = none @ p1330 l47-49 c1
  subsumption(proof-synthesis, coq, collaboration, proofs, single-model, ProofCoop[union]) = theoretical @ §3.1.1 p1330 l55-63 c2 -- "a proof found by any one of the models in its own search will be made up of tactics that the combined approach will also try" -- SPECFAIL:OTHER
    because: tactics(union, per-node) = all-models @ p1330 l38-55 c2 → paths(single-model) = included → subsumption(proof-synthesis, coq, collaboration, proofs) = theoretical
    unless: size(search-tree, pruned) = feasibility-limited @ §3.1.1 p1331 l35-48 c1 p1334 l41-46 c2
  ! subsumption(proof-synthesis, coq, collaboration, proofs, diva, ProofCoop[union]) = partial vs Diva @ §4.3 p1334 l41-49 c2 -- "ProofCoop does not in fact prove all of the theorems in that combination ... can be complimentary"; how many are missed is not given -- SPECFAIL:OTHER
  completeness(proof-synthesis, coq, consolidation, ProofCoop[union]) ? @ §3.1.1 p1331 l38-48 c1 -- duplicate tactics disallowed; tactic sets replaced by subsuming tactics "so as not to prune any valid search paths"
  tradeoff(proof-synthesis, coq, collaboration, voting, ProofCoop[voting]) ? @ §3.1.3 p1332 l30-33 c1 -- prevents one confident model dominating, but may try tactics many models voted for with low confidence
    unless: accuracy(models, majority) = low @ §3.1.4 p1332 l35-41 c1 -- a very certain wrong model sways bidding and bolsters wrong votes
  dominance(proof-synthesis, coq, collaboration, stacking, ProofCoop[stack]) ? @ §3.1.4 p1332 l41-52 c1 -- meta-model learns which component model suits the current proof state
    assume: similarity(goals, semantic) = recognisable-by-llm @ p1332 l47-51 c1
    artifact: cite [30] = LLMs excel at recognising semantically similar goals and proof contexts
  collaboration(proof-synthesis, coq, subgoals, sharing, ProofCoop[sharing]) ? @ §3.2.1 p1332 l19-28 c2 -- a subgoal proven in model A's failed search completes model B's search
    because: cache(subgoal-proofs, global) = shared @ p1332 l21-24 c2 → power(model, subgoals) = increased @ p1332 l25-28 c2 → collaboration(proof-synthesis, coq, subgoals) = effective
    assume: proofs(subgoal, models) = complementary @ §4.4 p1335 l32-35 c1 -- some model must prove a subgoal another is stuck on, but not the preceding subgoal
  collaboration(proof-synthesis, coq, subgoals, local, ProofCoop[local]) ? @ §3.2.2 p1332 l42-61 c2 -- "less robust but more efficient"; no global cache, no rerun searches

improve(effectiveness(proof-synthesis, coq))
  increase(theorems(proof-synthesis, coq, coqgym-test))
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[union]) = +19.8 % vs Diva @ abstract p1327 l27-33 c1 p1328 l4-7 c1 p1328 l44-47 c1 §4.3 p1334 l27-33 c2 p1333 l51-53 c2 -- 3,937 vs 3,287; "19.8% more likely to prove a theorem"; "collaboration significantly increases synthesis success" with no significance test
      theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[union]) = 3937 theorems @ abstract p1327 l27-29 c1 fig5 p1334 l13 c2
        share(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[union]) = 33.0 % @ abstract p1327 l28 c1 p1334 l27-31 c2
      theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, Diva) = 3287 theorems @ abstract p1327 l23-26 c1 p1328 l42-44 c1 fig5 p1334 l10 c2 p1334 l66-70 c1 -- Diva combination of the five component models
        ! share(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, Diva) = 27.5 % @ abstract p1327 l25 c1 p1334 l31 c2 -- §4.2 p1334 l68-70 c1 gives 27.6 %, which is what 3,287/11,911 gives
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[union]) = +51.2 % vs max{Proverbot9001[compcert], Proverbot9001[geocoq], Proverbot9001[vst], Proverbot9001[coq], Proverbot9001[drc]} @ p1328 l4-7 c1 p1328 l44-47 c1 -- 3,937 vs 2,604
      theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, Proverbot9001[best]) = 2604 theorems @ abstract p1327 l26-27 c1 fig5 p1334 l8 c2 p1334 l33-35 c2 -- "the best individual model"; which of the five it is on the full test set is never said -- SPECFAIL:NO-SUBJECT
        share(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, Proverbot9001[best]) = 21.8 % @ abstract p1327 l27 c1 p1334 l35 c2
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[union]) = 3937 vs max{ProofCoop[local], ProofCoop[sharing], ProofCoop[stack], ProofCoop[voting], ProofCoop[bidding]} @ fig5 p1334 l13-18 c2 p1333 l51-53 c2 p1335 l17-19 c1 -- "provides an upper bound to the capabilities of model collaboration"; next best local 3,451
    ! theorems(proof-synthesis, coq, test500, pop=Test500, ProofCoop[union,sharing]) = +24.7 % vs ProofCoop[union] @ fig7 p1336 l8 c1 p1336 l44-50 c1 -- 187 vs 150.0 (Fig 6): a combination beats the claimed upper bound, as does the all6 Diva combination (4,091 > 3,937, fig8)
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, {ProofCoop, CoqHammer}) = 36.0 % @ abstract p1327 l37-38 c1 p1334 l35-39 c2 -- union approach together with CoqHammer
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[union]) = +18.3 % vs Diva[automation] @ §4.4 p1335 l60-61 c1 p1335 l17-18 c2 -- 3,937 vs 3,327: Diva plus a model using only ProofCoop's automated tactics
      theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, Diva[automation]) = 3327 theorems @ fig5 p1334 l12 c2 p1335 l17-18 c2
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, {Diva, ProofCoop}) = 4091 theorems vs Diva[eleven] @ §4.3 p1334 l49-77 c2 -- Diva of the original 5 models plus ProofCoop (34.3 %) vs a Diva of 11 models 3,586 (30.1 %); "training fewer models and using them collaboratively is more effective than training more models"
      theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, Diva[eleven]) = 3586 theorems @ p1334 l67-71 c2 -- the six added models averaged 2,411 theorems each; "simply adding models to Diva is not always an effective way"
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, Proverbot9001) = 2408 theorems @ p1328 l38-42 c1 -- best prior non-collaborative single tool; Tok 1,168, Tac 1,188, ASTactic 1,324, Passport 1,517
      ! share(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, Proverbot9001) = 19.8 % @ p1328 l41-42 c1 -- 2,408/11,911 = 20.2 %; all five prior-tool percentages (9.6, 9.8, 10.9, 12.5, 19.8) fit a ~12,160-theorem denominator, not the stated 11,911
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[local]) = +5.0 % vs Diva @ §4.4 p1335 l17-19 c1 p1335 l29-31 c1 p1333 l54-55 c2 -- 3,451 vs 3,287; "more efficient subgoal sharing approaches still prove more theorems than a Diva combination"
      theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[local]) = 3451 theorems @ fig5 p1334 l15 c2
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[sharing]) = +1.2 % vs Diva @ p1335 l31-32 c1 -- 3,328 vs 3,287
      theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[sharing]) = 3328 theorems @ fig5 p1334 l14 c2
      ~ unless: rounds(search, sharing) = 2 @ p1335 l36-39 c1 -- "It may also be that two searches per model ... is not enough"
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[stack]) ? vs Diva @ p1328 l31-34 c1 p1333 l58-60 c2 -- intro: stack prediction "can synthesize more proofs than the union of those synthesized by all component models"; findings: "proves more theorems than a Diva combination within the same search space"
      ! theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[stack]) = 2670 theorems vs Diva @ fig5 p1334 l18 c2 p1335 l43-47 c1 -- below Diva's 3,287; §4.4 says "The other collaboration strategies did not prove more theorems than Diva"
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[stack]) = +2.5 % vs max{Proverbot9001[compcert], Proverbot9001[geocoq], Proverbot9001[vst], Proverbot9001[coq], Proverbot9001[drc]} @ p1335 l44-48 c1 -- 2,670 vs 2,604
      share(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[stack]) = 22.4 % @ p1335 l47 c1
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[voting]) = 2633 theorems vs max{Proverbot9001[compcert], Proverbot9001[geocoq], Proverbot9001[vst], Proverbot9001[coq], Proverbot9001[drc]} @ fig5 p1334 l17 c2 p1335 l48-50 c1 p1328 l33-35 c1 p1333 l56-58 c2 p1338 l29-33 c1 -- best individual 2,604; "outperform the best individual models, when controlling for running time"
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[bidding]) = 2627 theorems vs max{Proverbot9001[compcert], Proverbot9001[geocoq], Proverbot9001[vst], Proverbot9001[coq], Proverbot9001[drc]} @ fig5 p1334 l16 c2 p1335 l48-50 c1 -- best individual 2,604
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[voting,top3]) = +2.9 % vs max{Proverbot9001[compcert], Proverbot9001[geocoq], Proverbot9001[vst], Proverbot9001[coq], Proverbot9001[drc]} @ p1335 l55-59 c1 -- 2,679 theorems
      because: certainty(prediction, bad-model) = high @ p1335 l52-55 c1 → tactics(poor, tried) increasing-in bad-models → theorems(proof-synthesis, coq, coqgym-test) decreasing-in bad-models
    theorems(proof-synthesis, coq, coqgym-test, pop=CoqGymTest, ProofCoop[bidding,top3]) = +2.8 % vs max{Proverbot9001[compcert], Proverbot9001[geocoq], Proverbot9001[vst], Proverbot9001[coq], Proverbot9001[drc]} @ p1335 l55-59 c1 -- 2,676 theorems

improve(efficiency(proof-synthesis, coq))
  steps(proof-synthesis, coq, search, per-proof) ? @ §4.3 p1334 l93-97 c2
    defines: "We use average number of search steps as a proxy for efficiency."
    because: calls(prover, per-step) = 1 @ p1334 l94-95 c2 → runtime(search) ∝ steps → steps(proof-synthesis, coq, search) = efficiency-proxy
    assume: runtime(wall-clock, cluster) = unreliable @ p1334 l95-96 c2 -- cluster load, node assignment and parallel runs
    artifact: cite [68] = search steps is the typical efficiency measure in this domain
  reduce(steps(proof-synthesis, coq, test500))
    steps(proof-synthesis, coq, test500, per-proof, pop=Test500, ProofCoop[voting]) = -20.5 % vs max{Proverbot9001[compcert], Proverbot9001[geocoq], Proverbot9001[vst], Proverbot9001[coq], Proverbot9001[drc]} @ p1335 l49-52 c1 p1328 l33-35 c1 p1333 l56-58 c2 -- 184.0 vs 231.4 steps; "the same efficiency as any individual search"
      steps(proof-synthesis, coq, test500, per-proof, pop=Test500, ProofCoop[voting]) = 184.0 steps @ fig5 p1334 l17 c2
    steps(proof-synthesis, coq, test500, per-proof, pop=Test500, ProofCoop[bidding]) = -12.9 % vs max{Proverbot9001[compcert], Proverbot9001[geocoq], Proverbot9001[vst], Proverbot9001[coq], Proverbot9001[drc]} @ p1335 l49-52 c1 -- 201.6 vs 231.4
      steps(proof-synthesis, coq, test500, per-proof, pop=Test500, ProofCoop[bidding]) = 201.6 steps @ fig5 p1334 l16 c2
    steps(proof-synthesis, coq, test500, per-proof, pop=Test500, ProofCoop[local]) = -13.3 % vs Diva @ p1335 l28-31 c1 -- 265.2 vs 306.0, while proving 5.0 % more
      steps(proof-synthesis, coq, test500, per-proof, pop=Test500, ProofCoop[local]) = 265.2 steps @ fig5 p1334 l15 c2
      steps(proof-synthesis, coq, test500, per-proof, pop=Test500, Diva) = 306.0 steps @ fig5 p1334 l10 c2
    steps(proof-synthesis, coq, test500, per-proof, pop=Test500, ProofCoop[stack]) = 229.5 steps vs max{Proverbot9001[compcert], Proverbot9001[geocoq], Proverbot9001[vst], Proverbot9001[coq], Proverbot9001[drc]} @ fig5 p1334 l18 c2 -- best individual 231.4
    ! steps(proof-synthesis, coq, test500, per-proof, pop=Test500, ProofCoop[union]) = 2.3 × vs Diva @ p1335 l19-21 c1 -- 709.0 vs 306.0 steps; "the least efficient"
      steps(proof-synthesis, coq, test500, per-proof, pop=Test500, ProofCoop[union]) = 709.0 steps @ fig5 p1334 l13 c2
  overhead(proof-synthesis, coq, processing, ProofCoop[stack]) ? @ p1333 l58-60 c2 -- "requires additional processing overhead"; never measured
  latency(proof-synthesis, coq, tactic, mean, ProofCoop[automation]) = 0.04 s @ §3.1.1 p1331 l65-67 c1 p1331 l35-36 c2 -- small-scale exploratory study behind the 1 s automation-tactic timeout
    share(proof-synthesis, coq, tactic, mean, covered, timeout=1s, ProofCoop[automation]) = most @ p1331 l65-67 c1 -- "1 second was both effective enough to cover most tactics"
  size(proof-synthesis, coq, search-tree, ProofCoop[automation]) ? @ §3.1.1 p1331 l58-61 c1 p1331 l35-50 c2 -- "we aim to reduce the width and depth of a search"; not measured on its own
    because: tactics(automation, tried-first) = offloaded @ p1331 l38-43 c2 → predictions(models, specific) = earlier @ p1331 l40-43 c2 → size(proof-synthesis, coq, search-tree) = reduced

explain(efficiency(proof-synthesis, coq))
  nodes(proof-synthesis, coq, search-tree, depth=10, width=5, models) increasing-in models @ §3.1.1 p1330 l66-73 c2
    nodes(proof-synthesis, coq, search-tree, depth=10, width=5, models=1) = 12.2M nodes @ p1330 l69-72 c2 -- 1.22 × 10^7
    nodes(proof-synthesis, coq, search-tree, depth=10, width=5, models=5) = 99300000M nodes @ p1330 l72 c2 -- 9.93 × 10^13; the grammar has only K and M suffixes
    nodes(proof-synthesis, coq, search-tree, depth=10, width=5, models=5) = 8M × vs models=1 @ p1330 l72-73 c2 -- "an increase of 8 million times"
  scalability(proof-synthesis, coq, models, ProofCoop[union]) = limited @ §4.4 p1335 l21-27 c1
    because: trees(search, union) = single @ p1335 l21-24 c1 → parallelism(search) = none @ p1335 l25-26 c1 → scalability(proof-synthesis, coq, models) = limited
  time(proof-synthesis, coq, test500, dfs, width=20, Proverbot9001) > 1 week @ §4.5 p1335 l47-50 c2 -- widths 20 and 25 infeasible; §4.8 p1337 l46-50 c1: beyond width 15 search time limits feasibility even on 500 theorems

reduce(failures(proof-synthesis, coq, search))
  failures(proof-synthesis, coq, search, crash, ProofCoop[union]) ? @ §3.2.3 p1333 l44-68 c1 -- stack overflow and timeouts; caches of 3-tactic failing sub-paths and of failed paths; up to 5 × #models reruns; "reduces the chances that a search fails because of an error caused by a single model"
    because: cache(sub-paths, crashing) = kept @ p1333 l55-58 c1 → paths(crashing, reattempted) = none @ p1333 l58-62 c1 → failures(proof-synthesis, coq, search) = reduced
    unless: paths(failing) > attempts @ p1333 l66-67 c1

explain(effectiveness(proof-synthesis, coq, test500))
  theorems(proof-synthesis, coq, test500, pop=Test500, models, Diva) saturating-in models @ fig6 p1335 l4-14 §4.5 p1335 l25-28 c2 -- 98.8, 110.2, 116.8, 121.0 for 2-5 models; "the benefit of Diva combination itself decreases"; each value is the mean over all C(5,X) model combinations
    because: ability(models, usable-tactics) = ceiling @ p1335 l27-28 c2 → gain(added-model) decreasing-in models → theorems(proof-synthesis, coq, test500) saturating-in models
  improvement(proof-synthesis, coq, test500, pop=Test500, models, ProofCoop[stack]) decreasing-in models vs Diva @ fig6 p1335 l4-8 §4.5 p1335 l25-28 c2 -- "For certain approaches"; approaches unnamed; 85.7/98.8 … 97.0/121.0
  improvement(proof-synthesis, coq, test500, pop=Test500, models, ProofCoop[voting]) decreasing-in models vs Diva @ fig6 p1335 l4-8 -- 87.2/98.8 … 96.0/121.0
  improvement(proof-synthesis, coq, test500, pop=Test500, models, ProofCoop[bidding]) decreasing-in models vs Diva @ fig6 p1335 l4-8 -- 90.1/98.8 … 96.0/121.0
  improvement(proof-synthesis, coq, test500, pop=Test500, models, ProofCoop[sharing]) decreasing-in models vs Diva @ fig6 p1335 l4-8 -- +1.0, +0.3, -0.2, 0.0 theorems
  ! improvement(proof-synthesis, coq, test500, pop=Test500, models, ProofCoop[union]) ≈ 1.2 × vs Diva @ fig6 p1335 l4-8 -- 119.2/98.8, 127.9/110.2, 140.8/116.8, 150.0/121.0: no decrease for the union approach (1.21, 1.16, 1.21, 1.24)
  ~ improvement(proof-synthesis, coq, test500, pop=Test500, component-accuracy, ProofCoop[union]) decreasing-in component-accuracy vs Diva @ p1328 l47-50 c1 p1333 l61-62 c2 §4.5 p1335 l28-43 c2 -- "most beneficial in cases where component models themselves are not particularly accurate"; two model pairs
    theorems(proof-synthesis, coq, test500, pop=Test500, component-accuracy=low, ProofCoop[union,geocoq-drc]) = +30.4 % vs Diva[geocoq-drc] @ p1328 l49-50 c1 p1335 l31-35 c2 -- 90 vs 69; "up to 30.4%" / "over 30%"
      theorems(proof-synthesis, coq, test500, pop=Test500, component-accuracy=low, Diva[geocoq-drc]) = 69 theorems @ p1335 l31-34 c2 -- 13.8 %; individually GeoCoq 53, drc 42
      theorems(proof-synthesis, coq, test500, pop=Test500, component-accuracy=low, ProofCoop[union,geocoq-drc]) = 90 theorems vs Proverbot9001[coq], Proverbot9001[vst] @ p1335 l35-38 c2 p1338 l37-39 c1 -- "as successful as the top performing individual models, only less successful than" VST (97); Coq proved 89; "enables models with lower individual performance to be as effective as a high performance model"
    theorems(proof-synthesis, coq, test500, pop=Test500, component-accuracy=high, ProofCoop[union,vst-coq]) = +13 % vs Diva[vst-coq] @ p1335 l39-43 c2 -- 126 vs 111 (recomputes to 13.5 %); VST 97, Coq 89 individually
      theorems(proof-synthesis, coq, test500, pop=Test500, component-accuracy=high, Diva[vst-coq]) = 111 theorems @ p1335 l41-42 c2

validate(baseline(proof-synthesis, coq, test500))
  ~ baseline(proof-synthesis, coq, test500, resource-equivalence, Diva) ? vs Proverbot9001 @ §4.5 p1335 l44-55 c2 -- "the Diva combination is likely an effective benchmark against which to compare in spite of potential resource inequality"
    theorems(proof-synthesis, coq, test500, resource-equivalence, pop=Test500, width=10, Proverbot9001) = 96.6 theorems vs Diva[models2] @ p1335 l50-54 c2 -- below the average two-model Diva (98.8)
    unless: time(search, dfs, width=20) > 1 week @ p1335 l47-50 c2 -- the resource-equivalent widths 15-25 could not be run

explain(contribution(proof-synthesis, coq))
  contribution(proof-synthesis, coq, coqgym-test, ablation, pop=CoqGymTest, ProofCoop[all6]) depends-on approach @ §4.6 fig8 p1336 l4-15 c2 p1336 l34-37 c1 -- "the most impactful approach is union tactic prediction. Local subgoal proofs and subgoal sharing contribute a modest impact, while the preferential prediction methods contribute no visible impact"
    theorems(proof-synthesis, coq, coqgym-test, ablation, pop=CoqGymTest, ProofCoop[all6]) = 4091 theorems @ fig8 p1336 l5 c2
    theorems(proof-synthesis, coq, coqgym-test, ablation, pop=CoqGymTest, ProofCoop[all6,no-union]) = 3556 theorems vs ProofCoop[all6] @ fig8 p1336 l11 c2
    theorems(proof-synthesis, coq, coqgym-test, ablation, pop=CoqGymTest, ProofCoop[all6,no-local]) = 4066 theorems vs ProofCoop[all6] @ fig8 p1336 l10 c2
    theorems(proof-synthesis, coq, coqgym-test, ablation, pop=CoqGymTest, ProofCoop[all6,no-sharing]) = 4079 theorems vs ProofCoop[all6] @ fig8 p1336 l9 c2
    contribution(proof-synthesis, coq, coqgym-test, ablation, preferential, pop=CoqGymTest, ProofCoop[all6]) ∈ [0, 3] theorems @ fig8 p1336 l6-8 c2 p1336 l36-37 c1 -- without voting 4,091, bidding 4,090, stack 4,088
      ~ because: size(search-tree, union-and-subgoal) > size(search-tree, preferential) @ p1336 l37-40 c1 → paths(preferential) = subsumed → contribution(proof-synthesis, coq, ablation, preferential) = none
  contribution(proof-synthesis, coq, test500, algorithmic, pop=Test500, ProofCoop) depends-on approach @ §4.6 fig7 p1336 l4-15 c1 p1336 l26-29 c1
    theorems(proof-synthesis, coq, test500, algorithmic, pop=Test500, ProofCoop[union,sharing]) = +24.7 % vs ProofCoop[union] @ fig7 p1336 l8 c1 p1336 l44-50 c1 -- 187 vs 150; "with the same computational resources"
      ~ because: size(search-tree, union) = reduced-by-shared-subgoals @ p1336 l46-48 c1 → steps(search, union) = fewer → theorems(proof-synthesis, coq, test500, algorithmic) = increased
    theorems(proof-synthesis, coq, test500, algorithmic, pop=Test500, ProofCoop[union,local]) = -6.0 % vs ProofCoop[union] @ fig7 p1336 l12 c1 p1336 l50-54 c1 -- 141 vs 150
      ~ because: size(search-tree, union) increasing-in local-subtrees @ p1336 l50-53 c1 → errors(coq, proof-assistant) increasing-in size → theorems(proof-synthesis, coq, test500, algorithmic) = decreased
    subsumption(proof-synthesis, coq, test500, algorithmic, paths, sharing, pop=Test500, ProofCoop[union]) = theoretical @ p1336 l42-46 c1 -- "theoretically, union tactic prediction should subsume all search paths that subgoal sharing would contribute"; the 187 vs 150 result shows it does not in practice -- SPECFAIL:OTHER
    theorems(proof-synthesis, coq, test500, algorithmic, preferential, pop=Test500, ProofCoop) ∈ [122, 130] theorems @ fig7 p1336 l5-11 c1 -- sharing or local combined with voting, bidding or stack prediction

explain(diversity(proof-synthesis, coq))
  theorems(proof-synthesis, coq, pop=Test500, ProofCoop[union]) correlates-with theorems(proof-synthesis, coq, Diva) @ §4.7 p1336 l58-59 c1 p1336 l17-19 c2 -- "model combinations that are more effective in Diva combination also result in a more effective ProofCoop combination"; no coefficient
  diversity(proof-synthesis, coq, method=training-data, Proverbot9001) ? @ §4.2 p1334 l28-40 c1 p1336 l47-50 c2 -- "a particularly effective diversity metric"; also yields both strong and weak models
  ~ diversity(proof-synthesis, coq, method, Proverbot9001) depends-on architecture vs [17] @ p1336 l21-25 c2 -- Diva's authors found learning rate and number of previous tactics most effective
    artifact: cite [17] = learning rate and number of previous tactics were the most effective ways to create diversity
    diversity(proof-synthesis, coq, method=learning-rate, Proverbot9001) = none @ p1336 l25-30 c2 -- small-scale experiment: factor-10 changes from 0.05 failed to train on full CoqGym; small changes gave no diversity
  theorems(proof-synthesis, coq, coqgym-test, method=term-length, pop=CoqGymTest, Diva) = +13.3 % vs Proverbot9001[best] @ fig9 p1337 l4-6 c1 p1336 l41-43 c2 -- 2,879 vs 2,542; "the largest increase over the best individual model"
    theorems(proof-synthesis, coq, coqgym-test, method=term-length, pop=CoqGymTest, Proverbot9001) = 2427.3 theorems @ fig9 p1337 l6 c1 -- mean over the individual models varied on this metric
      stat: mean=2427.3
  theorems(proof-synthesis, coq, coqgym-test, method=null-weights, pop=CoqGymTest, Diva) = +13.4 % vs Proverbot9001[best] @ fig9 p1337 l8 c1 p1336 l41-43 c2 -- 2,792 vs 2,461
    theorems(proof-synthesis, coq, coqgym-test, method=null-weights, pop=CoqGymTest, Proverbot9001) = 2431.0 theorems @ fig9 p1337 l8 c1 -- mean over the individual models
      stat: mean=2431.0
  theorems(proof-synthesis, coq, coqgym-test, method=training-data, pop=CoqGymTest, Diva) = 2756 theorems vs Proverbot9001[best] @ fig9 p1337 l10 c1 -- best 2,494; this Diva figure differs from §4.2's 3,287 for the training-data models without explanation
    theorems(proof-synthesis, coq, coqgym-test, method=training-data, pop=CoqGymTest, Proverbot9001) = 1746.3 theorems @ fig9 p1337 l10 c1 -- mean over the individual models
      stat: mean=1746.3
  theorems(proof-synthesis, coq, coqgym-test, method=combination, pop=CoqGymTest, Diva) = 2287 theorems vs Proverbot9001[best] @ fig9 p1337 l12 c1 p1336 l38-40 c2 -- best 2,233; combining diversity metrics gave the weakest Diva
    theorems(proof-synthesis, coq, coqgym-test, method=combination, pop=CoqGymTest, Proverbot9001) = 1264.0 theorems @ fig9 p1337 l12 c1 -- mean over the individual models
      stat: mean=1264.0
  subsumption(proof-synthesis, coq, training-data, all-projects, Proverbot9001) = partial vs Proverbot9001[per-project] @ §5 p1337 l21-24 c2 -- "a model trained on all CoqGym training projects does not subsume models trained on individual projects, and when the individual projects' models collaborate, they perform even better"; no numbers -- SPECFAIL:OTHER

provide(generality(proof-synthesis))
  applicability(proof-synthesis, architecture, ProofCoop) independent-of architecture @ p1328 l54-55 c1 p1334 l96-97 c1 p1337 l37-40 c1 p1338 l4-7 c1 -- "independent of model architecture"; "just as applicable to LLM-based tactic prediction models"; only RNN models evaluated
    unless: feedback(search-tree, per-node) = absent @ p1338 l4-7 c1 -- needs search trees with tactic success feedback at every node
    artifact: cite [79] = transformer-based models such as LLMs prove more theorems than RNN-based models

provide(integrity(evaluation))
  leakage(evaluation, test, ProofCoop) = none @ p1328 l56-58 c1 p1337 l40-45 c1 -- all models trained from scratch; LLMs avoided
    because: training(models, from-scratch) = rnn @ p1328 l57-58 c1 → exposure(test-set, pretraining) = none → leakage(evaluation, test) = none
  gpu(evaluation, inference, ProofCoop) = none @ p1328 l58-60 c1 p1332 l52-53 c1 -- GPUs only for training
  api(evaluation, proprietary, ProofCoop) = none @ p1328 l60-61 c1
  availability(evaluation, replication-package, ProofCoop) = released @ p1328 l11-13 c2 p1333 l63-64 c2 -- data, code and scripts [40]

reduce(effort(verification))
  effort(verification, manual, ProofCoop) ? @ p1328 l50-53 c1 -- "significant savings for engineers, as well as a significant increase in automatically verified software quality"; unmeasured
    because: effort(proof-writing, manual) = high @ p1327 l24-28 c2 → theorems(proved, automatically) = increased → effort(verification, manual) = reduced
