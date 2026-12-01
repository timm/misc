paper: abstain_and_validate_a_dual_llm_poli
title: Abstain and Validate: A Dual-LLM Policy for Reducing Noise in Agentic Program Repair
venue: ICSE-SEIP 2026 (catalogued under ICSE 2026, AI for SE)
paper-version: arXiv 2510.03217v2 (29 Jan 2026), ACM camera-ready layout, 17 pages
system: Combined
name: system Abstention — bug abstention policy: Gemini 2.0 Flash reads only the bug report and emits P(success); repair is attempted iff P ≥ τ (τ = 0.5)
name: system Validation — patch validation policy: build/test regression checks (or the reproduction test), agent-test heuristic, then fix-specification LLM + judge LLM (Gemini 2.5 Pro) with a correctness score
name: system Combined — abstention followed by validation in sequence (§4); Fig. 8 "combined-*"
name: system Passerine — the ReAct-style agentic APR system [27] whose trajectories the policies filter; Gemini 2.5 Pro, 20 trajectories of ≤25 steps per bug
name: baseline NoFilter — Passerine with neither policy: plain pass@k (Fig. 8 "no_filter", Fig. 7 "no-validation")
name: baseline BuildTest — patches filtered only by build-and-test regression checks (Fig. 6/10 "build-and-test")
name: baseline ReproTest — patches filtered only by the sanitizer bug's reproduction test (Fig. 11 "repro-test")
name: baseline NoSkill — policy that accepts every bug or patch; its precision is the prevalence of success
name: config r1 — bug representation r1(b): instruction prompt without guidelines
name: config r2 — bug representation r2(b): r1 plus the five human-authored guidelines
name: config binary — accept patches whose binary judgment is positive
name: config p75 — accept patches at or above the 75th percentile of correctness scores
name: config p90 — accept patches at or above the 90th percentile of correctness scores
name: config nospec — validation without a fix specification, judging the concatenated agent trajectory (§3.2.4)
name: term fail-to-pass — filtered fail-to-pass@k: success on the held-out reproduction test over the bugs/patches the policies allow (§5.2)
name: term accept — filtered accept@k: human-judged correctness over allowed patches
name: term lift — filtered accept@1 divided by raw accept@1, averaged per sanitizer bug type (Table 2)
name: term pass-and-validation — (pass & validation)@k: at least one patch both passes the test and is accepted (Fig. 7)
name: term validation-recall — mean (validation recall)@k: chance that at least one of k test-passing patches is accepted (§C.1)
name: term pp — percentage points
name: term k — number of sampled repair trajectories
pop: Human — human-reported bugs from Google's monorepo with a ground-truth fix and a held-out fail-to-pass test (§5.1.1, Appendix A) n=174
pop: Npe — machine-reported Java null-pointer-exception bugs from a live deployment, accept labels from code owners or authors n=198
pop: Sanitizer — sanitizer-reported bugs with a known ground-truth fix and a reproduction test at report time n=50
pop: Heldout — human-filed bugs inspected by four authors to derive the abstention guidelines n=50
family: repair — pass, fail-to-pass, accept, lift, pass-and-validation, validation-recall
family: quality — ap, fpr
family: calibration — wasserstein, mass
family: features — length, identifiers, operations, share
family: judgment — false-positives, true-positives, specification, format, drift, threshold
family: contribution — policy, metric, guidelines, bug-sets
family: overhead — cost

propose(contribution)
  policy(abstention, bug-level, Abstention) = shown @ §3.1 p2 l48-50 c1 p3 l12-27 c1 -- LLM-predicted success probability from the report alone, thresholded at τ
  policy(validation, patch-level, multi-stage, Validation) = shown @ §3.2 p2 l52-54 c1 p3 l15-27 c2 -- deterministic checks, then fix specification, then judge with confidence score
  metric(filtered-success, k, definition) = shown @ §5.2 p5 l11-24 c1 p2 l18-21 c1 -- success computed only over the bugs and patches the policies allow
  guidelines(abstention, r2, Abstention[r2]) = 5 @ p3 l46-57 c1 p12 l66-73 c2 p12 l4-20 c2 -- clear-problem, precise-localization, simple-fix, actionable-reproduction, self-contained
    coded: raters=4 n=50 four authors rated difficulty of 50 held-out human-filed bugs and drafted guidelines; one author collated (p3 l49-53 c1); no agreement statistic
    assume: generality(guidelines, domain) = high @ §8 p10 l47-50 c1 -- "which we believe to be general across application domain and organization"
  bug-sets(evaluation, industrial, Passerine) = 3 @ table1 p4 l4-13 c2 p2 l55 c1 -- 174 human-reported, 198 NPE, 50 sanitizer

characterize(prevalence)
  share(bugs, pop=Human, fixable, Passerine) = 27% @ p5 l58-61 c2 fig3 p6 l4 -- at least one of 20 trajectories passes the held-out test; the no-skill precision
    stat: n=174
  share(bugs, pop=Human, low-success, Passerine) > 50% @ fig2 p5 l31-36 c2 -- "vast majority" of bugs have an empirical success rate in the 0–15% range; density figure only
  count(trajectories, pop=Human, Passerine) = 20 @ p4 l35-39 c2 -- 25-step limit, Gemini 2.5 Pro, temperature 0.2

provide(calibration)
  mass(abstention, tokens, success-failure, Abstention) ≈ 1 @ p3 l23-27 c1 -- P(success) + P(failure) ≈ 1 confirmed on a held-out set; no number printed
improve(calibration)
  wasserstein(abstention, pop=Human, Abstention[r2]) = 0.126 vs Abstention[r1] @ p5 l41-47 c2 fig2 -- distance to the empirical success-rate distribution; r1 = 0.363
    because: guidelines(abstention, r2) = 5 @ p3 l53-57 c1 → share(predictions, low-probability) increasing-in guidelines @ p5 l45-47 c2 → wasserstein(abstention, pop=Human) decreasing-in guidelines
  wasserstein(abstention, pop=Human, Abstention[r2]) ≈ 0.35× vs Abstention[r1] @ p5 l43-45 c2 -- "nearly three times smaller"
  wasserstein(abstention, pop=Human, Abstention[r1]) = 0.363 @ p5 l43-44 c2 -- r1 predictions are "more uniform" than the empirical rates

improve(quality)
  ap(abstention, pop=Human, Abstention) > 0.27 vs NoSkill @ fig3 p6 l4-6 p6 l24-26 p5 l61-65 c2 -- both variants beat prevalence across a range of recall values
    assume: ranking(abstention, score) = monotone-in-success @ p3 l28-34 c1 -- raw probabilities are not calibrated; strict calibration "not essential"
    ap(abstention, pop=Human, Abstention[r1]) = 0.389 vs NoSkill @ fig3 p6 l5
    ap(abstention, pop=Human, Abstention[r2]) = 0.434 vs Abstention[r1], NoSkill @ fig3 p6 l6 p5 l63-65 c2 -- "adding guidelines helps"
  precision(abstention, dev, Abstention) = 0.44 @ p5 l64-69 c2 -- at τ = 0.5 on a separate development bug set whose size is not stated -- SPECFAIL:POPULATION
  recall(abstention, dev, Abstention) = 0.41 @ p5 l64-69 c2 -- same development set
  precision(validation, pop=Human, positive, Validation[binary]) = 0.3 vs Validation[nospec,binary], NoSkill @ table4 p13 l94 c1 p6 l73-75 c2 -- no-spec 0.2, prevalence 0.19; "modest"
    unless: specification(generated) = wrong @ p3 l60-63 c2 -- LLM-generated criteria may mislead the policy
  recall(validation, pop=Human, positive, Validation[binary]) = 0.76 vs Validation[nospec,binary] @ table4 p13 l94 c1 -- no-spec recall 1: it accepts nearly everything
  precision(validation, pop=Human, negative, Validation[binary]) = 0.91 vs Validation[nospec,binary] @ table4 p13 l93 c1 -- no-spec 0.99 on the 7% it rejects
  recall(validation, pop=Human, negative, Validation[binary]) = 0.58 vs Validation[nospec,binary] @ table4 p13 l93 c1 p6 l75-78 c2 -- no-spec 0.07: "low recall of failing patches"
  precision(validation, pop=Human, score, Validation) ≈ 3× vs NoSkill @ fig5 p6 l23-26 p6 l87-92 c2 -- "up to three times" the prevalence at the strictest thresholds, at the cost of recall
    because: score(correctness, positive-judgment) = exp-mean-logprob @ §3.2.5 p4 l22-27 c1 → share(scores, distinguishable) increasing-in score @ p6 l82-84 c2 → precision(validation, pop=Human) increasing-in threshold
  precision(validation, pop=Human, recall=matched, Validation[nospec]) < 1× vs Validation @ fig5 p6 l92-95 c2 -- no-spec beats no-skill but sits below the spec-based curve at the same recall
reduce(quality)
  fpr(abstention, pop=Human, Abstention[r2]) = 16.5% @ p6 l86-90 c1 -- fixable = at least one passing trajectory in 20; repair attempted on 16.5% of the unfixable bugs
  fpr(validation, pop=Human, Validation[nospec,binary]) = 0.64 vs Validation[binary] @ p6 l78-81 c2 -- ratio of false positives to ground-truth negatives; spec-based 0.28
    because: judgment(validation, trajectory-only) = biased-positive @ p6 l75-78 c2 → recall(validation, negative) = 0.07 @ table4 p13 l89 c1 → fpr(validation, pop=Human) = high
  fpr(validation, pop=Human, Validation[binary]) = 0.28 vs Validation[nospec,binary] @ p6 l78-81 c2
  fpr(validation, pop=Human, Validation[p75]) = 0.13 vs Validation[nospec,p75] @ p6 l95-97 c2 -- no-spec 0.15
  fpr(validation, pop=Human, Validation[p90]) = 0.04 vs Validation[nospec,p90] @ p6 l95-97 c2 -- no-spec 0.06

improve(repair)
  increase(fail-to-pass(pop=Human))
    fail-to-pass(pop=Human, k=1, NoFilter) = 11.29% @ p6 l80-81 c1 fig4 p8 l87-88 c1 p2 l22-23 c1 -- pass@1 of Passerine with no policy; abstract rounds to 0.11
      stat: n=174
      assume: agreement(fail-to-pass, correctness) = close @ p4 l41-45 c2 -- "closely matches correctness" per [27]
    fail-to-pass(pop=Human, k=20, NoFilter) = 27.01% @ p6 l84-86 c1 fig4
    fail-to-pass(pop=Human, k=1, {Abstention,Validation}) ≤ +15 pp vs BuildTest @ abstract p1 l30-33 c1 p10 l50-51 c2 -- "up to 13 pp and 15 pp respectively"; each policy alone
      fail-to-pass(pop=Human, k=1, Abstention) = +13 pp vs Validation[binary] @ abstract p1 l30-32 c1 p7 l88-91 c2 -- derivation not stated; matches combined-binary 0.29 minus validation-binary 0.16
      fail-to-pass(pop=Human, k=1, Validation[p90]) = +15 pp vs BuildTest @ abstract p1 l32 c1 p7 l89-91 c1 -- 0.29 vs 0.14
    fail-to-pass(pop=Human, k=1, {Abstention,Validation}) ∈ [0.21, 0.29] vs NoFilter @ p2 l22-25 c1 -- best variant of either policy alone raises 0.11 to 0.21 or 0.29
      fail-to-pass(pop=Human, k=1, Abstention[r2]) = 21.05% vs NoFilter @ p6 l82-83 c1 fig4 p8 l87-90 c1 -- τ = 0.5; Fig. 9 prints 21.5%
        stat: n=39
        because: share(bugs, pop=Human, low-success) > 50% @ fig2 p5 l31-36 c2 → count(bugs, pop=Human, attempted) decreasing-in abstention @ p6 l90-92 c1 → fail-to-pass(pop=Human, k=1) increasing-in abstention
        unless: guidelines(abstention, r2) = setting-specific @ §8 p10 l47-51 c1 -- guidelines may need adaptation outside Google
        count(bugs, pop=Human, retained, Abstention[r2]) = 39/174 @ p8 l86-90 c1 fig8 p8 l47 -- Fig. 8 "abstention(bugs=39)"
      fail-to-pass(pop=Human, k=1, Validation[p90]) = 0.29 vs BuildTest @ p7 l89-91 c1 fig6 -- +15 pp, +100% relative to build-and-test
    fail-to-pass(pop=Human, k=1, Abstention) ∈ [16.81, 21.05]% vs NoFilter @ fig4 p6 l75-83 c1 -- abstention alone, τ = 0.5; r2 "the most significant gain"
      fail-to-pass(pop=Human, k=1, Abstention[r1]) = 16.81% vs NoFilter @ p6 l81-82 c1
    fail-to-pass(pop=Human, k=20, Abstention[r2]) = 44.74% vs NoFilter @ p6 l84-86 c1 fig4 -- no-abstention pass@20 = 27.01%
    fail-to-pass(pop=Human, Abstention[r2]) increasing-in k @ fig4 p6 l69-71 p6 l83-86 c1 -- "trend of improvement continues as more repair attempts are made"
    fail-to-pass(pop=Human, k=1, BuildTest) = 0.14 @ p7 l77-80 c1 fig6 -- regression-check baseline for validation; 163 of 174 bugs keep a patch
      count(bugs, pop=Human, with-patch, BuildTest) = 163/174 @ fig6 p7 l58 c1
    fail-to-pass(pop=Human, k=3, BuildTest) = 0.19 @ p7 l77-80 c1 fig6
    fail-to-pass(pop=Human, k=1, Validation) ∈ [0.16, 0.29] vs BuildTest @ fig6 p7 l64-67 c1 p7 l84-91 c1 -- spec-based validation alone; up to 15 pp
      fail-to-pass(pop=Human, k=1, Validation[binary]) = 0.16 vs BuildTest @ p7 l86-88 c1 -- "only modestly"
        count(bugs, pop=Human, with-patch, Validation[binary]) = 146/174 @ fig6 p7 l59 c1
      fail-to-pass(pop=Human, k=1, Validation[p75]) = 0.21 vs BuildTest @ p7 l88-89 c1 -- +7 pp, +50% relative
        count(bugs, pop=Human, with-patch, Validation[p75]) = 107/174 @ fig6 p7 l60 c1
      fail-to-pass(pop=Human, k=1, Validation[p90]) = 0.29 vs BuildTest @ p7 l89-91 c1 -- +15 pp, +100% relative
        because: score(correctness, positive-judgment) = exp-mean-logprob @ §3.2.5 p4 l22-27 c1 → precision(validation, pop=Human) increasing-in threshold @ fig5 p6 l89-92 c2 → fail-to-pass(pop=Human, k=1) increasing-in threshold @ p7 l84-86 c1
        unless: validation-recall(pop=Human, k=1) = 0.16 @ fig14 p13 l70-73 c2 -- at p90 only 16% of single good patches would be shown
        count(bugs, pop=Human, with-patch, Validation[p90]) = 59/174 @ fig6 p7 l61 c1
      fail-to-pass(pop=Human, k=1, Validation) increasing-in aggressiveness @ p7 l91-97 c1 -- percentile thresholds beat binary judgment; fewer bugs keep a patch
    fail-to-pass(pop=Human, k=1, Validation[nospec]) ∈ [0.14, 0.22] vs BuildTest @ fig6 p7 l80-84 c1
      fail-to-pass(pop=Human, k=1, Validation[nospec,binary]) ≈ +0 pp vs BuildTest @ p7 l80-81 c1 fig6 -- "provides no improvement"; figure-only
        count(bugs, pop=Human, with-patch, Validation[nospec,binary]) = 161/174 @ fig6 p7 l58 c1
      fail-to-pass(pop=Human, k=1, Validation[nospec,p75]) = 0.16 vs BuildTest @ p7 l82-84 c1
        count(bugs, pop=Human, with-patch, Validation[nospec,p75]) = 119/174 @ fig6 p7 l59 c1
      fail-to-pass(pop=Human, k=1, Validation[nospec,p90]) = 0.22 vs BuildTest @ p7 l82-84 c1
        count(bugs, pop=Human, with-patch, Validation[nospec,p90]) = 79/174 @ fig6 p7 l60 c1
    fail-to-pass(pop=Human, Validation) saturating-in k @ fig6 p7 l75-78 c2 -- "early flattening" as validation rejects many patches
      because: count(patches, rejected) increasing-in aggressiveness @ p7 l75-77 c2 → count(bugs, with-patch) decreasing-in aggressiveness @ fig6 p7 l58-61 c1 → fail-to-pass(pop=Human) saturating-in k
    fail-to-pass(pop=Human, k=1, Combined) ∈ [0.29, 0.53] vs Abstention[r2], Validation, NoFilter @ fig8 p8 l51-52 c1 p7 l88-100 c2 -- abstention then validation; "complementary", best when combined (p1 l59-61 c2)
      unless: practices(bug-report, organization) = different @ §8 p10 l56-60 c1 -- all bugs from one company
      because: judgment(validation, patch-shown) = persuadable @ p8 l80-83 c1 → judgment(abstention, report-quality) = patch-independent @ p8 l80-83 c1 → count(bugs, wrongly-accepted) decreasing-in abstention @ p1 l61-64 c2 → fail-to-pass(pop=Human, k=1) increasing-in abstention -- "we hypothesize"; untested mechanism -- SPECFAIL:OTHER
      fail-to-pass(pop=Human, k=1, Combined[binary]) = 0.29 vs Abstention[r2], Validation[binary] @ p7 l88-91 c2 p8 l90-92 c1 -- +5 pp over abstention alone, +13 pp over validation alone
        stat: n=33
        count(bugs, pop=Human, retained, Combined[binary]) = 33/174 @ p8 l90-92 c1 fig8 p8 l48
      fail-to-pass(pop=Human, k=1, Combined[p75]) = 0.35 vs Abstention[r2], Validation[p75] @ p7 l91-94 c2 p2 l29-31 c1 p8 l55-57 c2 -- +11 pp / +14 pp; "roughly 1-in-3"
        stat: n=25
        count(bugs, pop=Human, retained, Combined[p75]) = 25/174 @ p8 l55-57 c2 fig8 p8 l46
        count(bugs, pop=Human, retained, Combined[p75]) = 2× vs Combined[p90] @ p7 l97-100 c2 p10 l56-58 c2 -- "doubling the number of bugs for inspection"
      fail-to-pass(pop=Human, k=1, Combined[p90]) = 0.53 vs NoFilter @ p7 l95-97 c2 p2 l31-33 c1 p10 l53-55 c2 -- "1-in-2" versus roughly 1 in 10 unfiltered
        stat: n=12
        count(bugs, pop=Human, retained, Combined[p90]) = 12/174 @ p7 l95-97 c2 p8 l55-57 c2 fig8 p8 l47
      fail-to-pass(pop=Human, k=1, Combined[p90]) = +39 pp vs BuildTest @ abstract p1 l32-33 c1 p10 l50-51 c2 -- "up to 39 pp in combination"; 0.53 minus 0.14
    fail-to-pass(pop=Human, k=1, Combined) increasing-in aggressiveness @ fig9 p8 l74-77 c1 p8 l57-59 c2 -- each funnel stage cuts bugs and raises the rate, 11.29% to 53%
  increase(accept(pop=Npe))
    accept(pop=Npe, k=1, BuildTest) = 0.38 @ p2 l37-39 c1 fig10 p8 l51-53 c2 -- regression-check baseline; live-deployment trajectories (≤5 per bug)
      stat: n=198
      coded: raters=? n=198 acceptance by real code owners during deployment, or by authors for patches owners never saw (p5 l27-32 c1)
      assume: eligibility(apr, machine-reported) = by-construction @ p2 l16-17 c1 p8 l62-67 c2 -- stack trace or reproduction test always present; no abstention applied
    accept(pop=Npe, k=1, Validation[binary]) ≈ +0 pp vs BuildTest @ p8 l71-73 c2 fig10 -- "little improvement"; figure-only
    accept(pop=Npe, k=1, Validation[p75]) = +8 pp vs BuildTest @ p8 l73-77 c2 fig10
    accept(pop=Npe, k=1, Validation[p90]) = +24 pp vs BuildTest @ p8 l73-77 c2 p2 l37-39 c1 -- 0.38 to 0.62
    accept(pop=Npe, k=1, Validation[nospec,p90]) = +20 pp vs BuildTest @ p8 l77-81 c2 -- sentence ambiguous ("+20 vs +24"); both no-spec variants "perform worse than the spec-based variant at 90th percentile"
  increase(accept(pop=Sanitizer))
    accept(pop=Sanitizer, k=1, ReproTest) = 0.5 @ p8 l90-92 c2 fig11 -- baseline keeps patches that pass the reproduction test; 48 bugs keep a patch
      stat: n=50
      coded: raters=? n=50 manual semantic-equivalence comparison to the ground-truth fix (p5 l32-35 c1); multiple annotators, ambiguity resolved by consultation (p10 l52-55 c1)
      assume: agreement(manual-annotation, code-owner) = high @ §8 p10 l52-55 c1 -- manual assessment may diverge from real owners' decisions
      count(bugs, pop=Sanitizer, with-patch, ReproTest) = 48/50 @ fig11 p9 l51 c1
    accept(pop=Sanitizer, k=1, Validation[p90]) = 0.62 vs ReproTest @ p8 l90-92 c2 fig11 -- 15 bugs keep a patch
      unless: accept(pop=Sanitizer, k=4) = 0.74 @ p8 l86-90 c2 -- reviewing four reproduction-passing patches beats every validation variant
      count(bugs, pop=Sanitizer, with-patch, Validation[p90]) = 15/50 @ fig11 p9 l54 c1
    accept(pop=Sanitizer, k=1, Validation[nospec,p90]) = 0.65 vs Validation[p90], ReproTest @ p8 l90-92 c2 -- "up to 15 pp" over repro-test (abstract p2 l39-43 c1)
    accept(pop=Sanitizer, k=4, ReproTest) = 0.74 vs Validation @ p8 l86-90 c2 p9 l78-81 c2 -- "4 patches sufficing" (Fig. 11 caption)
    accept(pop=Sanitizer, Validation) saturating-in k @ fig11 p9 l57-59 c1 p8 l86-89 c2 -- "increasing k quickly outstrips the validation policy"
      because: test(reproduction, sanitizer) = available-at-report @ p9 l101-103 c1 → plausibility(patches, repro-filtered) = high @ p9 l102-103 c1 → difficulty(validation, assessment) increasing-in plausibility @ p9 l103-105 c1 → accept(pop=Sanitizer) saturating-in k -- "we hypothesize"; untested mechanism -- SPECFAIL:OTHER

explain(repair)
  pass-and-validation(pop=Human, k=1, Validation) decreasing-in aggressiveness @ fig7 p7 l64-65 c2 p7 l101-105 c1 p7 l68-71 c2 -- overall resolution falls as validation discards more trajectories
    because: count(patches, rejected) increasing-in aggressiveness @ p7 l75-77 c2 → pass-and-validation(pop=Human, k=1) decreasing-in aggressiveness
    pass-and-validation(pop=Human, k=1, Validation[binary]) = -2 pp vs NoFilter @ p7 l68-71 c2 fig7 -- Fig. 7 "no-validation"
    pass-and-validation(pop=Human, k=1, Validation[p75]) = -4 pp vs NoFilter @ p7 l68-71 c2 fig7
    pass-and-validation(pop=Human, k=1, Validation[p90]) = -7 pp vs NoFilter @ p7 l68-71 c2 fig7
  validation-recall(pop=Human, k=1, Validation) decreasing-in aggressiveness @ fig14 p13 l54-56 c1 p13 l69-73 c2 -- percentile thresholding rejects more patches that should have been shown
    validation-recall(pop=Human, k=1, Validation[binary]) = 0.54 @ p13 l70-73 c2 fig14
    validation-recall(pop=Human, k=1, Validation[p75]) = 0.36 @ p13 l70-73 c2 fig14
    validation-recall(pop=Human, k=1, Validation[p90]) = 0.16 @ p13 l70-73 c2 fig14
  lift(pop=Sanitizer, Validation) depends-on type vs ReproTest @ table2 p9 l62-77 c1 p9 l80-87 c1 -- "performance indeed varies by bug type"; per-bug accept@1 averaged by sanitizer type
    lift(pop=Sanitizer, type=data-race, ReproTest) = 3.11 @ table2 p9 l64 c1 -- 17 bugs
    lift(pop=Sanitizer, type=data-race, Validation) < 1× vs ReproTest @ table2 p9 l64 c1 p9 l93-95 c1 -- 2.93 / 2.43 / 3.04 against 3.11: "actually reduces lift"
      because: patches(data-race, lock-adding) = pass-validation @ p9 l95-97 c1 → acceptability(patch, critical-section) = low @ p9 l97-98 c1 → lift(pop=Sanitizer, type=data-race) decreasing-in validation -- "we hypothesize"; untested mechanism -- SPECFAIL:OTHER
    lift(pop=Sanitizer, type=uninit, ReproTest) independent-of validation @ table2 p9 l75 c1 p9 l86-93 c1 -- 2.05 / 1.93 / 2.05 / 1.95 over 13 bugs; binary and p90 "slightly reduce", p75 "keeps the same"
    lift(pop=Sanitizer, type=leak, Validation[p75]) = 4.29 vs ReproTest @ table2 p9 l69 c1 p9 l99-100 c1 -- repro-test 1.52; p90 3.81: less aggressive validation achieves better lift; 2 bugs
    lift(pop=Sanitizer, type=misaligned, Validation[p75]) = 2.14 vs ReproTest @ table2 p9 l70 c1 p9 l99-100 c1 -- repro-test 1.34; p90 1.43; 6 bugs

characterize(features)
  length(report, pop=Human, chars, decision=attempt, Abstention) = 1239.26 vs decision=abstain @ table3 p9 l53 c2 fig12 p9 l52-53 c2 p9 l81-84 c2 -- abstained bugs average 771.67 characters; variant not stated
  identifiers(report, pop=Human, code-like, decision=attempt, Abstention) = 5.28 vs decision=abstain @ table3 p9 l52 c2 p9 l82-84 c2 -- abstained 3.03; underscore or capitalisation changes
  share(report, pop=Human, repo-root, decision=attempt, Abstention) = 0.31 vs decision=abstain @ table3 p9 l54 c2 p9 l59-61 c2 -- abstained 0.12
  share(report, pop=Human, build-rule, decision=attempt, Abstention) = 0.03 vs decision=abstain @ table3 p9 l55 c2 -- abstained 0.01
  share(report, pop=Human, markdown-ticks, decision=attempt, Abstention) = 0.20 vs decision=abstain @ table3 p9 l57 c2 p9 l84-86 c2 -- abstained 0.17
  operations(patch, pop=Human, line-level, decision=accept, Validation[p75]) = 18.38 vs decision=reject @ p9 l87-92 c2 fig15 p13 l82-84 c1 -- rejected patches average 22.69; only patches that reached the LLM judge
    ! operations(patch, pop=Human, line-level, decision=accept, Validation[p75]) > 1× vs decision=reject @ p13 l74-75 c2 -- Appendix C.1 says "slightly more", contradicting §7 and the Fig. 15 caption ("slightly fewer")

characterize(judgment)
  threshold(abstention, Abstention) = 0.5 @ p5 l64-67 c2 p7 l80-82 c2 -- "sensible default" chosen on a separate development set; attempt iff P(success) > P(failure)
  format(specification, markdown, Validation) = shown @ p3 l53-55 c2 p13 l81-99 c2 p15 l16-48 c2 -- "often generates clear Markdown with a diagnosis and list of expected properties"
  drift(score, percentile, Validation[p75]) ? @ p4 l46-50 c1 -- percentile cutoffs said to mitigate score drift from population or model changes; asserted, not measured
  false-positives(validation, pop=Human, spec-wrong, Validation[p90]) = shown @ fig13 p10 l24-26 c1 p10 l30-35 c1 fig16 p14 l28-37 c2 -- the generated specification omits call-site scoping (Fig. 13) or names the wrong field (Fig. 16); validation follows the specification
    because: specification(generated, scope) = incomplete @ p10 l33-34 c1 → judgment(validation, spec-conformance) = accept @ p10 l34-35 c1 p14 l32-33 c2 → false-positives(validation, pop=Human) ≥ 1
    unless: feedback(human, final-patch) = given @ p14 l38-40 c2 -- "a small piece of human feedback" would let the policy reject or the agent update
  true-positives(validation, pop=Human, Validation) = shown @ fig17 fig18 p15 l4-15 c2 p16 l38-44 c1 -- two test-passing, ground-truth-equivalent patches accepted with matching specifications
    because: detail(report) = high @ p16 l38-39 c1 → precision(specification, generated) increasing-in detail @ p16 l53-57 c2 → true-positives(validation, pop=Human) ≥ 1

reduce(overhead)
  cost(compute, futile-attempts, Abstention) ? @ p1 l38-40 c2 -- abstaining "saves compute costs from futile repair attempts"; asserted, not measured
