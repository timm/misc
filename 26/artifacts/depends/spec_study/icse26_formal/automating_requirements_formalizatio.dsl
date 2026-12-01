paper: automating_requirements_formalizatio
title: Automating Requirements Formalization: Using LLMs and Low-Complexity Distinguishing Traces for Semantic Validation
venue: ICSE 2026
paper-version: ACM DL camera-ready, 13 pages; pNN = PDF page, lNN = pdftotext -layout line of that page
system: ARTEMIS
name: system ARTEMIS — LLM generate-and-validate framework: NL requirement to structured NL (FRETish/PSP) to LTL, validated by sub-specification distinguishing traces
name: config gemini — gemini-2.5-flash as the translating LLM
name: config gpt — gpt-4.1 as the translating LLM
name: config d10 — BDTG grouping hyperparameter d=10
name: baseline LTLTalk — pairwise distinguishing-trace validation of full candidate specifications [20]
name: baseline Manual — expert manual translation through a structured NL
name: baseline Exhaustive — enumerate all 2^n trace formulas to find a balanced trace
name: baseline DirectTL — open chain-of-thought prompt, NL straight to TL
name: baseline DirectTLt — DirectTL plus the TL templates expressible by the structured NL
name: baseline Nl2spec — unstructured translation decomposition [10]
name: baseline CoTTL — unstructured translation decomposition with semantic role labelling [38]
name: baseline SynthTL — structured translation decomposition into a logical sub-task tree [41]
name: baseline NL2TLp — NL2TL+ lifting baseline with placeholders mapped to Boolean expressions [6]
name: baseline NL2TLpFT — NL2TL+ with a fine-tuned lifted-NL-to-lifted-TL step
name: baseline DeepSTLFT — gemini fine-tuned on DeepSTL, NL straight to TL [28]
name: benchmark ventilator — 121 ventilator requirements, FRETish
name: benchmark robotics — 46 nuclear-domain robot-human teamwork requirements, FRETish
name: benchmark lmcps — 15 Lockheed Martin autopilot requirements, FRETish
name: benchmark deepstl — 14 DeepSTL requirements re-expressed in FRETish
name: benchmark thales — 22 indoor-positioning requirements, PSP
name: term hard — the -H subsets: plausible specifications longer than five symbols
name: term proxy — TL specification over one sub-requirement's variables that stands in for every full specification containing it (Eq. 1)
name: term bdtg — Balanced Distinguishing Trace Generation
name: term ssg — Sub-Specification Generation
pop: Requirements — real-world NL requirements from five safety-critical benchmarks (table1) n=218 sampling=convenience
pop: Hard — the -H subsets of the five benchmarks n=134 sampling=purposive
pop: Undecomposable — requirements with plausible specs that SynthTL cannot decompose n=101 sampling=purposive
family: complexity — variables, length

improve(quality)
  increase(accuracy(translation))
    accuracy(translation, k=10, pop=Requirements, n=218, ARTEMIS[gemini]) = 1.57× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ abstract p1 l26-30 §7.2 fig7 p10 l12-13
      defines: "accuracy: share of requirements for which at least one of k=10 candidates is LTL-equivalent to a plausible specification"
      defines: "ambiguous: several semantically different plausible specifications; erroneous: no expert would deem it plausible"
      artifact: oracle plausible-specifications (producers=3 kind=expert)
      because: reasoning(llm, nl) > reasoning(llm, tl) @ p2 l13-15 → errors(candidates, structured-nl-ir) < errors(candidates, direct-tl) @ p5 l26-28 → accuracy(translation) depends-on structured-nl-ir @ p2 l36-38
      accuracy(translation, k=10, pop=Requirements, benchmark=ventilator, n=121, ARTEMIS[gemini]) = 1.9× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l9-11
      accuracy(translation, k=10, pop=Requirements, benchmark=robotics, n=46, ARTEMIS[gemini]) = 1.57× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l9-11
      accuracy(translation, k=10, pop=Requirements, benchmark=lmcps, n=15, ARTEMIS[gemini]) = 1.25× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l9-11
      accuracy(translation, k=10, pop=Requirements, benchmark=deepstl, n=14, ARTEMIS[gemini]) = 1.08× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l9-11
      accuracy(translation, k=10, pop=Requirements, benchmark=thales, n=22, ARTEMIS[gemini]) = 1.33× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l9-11
    accuracy(translation, k=10, pop=Requirements, n=218, ARTEMIS[gpt]) = 1.43× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ §7.2 fig7 p10 l12-13
      accuracy(translation, k=10, pop=Requirements, benchmark=ventilator, n=121, ARTEMIS[gpt]) = 1.6× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l9-11
      accuracy(translation, k=10, pop=Requirements, benchmark=robotics, n=46, ARTEMIS[gpt]) = 1.73× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l9-11
      accuracy(translation, k=10, pop=Requirements, benchmark=lmcps, n=15, ARTEMIS[gpt]) = 1.08× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l9-11
      accuracy(translation, k=10, pop=Requirements, benchmark=deepstl, n=14, ARTEMIS[gpt]) = 1× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l9-11
      accuracy(translation, k=10, pop=Requirements, benchmark=thales, n=22, ARTEMIS[gpt]) = 2.83× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l9-11
    accuracy(translation, k=10, pop=Hard, n=134, ARTEMIS[gemini]) ∈ [1.25, 7]× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ §7.2 fig7 p10 l14-19
      share(baselines, accuracy=0, pop=Hard) = often @ p10 l16 -- "many baselines achieve 0% accuracy"
      accuracy(translation, k=10, pop=Hard, benchmark=ventilator, n=89, ARTEMIS[gemini]) = 3.19× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l17-19
      accuracy(translation, k=10, pop=Hard, benchmark=robotics, n=21, ARTEMIS[gemini]) = 7× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l17-19
      accuracy(translation, k=10, pop=Hard, benchmark=lmcps, n=4, ARTEMIS[gemini]) = 4× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l17-19
      accuracy(translation, k=10, pop=Hard, benchmark=deepstl, n=5, ARTEMIS[gemini]) = 1.25× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l17-19
      accuracy(translation, k=10, pop=Hard, benchmark=thales, n=15, ARTEMIS[gemini]) = 1.67× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l17-19
    accuracy(translation, k=10, pop=Hard, n=134, ARTEMIS[gpt]) ∈ [1, 10]× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ §7.2 fig7 p10 l17-22 -- envelope excludes robotics, where the ratio is undefined
      accuracy(translation, k=10, pop=Hard, benchmark=ventilator, n=89, ARTEMIS[gpt]) = 3.43× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l17-19
      accuracy(translation, k=10, pop=Hard, benchmark=robotics, n=21, ARTEMIS[gpt]) = 38 % vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l17-22 -- printed as "-": best baseline is 0%
        accuracy(translation, k=10, pop=Hard, benchmark=robotics, n=21, {DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT}) = 0 % @ p10 l20-22 -- best of the baselines is 0%, so all are -- SPECFAIL:MULTI-BASELINE
      accuracy(translation, k=10, pop=Hard, benchmark=lmcps, n=4, ARTEMIS[gpt]) = 2× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l17-19
      accuracy(translation, k=10, pop=Hard, benchmark=deepstl, n=5, ARTEMIS[gpt]) = 1× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l17-19
      accuracy(translation, k=10, pop=Hard, benchmark=thales, n=15, ARTEMIS[gpt]) = 10× vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ p10 l17-19
    accuracy(translation, k=10, ARTEMIS[gemini]) increasing-in complexity vs max{DirectTL, DirectTLt, Nl2spec, CoTTL, SynthTL, NL2TLp, NL2TLpFT, DeepSTLFT} @ §7.2 p10 l14-16 -- it is the ratio to the best baseline, not accuracy, that grows on -H -- SPECFAIL:NO-MEASURE
    accuracy(translation, k=10, pop=Undecomposable, n=101, ARTEMIS[gemini]) = 61.39 % vs SynthTL @ §7.2 p10 l23-28
      ~ because: patterns(structured-nl) = common-requirement-patterns @ p6 l31-33 → expressiveness(decomposition, structured-nl) = nearly-all @ p6 l27-31 → accuracy(translation) depends-on decomposition-expressiveness @ p6 l30-31
      accuracy(translation, k=10, pop=Undecomposable, n=101, SynthTL) = 0 % @ p10 l26-27
        because: decomposition(synthtl) = tl-subformulas @ p3 l84-86 → expressible(scope, condition) = none @ p10 l24-26 → accuracy(translation) = 0 %
    accuracy(translation, k=10, pop=Undecomposable, n=101, ARTEMIS[gpt]) = 26.73 % vs SynthTL @ §7.2 p10 l26-28
      accuracy(translation, k=10, pop=Undecomposable, n=101, SynthTL) = 0 % @ p10 l26-27

reduce(effort(validation))
  because: errors(candidates, structured-nl-ir) < errors(candidates, direct-tl) @ p2 l13-15 → count(candidates, until-plausible) decreasing-in accuracy @ p2 l15-16 → effort(validation) decreasing-in accuracy @ p2 l16
  effort(validation, traces, worst-case, LTLTalk) ∝ n @ §2.3 p3 l53-57 -- up to n-1 traces for n candidates
  effort(validation, traces, worst-case, ARTEMIS) ∝ log-n vs LTLTalk @ abstract p1 l23-26 §3.3 p5 l36-41 §6.2 p8 l22-42 -- proved for all but a vanishing fraction of candidate sets, not measured -- SPECFAIL:EVIDENCE-KIND
    because: eliminations(trace, balanced) ≈ half @ p5 l37-40 → effort(validation, traces) ∝ log-n @ p8 l39-42
    assume: groupsize(bdtg, d) ≥ n @ p8 l22
    unless: overlap(candidates, traces) = none @ p8 l17-21
    effort(validation, traces, worst-case, nodes=N, per-node=K, ARTEMIS) ∝ n-log-k vs LTLTalk @ §6.2 p8 l43-46 -- O(N log K) vs O(K^N) full specifications -- SPECFAIL:EVIDENCE-KIND
      because: count(proxies, per-node) ∝ k @ §5 p6 l57-61 → effort(validation, traces) ∝ n-log-k @ p8 l43-46
    effort(validation, traces, worst-case, node-c, ARTEMIS) = 3 vs LTLTalk @ §6.2 fig5 p8 l22-26 l46-49
      effort(validation, traces, worst-case, node-c, LTLTalk) = 8 @ p8 l46-48
  effort(validation, traces, pop=Requirements, n=218, ARTEMIS[d10]) ? vs LTLTalk @ §7.3 fig9 p11 l62-74
    assume: responses(user, traces) = consistent-with-expert-specification @ p11 l28-29
    effort(validation, traces, pop=Requirements, n=218, ARTEMIS[d10]) ∝ log-n @ fig9 p11 l64-66 -- follows a log2(n) trend
    effort(validation, traces, pop=Requirements, n=218, ARTEMIS[d10]) ≈ effort(validation, traces, pop=Requirements, d=n) @ §6 p8 l47-49 -- d < n close to the optimal number of queries
    effort(validation, traces, pop=Requirements, max, ARTEMIS[d10]) = 11 vs LTLTalk @ p11 l66-68 l13
      effort(validation, traces, pop=Requirements, max, LTLTalk) = 93 @ p11 l66-68 l11
      effort(validation, traces, pop=Requirements, max, LTLTalk) = 8.45× vs ARTEMIS @ p11 l68
    effort(validation, traces, pop=Requirements, max-ratio, LTLTalk) = 10.83× vs ARTEMIS @ abstract p1 l28-30 §1 p2 l54-55 §7.3 p11 l68-70
    ! effort(validation, traces, pop=Requirements, max-ratio, LTLTalk) = 10.38× vs ARTEMIS @ §8 p11 l62-64 -- conclusion disagrees with abstract and §7.3 (10.83X)
    effort(validation, traces, pop=Requirements, mean-ratio, LTLTalk) = 1.74× vs ARTEMIS @ p11 l69-70
    effort(validation, traces, pop=Requirements, candidates=over-10, mean-ratio, LTLTalk) = 2.52× vs ARTEMIS @ §1 p2 l54-55 §7.3 p11 l74 l8
    effort(validation, traces, pop=Requirements, LTLTalk) increasing-in candidates vs ARTEMIS @ p11 l72-73 -- it is the gap between the two that grows, not LTLTalk's effort alone -- SPECFAIL:NO-MEASURE
  effort(validation, decomposition, ARTEMIS) < effort(validation, traces, ARTEMIS) @ §3.3 p5 l49-54 §7.3 p11 l51-53 -- decomposition validation "negligible" beside trace inspection
    because: share(sub-requirements, substring-of-input) = most @ p6 l17-19 → effort(validation, decomposition) = reading-comprehension @ p6 l14-19
    count(nodes, decomposition-tree, pop=Requirements, max, ARTEMIS) < 4 @ §4 p6 l19-21 §7.3 p11 l47
    share(sub-requirements, substring-of-input, pop=Requirements, ARTEMIS) = all @ p11 l48-49

characterize(count(candidates))
  count(candidates, until-plausible, pop=Requirements, cap=1000, max, ARTEMIS[gemini]) = 994 @ §7.3 fig8 p10 l45-52
    stat: q99=854
    share(requirements, no-plausible, pop=Requirements, cap=1000, ARTEMIS[gemini]) = 14.22 % @ p10 l48-50
  count(candidates, unique, until-plausible, pop=Requirements, cap=1000, max, ARTEMIS[gemini]) = 726 @ fig8 p10 l53-54
    stat: q99=690

reduce(complexity(trace))
  variables(trace, pop=Requirements, ARTEMIS[d10]) ? vs LTLTalk @ §3.2 p2 l39-42 p5 l10-14
    because: proxy(sub-requirement) = own-variables-only @ §5.1 p6 l56-61 → abstraction(children) = atomic-proposition @ p7 l33-40 → variables(trace) decreasing-in decomposition @ p5 l10-14
    variables(trace, pop=Requirements, mean, ARTEMIS[d10]) = 3.33 @ §7.3 p11 l71
    variables(trace, pop=Requirements, max-ratio, LTLTalk) = 6× vs ARTEMIS @ p11 l70
    variables(trace, pop=Requirements, mean-ratio, LTLTalk) = 1.40× vs ARTEMIS @ p11 l70
  ! length(trace, pop=Requirements, ARTEMIS[d10]) ? vs LTLTalk @ §7.3 p11 l8-9 -- ARTEMIS traces slightly longer; paper does not comment
    length(trace, pop=Requirements, mean, ARTEMIS[d10]) = 3.1 @ p11 l9
    length(trace, pop=Requirements, mean, LTLTalk) = 2.61 @ p11 l9
    length(trace, pop=Requirements, max, ARTEMIS[d10]) = 19 @ p11 l9
    length(trace, pop=Requirements, max, LTLTalk) = 20 @ p11 l9

bound(length(trace))
  length(trace, pop=Requirements, mean, {ARTEMIS, LTLTalk}) < 4 @ §7.4 p11 l48-54
    share(specifications, needs-length-over-20) = rare @ p11 l50-52

bound(overhead(trace-generation))
  latency(trace-generation, pop=Requirements, ARTEMIS[d10]) ? vs LTLTalk @ §7.3 table2 p11 l14-22 -- "may exhibit higher runtime overhead", automated, so practical
    latency(trace-generation, pop=Requirements, mean, ARTEMIS[d10]) = 18.89 s @ table2 p11 l6 l16-17
      stat: mean=18.89 sd=121.76
    latency(trace-generation, pop=Requirements, max, ARTEMIS[d10]) = 2437.30 s @ table2 p11 l6
    latency(trace-generation, pop=Requirements, mean, LTLTalk) = 7.08 s @ table2 p11 l5
      stat: mean=7.08 sd=27.22
    latency(trace-generation, pop=Requirements, max, LTLTalk) = 273.27 s @ table2 p11 l5
    ~ latency(trace-generation, pop=Requirements, ARTEMIS) increasing-in d @ p11 l17-19
      ~ unless: effort(validation, traces) increasing-in lower-d @ p11 l18-19

bound(overhead(bdtg))
  latency(bdtg, n, ARTEMIS) ∝ n-squared vs Exhaustive @ §6 p8 l4-6 p7 l66-71 -- O(n^2 + d n 2^d) = O(n^2), derived not measured -- SPECFAIL:EVIDENCE-KIND
    because: relations(candidates, subset, mutual-exclusion) = tracked @ §6.1 p8 l40-43 → space(search, bdtg) decreasing-in partial-order-relations @ p8 l56-59 → latency(bdtg) ∝ n-squared
    latency(bdtg, n, Exhaustive) ∝ 2-to-n @ p8 l27-29

bound(overhead(proxy-generation))
  latency(proxy-generation, offline, structured-nl=fretish, ARTEMIS) = 134 s @ §7.3 p11 l23-26
  latency(proxy-generation, offline, structured-nl=psp, ARTEMIS) = 231 s @ §7.3 p11 l23-26

provide(correctness(pruning))
  correctness(pruning, proxy, ARTEMIS) = shown @ §5.1 p7 l4-14 -- a trace inconsistent with a proxy safely eliminates every full specification containing it (Eq. 1) -- SPECFAIL:EVIDENCE-KIND
    defines: "proxy: for all parent sub-requirements i there is a witness trace over the parent's variables under which the proxy of child j is equivalent to full specification i,j"

provide(correctness(proxy-generation))
  correctness(proxy-generation, terminates, ARTEMIS) = shown @ §5.2 p7 l76-81 -- Proxy Guess finds a standard proxy if one exists; SSG always terminates -- SPECFAIL:EVIDENCE-KIND
    unless: share(traces, common-to-full-specifications) = none @ p7 l81-84
    share(requirements, no-standard-proxy, pop=Requirements) = none @ p7 l84

provide(correctness(bdtg))
  correctness(bdtg, eliminations, d=n, ARTEMIS) = optimal @ §6.2 p8 l12-16 -- with d ≥ n BDTG yields the Eq. 3 optimum -- SPECFAIL:EVIDENCE-KIND

novel(effort(formalization)) vs [6], [10], [20], [28], [41] @ §1 p2 l46-48 §3 p4 l29-34 -- first to make LLM generate-and-validate the most automated approach
  unless: count(candidates, erroneous) ∝ exponential-in-plausible @ p4 l32-34
  effort(formalization, worst-case, ARTEMIS) ∝ log-n vs Manual @ §3 p4 l29-34
    effort(formalization, worst-case, Manual) ∝ plausible-n @ §2.3 p3 l79-83

improve(generality)
  support(structured-nl, ARTEMIS) = {fretish, psp} @ §7.1 p9 l9-13
    share(requirements, decomposable, pop=Requirements, ARTEMIS) = all @ §4 p6 l33-35
    ~ share(requirements, undecomposable) = rare @ §4 p6 l35-37 §7.4 p11 l36-46
      artifact: cite [13] = over 90% of real-world requirements fit a finite set of specification patterns
