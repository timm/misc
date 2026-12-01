paper: cascade_llm_powered_javascript_deobf
title: CASCADE: LLM-powered JavaScript Deobfuscator at Google
venue: ICSE-SEIP 2026
paper-version: arXiv 2507.17691v2
system: CASCADE
name: system CASCADE — hybrid JavaScript deobfuscator: Gemini detects Obfuscator.IO prelude functions; JSIR constant propagation and inlining with sandboxed dynamic execution of the prelude recovers string literals
name: system Gemini — the LLM component of CASCADE, used only to detect prelude functions
name: config flash — Gemini 2.5 Flash without thinking (1M input tokens); the production model used in RQ1
name: config pro — Gemini 2.5 Pro, used only in the "world hello" anecdote of §6.4
name: config yara — CASCADE with the proprietary pre-LLM YARA filter of §4.3
name: baseline Webcrack — rule-based AST-level JavaScript deobfuscator [7]; hard-coded rules
name: baseline DeobfuscatorIO — Deobfuscator.IO, rule-based deobfuscator named with Webcrack in the contributions (p2 l73-74)
name: baseline JSDES — function-centric static deobfuscator [11]
name: baseline TransAST — static analysis plus machine translation deobfuscator [42]
name: baseline SafeDeobs — pattern-matching deobfuscator built from real-world malware [24]
name: baseline DEGUARD — ML-based deobfuscator for ProGuard-obfuscated Android code [13]
name: baseline LLMonly — the hypothetical LLM-only deobfuscator that §6.4 argues against; never built or run
name: benchmark eth150k — ETH 150k JavaScript dataset; 3,000 randomly selected samples, each obfuscated with four Obfuscator.IO presets
name: term ObfuscatorIO — Obfuscator.IO [3], the target obfuscator (lower-case obfuscator-io as an argument)
name: term JSConfuser — js-confuser [6], second most common obfuscator among malware developers
name: term prelude — the three template-generated Obfuscator.IO functions: string array, string fetching, string array rotate
name: term level — Obfuscator.IO preset configuration: default, low, medium, high
pop: Samples — Obfuscator.IO-obfuscated files from eth150k, 2,937 per preset (2,935 usable for RQ1, 2,934 for RQ2) n=11740 sampling=random
family: detection — accuracy, response-rate, robustness
family: recovery — success-rate, literals, strings
family: technique — technique, availability, deployment, throughput
family: usability — rules
family: reliability — correctness, errors, explainability, verifiability
family: overhead — cost
family: dataset — count, size
family: prevalence — rank
family: mechanism — importance, obfuscation, functions, execution, propagation, transformations, queries, metric, reasoning, thinking, calculations

novel(technique)
  novel(technique(deobfuscation, javascript))
    technique(deobfuscation, javascript, llm-ir-hybrid, CASCADE) = first vs Webcrack, DeobfuscatorIO, JSDES, TransAST, SafeDeobs, DEGUARD @ abstract p1 l19-23 c1 p2 l67-70 c2 §8 p10 l35-36 c2 -- "the first framework to pair an LLM with compiler-level IR transformations"; the vs list is the prior work of §2.2, none of which pairs an LLM with an IR

propose(technique)
  propose(technique(deobfuscation, javascript))
    technique(deobfuscation, javascript, string, obfuscator-io, CASCADE) ? @ §3 p4 l68-73 c1 p4 l4-8 c2 fig2 p3 l62 c2 -- three steps: Gemini prelude detection, sandboxed dynamic execution of the prelude, JSIR constant propagation and inlining
      unless: obfuscation(input) = other-than-obfuscator-io @ §7 p10 l25-32 c2 -- purpose-built for Obfuscator.IO string obfuscation; other obfuscators and techniques (control-flow flattening, dead code) are future work
    technique(deobfuscation, javascript, jsir, CASCADE) ? @ p4 l35-49 c2 -- JSIR, an MLIR-based IR, encodes all AST syntactic information while supporting dataflow analysis
    technique(deobfuscation, javascript, inlining, indirections, CASCADE) = shown @ §5.3 p8 l55-84 c1 fig13 fig14 fig15 table1 p7 l31-58 c2 -- variable alias, wrapper function and object wrapper each resolved to "Hello World!"
    technique(deobfuscation, javascript, validation, post-llm, CASCADE) ? @ §4.3 p7 l69-74 c1 fig9 p7 l18 c2 -- an LLM detection that does not match the fixed prelude dependency graph is discarded
    availability(deobfuscation, javascript, source, CASCADE) = released @ p2 l79-80 c2 p3 l4-5 c1 -- prompt templates and JSIR at github.com/google/jsir; CASCADE itself is future work (p10 l22-24 c2)
    deployment(deobfuscation, javascript, production, google, CASCADE) = deployed @ abstract p1 l31-32 c1 p2 l71-72 c2 §7 p10 l18-20 c2 -- detects malicious JavaScript on Google platforms
    throughput(deobfuscation, javascript, production, google, scan, CASCADE) > 1M files/day @ p10 l4-5 c2 -- "millions of JavaScript files per day"; order of magnitude only

characterize(prevalence)
  characterize(rank(obfuscator, javascript, malware))
    rank(obfuscator, javascript, malware, usage, ObfuscatorIO) = 1 @ p1 l36-39 c2 p3 l64-65 c2 §8 p10 l38-39 c2 -- "based on empirical observations"; the observations are not reported
    rank(obfuscator, javascript, malware, usage, JSConfuser) = 2 @ p1 l39-40 c2

characterize(importance)
  characterize(importance(obfuscation))
    importance(obfuscation, obfuscator-io, technique=string) ? vs technique=control-flow, technique=arithmetic @ p3 l66-72 c2 p1 l43-46 c2 -- "the most critical technique": largest readability gain, and the final pipeline stage so a prerequisite for further analysis; asserted

improve(detection)
  improve(detection(prelude, obfuscator-io))
    accuracy(prelude, obfuscator-io, eth150k, pop=Samples, n=11655, Gemini[flash]) = 99.56% @ table3 p9 l40-42 c2 p9 l53-55 c2 p2 l61-62 c2 p4 l26-27 c2 -- 11604 correct of 11655 responses; ground truth from instrumented Obfuscator.IO (p9 l74-76 c2); "near-perfect"
      accuracy(prelude, obfuscator-io, eth150k, pop=Samples, level=default, n=2935, Gemini[flash]) = 2934/2935 @ table3 p9 l25-28 c2 -- 99.97% of responses
      accuracy(prelude, obfuscator-io, eth150k, pop=Samples, level=low, n=2935, Gemini[flash]) = 2935/2935 @ table3 p9 l29-31 c2 -- 100%
      accuracy(prelude, obfuscator-io, eth150k, pop=Samples, level=medium, n=2918, Gemini[flash]) = 2910/2918 @ table3 p9 l33-35 c2 -- 99.73% of responses
      accuracy(prelude, obfuscator-io, eth150k, pop=Samples, level=high, n=2867, Gemini[flash]) = 2825/2867 @ table3 p9 l37-39 c2 -- 98.54% of responses
    response-rate(prelude, obfuscator-io, eth150k, pop=Samples, n=11740, Gemini[flash]) = 99.28% @ table3 p9 l40-42 c2 p9 l50-53 c2 -- 11655 responses of 11740 samples
      response-rate(prelude, obfuscator-io, eth150k, pop=Samples, level=default, n=2935, Gemini[flash]) = 2935/2935 @ table3 p9 l25-28 c2 p9 l50-52 c2
      response-rate(prelude, obfuscator-io, eth150k, pop=Samples, level=low, n=2935, Gemini[flash]) = 2935/2935 @ table3 p9 l29-31 c2 p9 l50-52 c2
      response-rate(prelude, obfuscator-io, eth150k, pop=Samples, level=medium, n=2935, Gemini[flash]) = 2918/2935 @ table3 p9 l33-35 c2 -- 99.42%
      response-rate(prelude, obfuscator-io, eth150k, pop=Samples, level=high, n=2935, Gemini[flash]) = 2867/2935 @ table3 p9 l37-39 c2 -- 97.68%
      response-rate(prelude, obfuscator-io, eth150k, pop=Samples, Gemini[flash]) decreasing-in level @ table3 p9 l25-42 c2 p9 l52-53 c2 -- 100, 100, 99.42, 97.68%; Medium and High failures "mostly due to out-of-token-limit errors"
        because: size(file, obfuscated) increasing-in level @ table2 p9 l4-14 c2 → errors(token-limit, llm) increasing-in level @ p9 l52-53 c2 → response-rate(prelude, obfuscator-io) decreasing-in level
    accuracy(prelude, obfuscator-io, code-format, Webcrack) depends-on code-format @ fig4 p5 l4-22 c1 p3 l75-78 c1 p4 l28-31 c2 -- an alias, while(!false), while(!!true) or for(;!false;) each defeats Webcrack's rules; shown by example, not counted
    robustness(prelude, obfuscator-io, code-format, Gemini[flash]) ? @ p4 l31-34 c2 p5 l55-58 c2 -- "resilient against minor changes in code format and syntax"; asserted, no experiment varies the format
    robustness(prelude, obfuscator-io, obfuscator-version, Gemini[flash]) ? @ p2 l75-78 c2 -- "robust to regression changes of Obfuscator.IO"; asserted

improve(generality)
  improve(generality(prelude, obfuscator-io, presets))
    generality(prelude, obfuscator-io, presets, Gemini[flash]) = 4/4 presets @ p5 l43-46 c2 table3 p9 l25-42 c2 -- one few-shot prompt covers default, low, medium and high (all ≥ 98.54% accurate)

improve(usability)
  reduce(rules(prelude, detection, hard-coded))
    rules(prelude, detection, hard-coded, CASCADE) = 0 LoC @ abstract p1 l28-31 c1 p2 l71-74 c2 p4 l22-27 c2 p5 l52-55 c2 -- prelude detection is a few-shot prompt (fig5); "eliminates the need for hundreds to thousands of lines of brittle, unreadable manual rules"
      because: functions(prelude, obfuscator-io) = template-generated @ p4 l60-63 c1 → detection(prelude, few-shot-prompt) = sufficient @ p5 l43-46 c2 → rules(prelude, detection, hard-coded) = 0 LoC
    rules(prelude, detection, hard-coded, Webcrack) ≥ 100 LoC @ p2 l72-74 c2 -- "100+ lines per obfuscation technique"; hundreds to thousands in total
    rules(prelude, detection, hard-coded, DeobfuscatorIO) ≥ 100 LoC @ p2 l72-74 c2
  reduce(effort(reverse-engineering))
    effort(reverse-engineering, malware-detection, google, CASCADE) ? @ abstract p1 l32-34 c1 p1 l46-49 c2 §8 p10 l40-42 c2 -- "reducing reverse engineering efforts", "substantial improvements in JavaScript deobfuscation efficiency"; no number

improve(recovery)
  increase(success-rate(deobfuscation, string, obfuscator-io))
    success-rate(deobfuscation, string, obfuscator-io, eth150k, pop=Samples, n=11736, CASCADE) = 98.93% @ table4 p9 l78-80 c2 p10 l10-12 c1 -- 11610 successes of 11736; a crash or a run past 60 s counts as failure
      because: functions(prelude, obfuscator-io) = idempotent @ p4 l54-59 c1 → execution(prelude, sandboxed) = builtin-like @ p4 l63-67 c1 §5.2 p8 l17-30 c1 → propagation(constant, jsir) = augmented @ p4 l13-21 c2 §5.1 p7 l76-79 c2 → success-rate(deobfuscation, string, obfuscator-io) = 98.93%
      assume: functions(prelude, obfuscator-io) = side-effect-free @ p4 l56-57 c1 -- treated as a built-in; not verified per sample
      success-rate(deobfuscation, string, obfuscator-io, eth150k, pop=Samples, level=default, n=2934, CASCADE) = 2929/2934 @ table4 p9 l66-68 c2 -- 99.83%
      success-rate(deobfuscation, string, obfuscator-io, eth150k, pop=Samples, level=low, n=2934, CASCADE) = 2929/2934 @ table4 p9 l69-71 c2 -- 99.83%
      success-rate(deobfuscation, string, obfuscator-io, eth150k, pop=Samples, level=medium, n=2934, CASCADE) = 2895/2934 @ table4 p9 l72-74 c2 -- 98.67%
      success-rate(deobfuscation, string, obfuscator-io, eth150k, pop=Samples, level=high, n=2934, CASCADE) = 2857/2934 @ table4 p9 l75-77 c2 -- 97.38%
  increase(literals(recovered, string, obfuscator-io))
    literals(recovered, string, obfuscator-io, eth150k, pop=Samples, n=11736, CASCADE) = 945.26 literals @ table4 p9 l78-80 c2 p10 l12-13 c1 p2 l63-64 c2 -- mean per file
      stat: mean=945.26 n=11736
      literals(recovered, string, obfuscator-io, eth150k, pop=Samples, level=default, n=2934, CASCADE) = 127.71 literals @ table4 p9 l66-68 c2
      literals(recovered, string, obfuscator-io, eth150k, pop=Samples, level=low, n=2934, CASCADE) = 150.05 literals @ table4 p9 l69-71 c2
      literals(recovered, string, obfuscator-io, eth150k, pop=Samples, level=medium, n=2934, CASCADE) = 1050.14 literals @ table4 p9 l72-74 c2
      literals(recovered, string, obfuscator-io, eth150k, pop=Samples, level=high, n=2934, CASCADE) = 2493.29 literals @ table4 p9 l75-77 c2
  strings(recovered, api-names, obfuscator-io, CASCADE) = shown @ abstract p1 l26-28 c1 fig3 p4 l17-49 c1 table1 p7 l31-58 c2 -- console[getString(438)] becomes console.log; API names return with the strings
    because: obfuscation(api, obfuscator-io) = string-indexed-lookup @ p1 l49-53 c2 → strings(recovered, api-names) = shown

improve(performance)
  reduce(latency(deobfuscation, string, obfuscator-io))
    latency(deobfuscation, string, obfuscator-io, eth150k, pop=Samples, n=11736, CASCADE) = 2.298 s @ table4 p9 l78-80 c2 p10 l13 c1 p2 l63-64 c2 -- mean per file; "practical throughput"
      stat: mean=2.298 n=11736
      latency(deobfuscation, string, obfuscator-io, eth150k, pop=Samples, level=default, n=2934, CASCADE) = 0.844 s @ table4 p9 l66-68 c2
      latency(deobfuscation, string, obfuscator-io, eth150k, pop=Samples, level=low, n=2934, CASCADE) = 0.893 s @ table4 p9 l69-71 c2
      latency(deobfuscation, string, obfuscator-io, eth150k, pop=Samples, level=medium, n=2934, CASCADE) = 2.364 s @ table4 p9 l72-74 c2
      latency(deobfuscation, string, obfuscator-io, eth150k, pop=Samples, level=high, n=2934, CASCADE) = 5.164 s @ table4 p9 l75-77 c2
    latency(deobfuscation, string, obfuscator-io, eth150k, CASCADE) ≤ 60 s @ p10 l4-6 c1 -- per-sample timeout; runs past it are the Table 4 failures

reduce(overhead)
  reduce(cost(llm, queries))
    cost(llm, queries, production, CASCADE[yara]) ? vs CASCADE @ §4.3 p5 l74-76 c2 p7 l67-68 c1 -- YARA pre-filter "eliminates the majority of the millions of JavaScript samples processed daily, significantly reducing query costs"; no number
      because: share(samples, obfuscator-io, daily) < 50% @ p5 l74-76 c2 p7 l67-68 c1 → queries(llm, daily) < 50% @ p7 l67-68 c1 → cost(llm, queries) = reduced
  reduce(cost(llm, tokens))
    cost(llm, tokens, deobfuscation, CASCADE) ? vs LLMonly @ §6.4 p10 l56-61 c1 -- the hybrid lets Gemini 2.5 Flash run without thinking; an LLM-only deobfuscator needs many reasoning tokens; no numbers
      because: reasoning(llm, deobfuscation) = prelude-detection-only @ p10 l61 c1 p10 l4 c2 → thinking(llm) = off @ p9 l77-78 c2 p10 l59-60 c1 → cost(llm, tokens) = reduced
  latency(llm, deobfuscation, CASCADE) ? vs LLMonly @ p10 l56-61 c1 p9 l77-80 c2 -- same argument; Flash chosen "for its lower latency and cost"

provide(reliability)
  preserve(correctness(deobfuscation, semantics))
    correctness(deobfuscation, semantics, CASCADE) ? @ p2 l63-66 c2 p4 l50-52 c2 §8 p10 l42-45 c2 -- "JSIR ensures the correctness of code transformations", "guarantees correctness"; no functional-equivalence check is reported
      because: transformations(jsir) = semantics-preserving @ p2 l63-66 c2 → errors(llm, generated-code) = avoided @ p4 l50-52 c2 → correctness(deobfuscation, semantics) = preserved
  reduce(errors(deobfuscation, hallucination))
    errors(deobfuscation, hallucination, arithmetic, CASCADE) ? vs LLMonly @ §6.4 p10 l24-33 c1 p4 l50-52 c2 -- "eliminates vast categories of potential errors caused by LLM hallucination"; not counted
      because: calculations(deobfuscation, per-file) ≥ 100 @ p10 l24-27 c1 → errors(arithmetic, single) = semantics-altering @ p10 l27-29 c1 → calculations(deobfuscation) = delegated-to-compiler @ p10 l29-31 c1 → errors(deobfuscation, hallucination) = reduced
  errors(deobfuscation, llm-only, output, Gemini[pro]) = shown @ §6.4 p10 l37-42 c1 -- a program printing "world hello" was returned as "hello world" although the thought chain had it right; attributed to training-data bias
  provide(explainability(deobfuscation))
    explainability(deobfuscation, CASCADE) ? vs LLMonly @ §6.4 p10 l34-45 c1 p4 l53-55 c2 -- the enforced workflow makes intermediate steps observable and the result explainable
  provide(verifiability(deobfuscation))
    verifiability(deobfuscation, CASCADE) ? vs LLMonly @ §6.4 p10 l46-55 c1 -- nondeterminism confined to prelude detection, so a human can check it and a correctness metric (Table 3) exists
      because: share(nondeterministic, pipeline) = prelude-detection-only @ p10 l52-53 c1 → metric(correctness, prelude-detection) = definable @ p10 l53-55 c1 → verifiability(deobfuscation) = improved

recommend(technique)
  recommend(technique(deobfuscation, llm, production))
    technique(deobfuscation, llm, production) = hybrid @ §6.4 p10 l19-23 c1 §8 p10 l46-49 c2 -- "a hybrid (LLM + compiler) is still required for reliable production use"; warrants are lessons (1)-(4)

characterize(dataset)
  characterize(dataset(eth150k, obfuscator-io))
    count(dataset, eth150k, obfuscator-io, samples, original) = 3000 @ §6.1 p9 l62-65 c2 -- randomly selected, diverse lengths
    count(dataset, eth150k, obfuscator-io, samples, per-level) = 2937 @ p9 l65-71 c2 -- Obfuscator.IO failed on 63 of the 3,000 per preset; 11,748 files in total (12,000 theoretical)
    size(dataset, eth150k, obfuscator-io, file, original) = 2.2 KB @ table2 p9 l4-8 c2 -- median; 90p 19.9, 95p 40.4, 99p 186.0 KB -- SPECFAIL:STATISTICS
      stat: median=2.2
    size(dataset, eth150k, obfuscator-io, file, level=high) = 125.8 KB @ table2 p9 l14 c2 -- median; 90p 340.4, 95p 600.7, 99p 2,642.0 KB -- SPECFAIL:STATISTICS
      stat: median=125.8
    size(dataset, eth150k, obfuscator-io, file) increasing-in level @ table2 p9 l4-14 c2 -- medians 5.8, 6.9, 28.1, 125.8 KB for default, low, medium, high
