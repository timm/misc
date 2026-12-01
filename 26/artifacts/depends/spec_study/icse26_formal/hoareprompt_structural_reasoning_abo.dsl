paper: hoareprompt_structural_reasoning_abo
title: HoarePrompt: Structural Reasoning About Program Correctness in Natural Language
venue: ICSE 2026
paper-version: arXiv 2503.19599v3 (43 pages; pages are PDF pages, lines are pdftotext -layout lines of that page, c1/c2 the column)
system: HoarePrompt
name: system CoCoClaNeL — Code Correctness Classification w.r.t. Natural Language requirements; the paper's dataset, subject of its own characterization lines
name: system HoarePrompt — classifies program correctness w.r.t. natural-language requirements: LLM extracts a natural precondition, propagates natural strongest postconditions (NSP) over the CFG, annotates key program points, then asks an LLM for a verdict
name: config nounroll — HoarePrompt (No Unroll): the whole loop's NSP inferred in one LLM query, no k-induction
name: config fullstate — pilot variant annotating every program state rather than only key points
name: term k-induction — few-shot-driven k-induction: unroll a loop k times, compute each iteration's natural Hoare triple, use the triples as few-shot examples to infer the loop's postcondition (k=3 in the experiments)
name: term nsp — natural strongest postcondition, sampled from SP(Post | Pre, C), an LLM natural Hoare triple completion model
name: baseline Vanilla — prompt asking the LLM directly whether the program meets the requirement (§B.2)
name: baseline ZeroShotCoT — Vanilla plus "think step-by-step" [30]
name: baseline Tester — LLM generates tests from the requirement (AgentCoder prompt [24]); program is correct iff it passes them
name: baseline Baseline — RQ4 code generation in a single step without refinement
name: baseline Testing — RQ4 AgentCoder pipeline with test-failure feedback
name: baseline LiveCodeBench — code-generation benchmark [26], used in Table 7 complexity comparison
name: baseline APPS — code-generation benchmark [21], used in Table 7 complexity comparison
name: benchmark cococlanel — CoCoClaNeL: 645 Codeforces problem-solution pairs from contests in the first half of 2024, labelled by Codeforces' judge
name: benchmark pilot — 140 entries randomly sampled from the same source as CoCoClaNeL, disjoint from it; used to tune k and prompts
name: benchmark kadane — Figure 1 flawed maximum-product-sublist program (indentation bug)
name: term llm — one of qwen7b (Qwen2.5-7B-Instruct), coder32b (Qwen2.5-Coder-32B-Instruct), qwen72b (Qwen2.5-72B-Instruct), llama70b (Llama3.1-70B-Instruct), gpt41 (GPT-4.1, RQ4 only)
name: term mean4 — a bare llm argument on a quantified line means the value aggregates the four LLMs (ratio of the four-LLM mean MCCs, checked against Table 3)
name: term essential — token counts excluding the hard-coded few-shot example tokens
pop: Pairs — CoCoClaNeL problem-solution pairs n=645 sampling=purposive
pop: Pilot — pilot problem-solution pairs n=140 sampling=random
pop: Problems — CoCoClaNeL problems randomly sampled for RQ4, multi-output problems excluded n=100 sampling=random
family: quality — mcc, tpr, fnr, fpr, balanced-accuracy
family: detection — success-rate, wins
family: overhead — tokens
family: generation — correct, atp
family: dataset — count, share, rating, loc, cyclomatic, halstead-volume, description-length, leakage
family: technique — technique, medium, loops, analysis, expressivity, rank, reruns, confidence, metric, verification
family: errors — categories, share, correctness

novel(technique)
  novel(medium(program-analysis, reasoning)) vs [17, 10]
    medium(program-analysis, reasoning, HoarePrompt) = natural-language vs [17, 10] @ p2 l4-6 c2 p2 l17-21 c1 p11 l19-21 c2 -- "the first program analysis approach using natural language as the medium for reasoning about program semantics", as opposed to first-order logic [17] or lattices [10]
  novel(analysis(correctness, llm)) vs [28, 34, 38]
    analysis(correctness, llm, states, HoarePrompt) = all-reachable vs [28, 34, 38] @ p2 l23-26 c1 p10 l38-41 c2 -- reasons about all reachable states at once, not individual concrete executions (NExT, CodeMind, REval)
    analysis(correctness, llm, execution, HoarePrompt) = static @ p2 l26-28 c1 p11 l21-23 c2 -- without executing the program and without failing tests
  novel(loops(summarization, llm))
    loops(summarization, llm, k-induction, HoarePrompt) = first @ p2 l7-8 c2 p2 l36-43 c1 -- "the first approach that enhances LLM's ability to summarize loops"
      loops(summarization, llm, k-induction, k=1, HoarePrompt) = shown @ fig2 p4 l6-8 p3 l30-31 c2 -- with k=1 the min_diff mistake of the non-inductive prompt persisted; k=3 fixed it

propose(technique)
  propose(technique(correctness))
    technique(correctness, natural-hoare-triple, HoarePrompt) ? @ §4 p5 l20-36 c1 fig4 p5 l6 c1
      defines: "natural Hoare triple: a Hoare triple {Pre} C {Post} whose pre- and postconditions are expressed in natural language"
      defines: "natural strongest postcondition (NSP), sampled from SP(Post | Pre, Stmt), an LLM-based natural Hoare triple completion model"
      defines: "NSP objective function: cross-entropy between predicted postconditions and the traditional strongest postconditions over the interpretations of natural preconditions (Definition 4.1)"
      note: the objective is not optimized; SP is realized by prompt engineering and in-context learning "due to budget constraints" (p5 l40-50 c2)
    technique(correctness, k-induction, HoarePrompt) ? @ §4.2 p6 l21-40 c1 fig2 p4 l6-8
      because: loops(program) = infinite-paths @ p2 l32-33 c1 → examples(few-shot, iterations) = relevant-by-construction @ p3 l24-26 c2 → technique(correctness) = k-induction
  propose(expressivity(state-description))
    expressivity(state-description, natural-language, HoarePrompt) = shown @ §2.3 p4 l27-31 c1 fig3 p4 l21-23 c1 §A.2 p14 l47-53 c2 -- NSP describes sat "in human terms, beyond formal semantics—an expressivity symbolic logic lacks"
      because: reasoning(symbolic, llm) = limited @ p3 l35-38 c2 → expressivity(state-description) = shown
      unless: guarantees(formal) = required @ p3 l38-40 c2 -- no formal correctness guarantees

improve(detection)
  increase(success-rate(bug-detection, kadane))
    success-rate(bug-detection, kadane, annotation, llm, prompts=6, HoarePrompt) ? vs annotation=none @ abstract p1 l37-40 c1 p2 l30-31 c2 p3 l16-18 c1 -- "LLMs ... often failing to detect even straightforward bugs"; annotations "significantly increase" the success rate
      because: reasoning(blocks, isolation) = compositional @ p3 l18-21 c1 → loops(semantics, local) = captured @ p3 l21-24 c1 → success-rate(bug-detection, kadane) = increased
      success-rate(bug-detection, kadane, annotation=nsp, llm=qwen7b, prompts=6, temperature=0.5, HoarePrompt) = 7/60 vs annotation=none @ table1 p2 l4-9 c1 table6 p14 l28-30 c1 -- 11.7% vs 0/60
      success-rate(bug-detection, kadane, annotation=nsp, llm=coder32b, prompts=6, temperature=0.5, HoarePrompt) = 51/60 vs annotation=none @ table1 p2 l10 c1 table6 p14 l31 c1 -- 85% vs 9/60
      success-rate(bug-detection, kadane, annotation=nsp, llm=qwen72b, prompts=6, temperature=0.5, HoarePrompt) = 51/60 vs annotation=none @ table1 p2 l11 c1 table6 p14 l32 c1 -- 85% vs 21/60
      success-rate(bug-detection, kadane, annotation=nsp, llm=llama70b, prompts=6, temperature=0.5, HoarePrompt) = 60/60 vs annotation=none @ table1 p2 l12 c1 table6 p14 l33 c1 -- 100% vs 30/60
      wins(bug-detection, kadane, annotation=nsp, llm, prompts=6, temperature, HoarePrompt) = 12/12 vs annotation=none @ table6 p14 l28-50 c1 -- annotated beats not-annotated in all 4 models x 3 temperatures; 1080 calls (p14 l19-20 c1)

improve(quality)
  increase(mcc(correctness-classification, cococlanel))
    mcc(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = +61% vs ZeroShotCoT @ abstract p1 l40-43 c1 p2 l51-54 c1 p8 l53-56 c1 p8 l60-63 c2 p11 l25-27 c2 -- ratio of four-LLM mean MCCs, 0.225 vs 0.140; "consistently outperforms the baselines"; the bare llm argument cannot say the value is a ratio of means across a condition's levels (pooled= covers measures, not conditions) -- SPECFAIL:STATISTICS
      unless: requirements(natural-language) = ambiguous @ p10 l60 c1 p10 l4-6 c2 -- real-world requirements contain ambiguities absent from competition problems
      unless: similarity(code, description) = high → errors(semantic-trust-bias) = present @ p10 l22-24 c1
      ~ unless: architecture(llm) = other-than-qwen-llama → mcc(correctness-classification) = varies @ p10 l7-11 c2 -- "different LLM architectures may yield varying results"
      mcc(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = +72% vs Vanilla @ p8 l53-57 c1 p8 l60-63 c2 p11 l25-27 c2 -- 0.225 vs 0.131
      mcc(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = +106% vs Tester @ abstract p1 l43-45 c1 p8 l44-45 c2 p8 l60-63 c2 -- 0.225 vs 0.109
      mcc(correctness-classification, cococlanel, llm=qwen7b, pop=Pairs, n=645, HoarePrompt) = 0.159 vs ZeroShotCoT @ table3 p8 l11-14 -- ZeroShotCoT 0.085, Vanilla 0.055, Tester 0.109
        mcc(correctness-classification, cococlanel, llm=qwen7b, pop=Pairs, n=645, HoarePrompt) = +87% vs ZeroShotCoT @ p8 l58-59 c1
        mcc(correctness-classification, cococlanel, llm=qwen7b, pop=Pairs, n=645, HoarePrompt) = +189.1% vs Vanilla @ table3 p8 l14 p8 l58-59 c1
      mcc(correctness-classification, cococlanel, llm=coder32b, pop=Pairs, n=645, HoarePrompt) = 0.231 vs ZeroShotCoT @ table3 p8 l16-21 -- ZeroShotCoT 0.123, Vanilla 0.137, Tester 0.096; +68.61% vs Vanilla
      mcc(correctness-classification, cococlanel, llm=qwen72b, pop=Pairs, n=645, HoarePrompt) = 0.259 vs ZeroShotCoT @ table3 p8 l23-26 -- ZeroShotCoT 0.193, Vanilla 0.169, Tester 0.131
        mcc(correctness-classification, cococlanel, llm=qwen72b, pop=Pairs, n=645, HoarePrompt) = +34% vs ZeroShotCoT @ p8 l60-61 c1
        mcc(correctness-classification, cococlanel, llm=qwen72b, pop=Pairs, n=645, HoarePrompt) = +53% vs Vanilla @ table3 p8 l26 p8 l60-61 c1
      mcc(correctness-classification, cococlanel, llm=llama70b, pop=Pairs, n=645, HoarePrompt) = 0.250 vs ZeroShotCoT @ table3 p8 l28-31 p8 l61-63 c1 -- ZeroShotCoT 0.157, Vanilla 0.161, Tester 0.099; "especially close to Qwen2.5-72b"
      mcc(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = 4/4 vs max{Vanilla, ZeroShotCoT, Tester} @ table3 p8 l11-31 p8 l60-62 c2 -- best MCC for every LLM
      mcc(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) decreasing-in model-size vs Vanilla @ p8 l57-59 c1 -- "most pronounced in smaller models"; +189% (7B), +69% (32B), +53% (72B), +55% (Llama 70B)
  increase(tpr(correctness-classification, cococlanel))
    tpr(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = +15.5% vs ZeroShotCoT @ p8 l38-40 c2
      ! tpr(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) ≈ +16.9% vs ZeroShotCoT @ table3 p8 l12-31 -- mean of Table 3 TPR rows, 0.714 vs 0.611
    tpr(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = +107.1% vs Vanilla @ p8 l39-40 c2
      ! tpr(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) ≈ +93% vs Vanilla @ table3 p8 l11-31 -- mean of Table 3 TPR rows, 0.714 vs 0.370
  reduce(fnr(correctness-classification, cococlanel))
    fnr(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) < ? vs ZeroShotCoT, Vanilla @ p8 l40-41 c2 -- "reduces the FNR compared to Zero-shot-COT and Vanilla"; no summary number
  bound(fpr(correctness-classification, cococlanel))
    fpr(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = 0.502 vs ZeroShotCoT @ p8 l41-43 c2 -- "just slightly higher" than ZeroShotCoT (0.459)
    ! fpr(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = 0.502 vs Vanilla @ p8 l42-43 c2 -- "significantly higher than Vanilla (0.254)"; a cost the bound does not cover
  characterize(tpr(correctness-classification, cococlanel))
    tpr(correctness-classification, cococlanel, llm, pop=Pairs, n=645, Tester) = 6.7% @ p8 l45-47 c2 table3 p8 l13-30 -- "frequent misclassifications of correct programs"
      because: oracles(tests, llm) = incorrect @ p8 l47-49 c2 → share(programs, failing-test) > 90% @ p8 l52-54 c2 → tpr(correctness-classification, cococlanel) = low
      count(tests, per-program, llm, Tester) ∈ [12.72, 27.81] tests @ table4 p9 l4-14 c1 p8 l49-50 c2 -- text says 13–28
      share(programs, zero-pass, llm, Tester) ∈ [15.14, 25.34]% @ table4 p9 l11-14 c1 p8 l51 c2
      share(programs, zero-fail, llm, Tester) ∈ [3.13, 8.19]% @ table4 p9 l11-14 c1 p8 l52 c2
      share(programs, marked-incorrect, llm, Tester) > 90% @ p8 l52-55 c2 -- "including the vast majority of correct programs"; affects all model sizes
    because: assertions(tests, llm, complex-requirements) = incorrect @ p1 l34-37 c2 p11 l33-35 c1 → oracles(tests, llm) = incorrect @ p8 l47-49 c2 → tpr(correctness-classification, cococlanel) = low
  increase(mcc(correctness-classification, cococlanel, k-induction))
    mcc(correctness-classification, cococlanel, k-induction, llm, pop=Pairs, n=645, HoarePrompt) = +25.7% vs HoarePrompt[nounroll] @ abstract p1 l45-46 c1 p2 l55-56 c1 §5.4 p9 l27-30 c1 p9 l35-37 c1 p11 l28-30 c2 -- abstract and conclusion round to 26%; "enhances classification performance across all models"
      because: loops(program) = infinite-paths @ p9 l17-19 c1 → loops(summarization, nounroll) = incorrect @ p2 l33-36 c1 → mcc(correctness-classification, cococlanel, k-induction) = increased
      mcc(correctness-classification, cococlanel, k-induction, llm=qwen7b, pop=Pairs, n=645, HoarePrompt) = +33.6% vs HoarePrompt[nounroll] @ p9 l30-31 c1 table3 p8 l14-15 -- 0.159 vs 0.119
      mcc(correctness-classification, cococlanel, k-induction, llm=coder32b, pop=Pairs, n=645, HoarePrompt) = +45.3% vs HoarePrompt[nounroll] @ p9 l31 c1 table3 p8 l21-22 -- 0.231 vs 0.158
      mcc(correctness-classification, cococlanel, k-induction, llm=qwen72b, pop=Pairs, n=645, HoarePrompt) = +12.1% vs HoarePrompt[nounroll] @ p9 l31 c1 table3 p8 l26-27 -- 0.259 vs 0.231; the text labels this model "Qwen2.5-32B"
      mcc(correctness-classification, cococlanel, k-induction, llm=llama70b, pop=Pairs, n=645, HoarePrompt) = +19.6% vs HoarePrompt[nounroll] @ p9 l32 c1 table3 p8 l31-32 -- 0.250 vs 0.209
  increase(mcc(correctness-classification, cococlanel, nounroll))
    mcc(correctness-classification, cococlanel, nounroll, llm, pop=Pairs, n=645, HoarePrompt[nounroll]) = +27.8% vs ZeroShotCoT @ p9 l22-25 c2 p11 l30-33 c2 -- "the top performing approach" among baselines; conclusion rounds to 28%
  increase(mcc(correctness-classification, pilot, annotation))
    mcc(correctness-classification, pilot, annotation=sparse, HoarePrompt) = +62% vs ZeroShotCoT @ p8 l38-44 c1 -- annotations only after loops, branches, returns, prints and try-catch blocks
      ~ because: annotations(program-points) = key-transitions-only @ p8 l43-44 c1 → focus(llm) = preserved → mcc(correctness-classification, pilot, annotation) = increased
    mcc(correctness-classification, pilot, annotation=full, HoarePrompt[fullstate]) = +19.7% vs ZeroShotCoT @ p8 l41-43 c1 -- "we hypothesize that excessive detail dilutes focus"

characterize(rank)
  characterize(rank(correctness-classification, cococlanel))
    rank(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = 1 @ p8 l60-63 c2 table3 p8 l11-32 -- of five classifiers, for every LLM
    rank(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt[nounroll]) = 2 @ p9 l32-33 c1 p9 l34-36 c2 table3 p8 l11-32 -- "second-best result among the studied classifiers"

explain(quality)
  explain(mcc(correctness-classification, pilot))
    mcc(correctness-classification, pilot, k, llm=llama70b, pop=Pilot, n=140, HoarePrompt) peaks-at k=3 @ §5.2 table2 p7 l4-11 c2 p7 l53-58 c2 p3 l31-32 c2 -- 0.211, 0.228, 0.262, 0.231 for k = 0, 1, 3, 5; "Higher k increase token usage while degrading the quality"
      mcc(correctness-classification, pilot, k=3, llm=llama70b, pop=Pilot, n=140, HoarePrompt) = 0.262 @ table2 p7 l10 c2
      mcc(correctness-classification, pilot, k=3, llm=llama70b, pop=Pilot, n=140, HoarePrompt) = +24.2% vs k=0 @ table2 p7 l8-10 c2 -- 0.262 vs 0.211, computed from Table 2
    mcc(correctness-classification, pilot, k, llm=llama70b, pop=Pilot, n=140, HoarePrompt) ≥ +23.7% vs max{Vanilla, ZeroShotCoT, Tester} @ p7 l58-59 c2 -- "no matter the choice of k HoarePrompt outperforms the baseline classifiers by at least 23.7%"; the bare k must read "for every k", but bare llm elsewhere reads "averaged over" -- SPECFAIL:OTHER

explain(overhead)
  explain(tokens(correctness-classification, pilot))
    tokens(correctness-classification, pilot, k, llm=llama70b, pop=Pilot, n=140, HoarePrompt) increasing-in k @ table2 p7 l7-11 c2 -- 1.00, 3.02, 11.29, 24.53x of k=0
      tokens(correctness-classification, pilot, k=3, llm=llama70b, pop=Pilot, n=140, HoarePrompt) = 11.29× vs k=0 @ table2 p7 l10 c2
      tokens(correctness-classification, pilot, k=5, llm=llama70b, pop=Pilot, n=140, HoarePrompt) = 24.53× vs k=0 @ table2 p7 l11 c2

characterize(tokens)
  characterize(tokens(correctness-classification, cococlanel))
    tokens(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = 85.9× vs Vanilla @ §5.5 p9 l55-56 c1 -- "at the expense of a higher token use" (p2 l51-52 c1)
      because: examples(few-shot, hard-coded) = resent-per-query @ p9 l46-51 c1 → tokens(correctness-classification, cococlanel) = increased
      ~ unless: training(llm, fine-tuning) = applied → tokens(few-shot, examples) = 0 @ p9 l50-52 c1 p8 l35 -- "in principle, they can be eliminated via fine-tuning"
      tokens(correctness-classification, cococlanel, essential, llm, pop=Pairs, n=645, HoarePrompt) = 51× vs Vanilla @ p9 l56 c1
    tokens(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = 64.1× vs ZeroShotCoT @ p9 l56-57 c1 p9 l29-33 c2 -- RQ3 box rounds to 64
      tokens(correctness-classification, cococlanel, essential, llm, pop=Pairs, n=645, HoarePrompt) = 38.6× vs ZeroShotCoT @ p9 l57-58 c1 p9 l30-31 c2 -- RQ3 box rounds to 39
    tokens(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = 40.8× vs Tester @ p9 l58-59 c1
      tokens(correctness-classification, cococlanel, essential, llm, pop=Pairs, n=645, HoarePrompt) = 24.6× vs Tester @ p9 l58-59 c1
    tokens(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt) = 10.9× vs HoarePrompt[nounroll] @ p9 l16-19 c2 -- "a key reason for the increased token usage is our inductive reasoning algorithm"
      tokens(correctness-classification, cococlanel, essential, llm, pop=Pairs, n=645, HoarePrompt) = 8.6× vs HoarePrompt[nounroll] @ p9 l18-19 c2
      tokens(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt[nounroll]) = -90% vs HoarePrompt @ p9 l25 c2 p9 l35-36 c2 p11 l32-33 c2
      tokens(correctness-classification, cococlanel, llm, pop=Pairs, n=645, HoarePrompt[nounroll]) = 6.4× vs ZeroShotCoT @ p9 l26-27 c2 -- 4.5× excluding non-essential tokens
    tokens(correctness-classification, cococlanel, llm=qwen7b, pop=Pairs, n=645, HoarePrompt) = 237.1 M vs ZeroShotCoT @ table3 p8 l12-14 -- 125.9 M essential; ZeroShotCoT 3.4 M; largest of the four LLMs

recommend(technique)
  recommend(technique(correctness-classification))
    technique(correctness-classification, priority=accuracy) = k-induction @ p9 l19-21 c2 -- "more suitable for situations when classification accuracy is prioritized over cost"
    technique(correctness-classification, priority=cost) = nounroll @ p9 l22-27 c2 p9 l33-36 c2 p11 l30-33 c2 -- "a practical trade-off between classification quality and cost"
  recommend(metric(classification, binary))
    metric(classification, binary, correctness) = mcc vs [9] @ p7 l15-18 c2 §A.8 p17 l13-29 -- more reliable than F1; ROC AUC can be misleadingly high
      because: metric(mcc, confusion-matrix) = all-four-cells @ p7 l15-16 c2 p17 l13-16 → metric(classification, binary) = mcc
      artifact: cite [9] = MCC should replace ROC AUC as the standard binary classification metric

improve(generation)
  increase(correct(codegen, cococlanel))
    correct(codegen, cococlanel, feedback, llm, pop=Problems, n=100, HoarePrompt) = +12.7% vs Testing @ p2 l56-59 c1 §5.6 table5 p9 l4-13 c2 -- pooled over Llama3.1-70B and GPT-4.1: 80 vs 71 solved
      because: judgments(correctness, nsp) = replace-test-failures @ p9 l41-43 c2 → oracles(tests, llm) = not-needed → correct(codegen, cococlanel) = increased
      correct(codegen, cococlanel, feedback, llm, pop=Problems, n=100, HoarePrompt) ∈ [12, 14]% vs Testing @ p10 l8-10 c1 -- RQ4 box: "increasing the number of solved problems by 12–14%"
      correct(codegen, cococlanel, feedback, llm=llama70b, pop=Problems, n=100, HoarePrompt) = 33% vs Testing @ table5 p9 l11-13 c2 -- Testing 29%, Baseline 30%
        correct(codegen, cococlanel, feedback, llm=llama70b, pop=Problems, n=100, Testing) = 29% vs Baseline @ table5 p9 l12-13 c2 p9 l53-56 c2 -- "the testing-based variant occasionally regressed due to incorrect oracles"
          because: oracles(tests, llm) = incorrect @ §A.6 p16 l66-69 c2 → corrections(code, llm) = misguided @ p16 l9-20 c2 → correct(codegen, cococlanel) = decreased
      correct(codegen, cococlanel, feedback, llm=gpt41, pop=Problems, n=100, HoarePrompt) = 47% vs Testing @ table5 p9 l11-13 c2 p10 l5-6 c1 -- Testing 42%, Baseline 37%; "the highest correct rate"
      ~ correct(codegen, cococlanel, feedback, llm, pop=Problems, n=100, Testing) increasing-in model-capability vs Baseline @ p9 l59 c2 p10 l4-5 c1 -- "suggesting that test-driven refinement benefits from stronger models"; two models
      correct(codegen, cococlanel, feedback, llm, pop=Problems, n=100, HoarePrompt) = 2/2 vs max{Testing, Baseline} @ table5 p9 l11-13 c2 p9 l55-57 c2 -- "consistently improved both metrics, highlighting its robustness"
    correct(codegen, cococlanel, feedback, llm, pop=Problems, n=100, HoarePrompt) = +19.4% vs Baseline @ p2 l56-59 c1 -- pooled: 80 vs 67 solved
  increase(atp(codegen, cococlanel))
    atp(codegen, cococlanel, feedback, llm=llama70b, pop=Problems, n=100, HoarePrompt) = 57.98% vs Testing @ table5 p9 l11-13 c2 -- Testing 54.89%, Baseline 56.34%
    atp(codegen, cococlanel, feedback, llm=gpt41, pop=Problems, n=100, HoarePrompt) = 69.55% vs Testing @ table5 p9 l11-13 c2 p10 l6 c1 -- Testing 69.53%, Baseline 62.03%; "best ATP"

characterize(errors)
  characterize(categories(misclassification, cococlanel))
    categories(misclassification, cococlanel, HoarePrompt) = {missing-edge-case, oversimplified-annotations, incorrect-loop-generalization, semantic-trust-bias, interprocedural-failures, variable-scope-shadowing, description-code-misalignment} @ §5.7 p10 l14-31 c1 -- manual audit of misclassifications; coded: needs n=number and the audited count is not reported -- SPECFAIL:EVIDENCE-KIND
      share(misclassification, description-code-misalignment, cococlanel, HoarePrompt) = rare @ p10 l29-31 c1
    categories(misclassification, false-negatives, cococlanel, Tester) = {misread-semantics, output-computation-failure, multiple-valid-answers, insufficient-coverage} @ p10 l32-38 c1 -- four categories of Tester false negatives from a manual audit; the percentages have no denominator and coded: needs n=number -- SPECFAIL:EVIDENCE-KIND
      share(misclassification, false-negatives, output-computation-failure, cococlanel, Tester) = 58% @ p10 l34-35 c1 -- logic described correctly, numerical results wrong
      share(misclassification, false-negatives, multiple-valid-answers, cococlanel, Tester) = 21% @ p10 l36-37 c1 §A.5 fig11 p16 l5-6 c1
      share(misclassification, false-negatives, misread-semantics, cococlanel, Tester) = 19% @ p10 l33 c1
      share(misclassification, false-negatives, insufficient-coverage, cococlanel, Tester) = 2% @ p10 l38 c1
  characterize(correctness(classification, example))
    correctness(classification, example, fig7, HoarePrompt) = shown vs Vanilla, Tester @ fig7 p11 l6-7 p10 l39-44 c1 -- Vanilla misreads min(a[i],b[i]); Tester predicts a wrong output; annotations make the purpose of c explicit
      because: annotations(variable, purpose) = explicit @ p10 l42-44 c1 → correctness(classification, example) = shown
      artifact: cite [18] = LLMs struggle to directly compute nontrivial results

propose(dataset)
  propose(dataset(correctness-classification))
    count(dataset, correctness-classification, pairs, CoCoClaNeL) = 645 @ p2 l44-47 c1 p7 l36-42 c2 -- Codeforces contests of the first half of 2024
      artifact: oracle codeforces-judge (producers=1 kind=test-suite)
      note: correct/incorrect labels come from Codeforces' internal testing system
      share(dataset, correctness-classification, pairs, incorrect, CoCoClaNeL) = 322/645 @ p7 l41-42 c2 -- 49.9%
      ~ assume: mistakes(submission, preceding-correct) = subtle @ p7 l46-49 c2 -- "hypothesizing that these would likely contain nuanced mistakes"
    leakage(dataset, correctness-classification, llm, CoCoClaNeL) = none @ p2 l47-50 c1 p7 l31-34 c2 p7 l42-43 c2 p10 l55-57 c1
      because: date(problems, release) ≥ 2024 @ p7 l42-43 c2 → memorization(llm, solutions) = none @ p7 l32-34 c2 → leakage(dataset, correctness-classification, llm) = none
      assume: date(llm, training-cutoff) < 2024 -- "after the cut-off data of many SOTA LLMs"; not checked for the four evaluated models
    rating(dataset, correctness-classification, pairs, CoCoClaNeL) = 1206 @ §A.3 fig10 p15 l12-14 c1 -- average Codeforces rating
      share(participants, codeforces, rating=1206, challenged) ≈ 60% @ p15 l14-19 c1
        artifact: cite [42] = a 1206-rated problem is solved first-try with <50% probability by about 60% of participants
      count(llms, rating-above-1206) = 2/33 @ p15 l19-21 c1 -- "difficult for LLMs to simply retrieve"
        artifact: cite [42] = only 2 of 33 tested LLMs are rated above 1206
    count(dataset, correctness-classification, pairs, CoCoClaNeL) decreasing-in rating @ fig10 p14 l35-40 c2 p15 l23-27 c1
      because: solvers(problem) decreasing-in rating @ p15 l27-30 c1 → submissions(sampled) decreasing-in rating @ p15 l30-33 c1 → count(dataset, correctness-classification, pairs) decreasing-in rating
  characterize(dataset(complexity))
    loc(complexity, program, CoCoClaNeL) = 25.1 LoC @ table7 p15 l55-57 c1
    loc(complexity, program, LiveCodeBench) = 9.95 LoC @ table7 p15 l59 c1
    loc(complexity, program, APPS) = 24.03 LoC @ table7 p15 l61 c1
    cyclomatic(complexity, program, CoCoClaNeL) = 7.77 @ table7 p15 l57 c1 p15 l63-67 c1 -- "Higher CC, HD, and HV values indicate more complex programs"
    cyclomatic(complexity, program, LiveCodeBench) = 4.18 @ table7 p15 l59 c1
    cyclomatic(complexity, program, APPS) = 7.63 @ table7 p15 l61 c1
    halstead-volume(complexity, program, CoCoClaNeL) = 1063.2 @ table7 p15 l57 c1
    halstead-volume(complexity, program, LiveCodeBench) = 416.2 @ table7 p15 l59 c1
    halstead-volume(complexity, program, APPS) = 1103.6 @ table7 p15 l61 c1 -- APPS above CoCoClaNeL on HV (and HD 34.12 vs 28.8)
    description-length(complexity, problem, CoCoClaNeL) = 2156.83 @ table7 p15 l57 c1
    description-length(complexity, problem, LiveCodeBench) = 42.35 @ table7 p15 l59 c1
    description-length(complexity, problem, APPS) = 1416.06 @ table7 p15 l61 c1

characterize(technique)
  characterize(technique(experiment))
    reruns(experiment, cococlanel, pop=Pairs, n=645) = 3 @ p7 l21-26 c2 §A.4 p15 l35-42 c2 p10 l48-52 c1 -- "the current methodology provides high-confidence evaluations"
      stat: n=645 margin=0.01 level=0.98
      artifact: cite [41] = rerun framework for LLM non-determinism
      artifact: cite [54] = Avg-Conf confidence-weighted aggregation
    confidence(experiment, llm, mean) = 0.963 @ p15 l37 c2 -- the P in R = Z^2 P(1-P) / (X eps^2)

characterize(correctness)
  characterize(correctness(verification, llm-assisted))
    correctness(verification, llm-assisted, contracts, ada-spark) = 50.7% @ p10 l58-60 c2 -- Marmaragan; "limited scalability"
      artifact: cite [11] = Marmaragan achieves 50.7% correctness in generated Ada/SPARK contracts
    correctness(verification, llm-assisted, postconditions, verifiable) = 77% @ p10 l60 c2 p11 l9-10 c1 -- Endres et al., "even with optimized prompting"
      artifact: cite [16] = only 77% of LLM-generated postconditions were verifiable

enable(verification)
  enable(verification(automated))
    ~ verification(automated, informal-proofs, HoarePrompt) ? @ p11 l19-22 c1 -- "suggesting HoarePrompt could serve as a foundation for automated verification"
      artifact: cite [27] = formal proofs mirror informal reasoning
