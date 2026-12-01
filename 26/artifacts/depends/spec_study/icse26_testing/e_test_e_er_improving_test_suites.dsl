paper: e_test_e_er_improving_test_suites
title: E-Test: E'er-Improving Test Suites
venue: ICSE 2026, Rio de Janeiro (icse26_testing set; test-suite evolution)
paper-version: arXiv 2510.19860v1, 21 Oct 2025 (13 pp., two-column; loci are pdftotext -layout lines of this PDF, not of the camera-ready)
system: ETest
family: cost — tokens, retries
family: dataset — count, effort, share
family: contribution — taxonomy, definition, dataset
pop: Scenarios — execution scenarios ⟨In, M, T⟩: 1,825 from Defects4J (669 reproduced bugs) plus 150 from four GitHub projects (50 bugs); 719 error-prone, 719 need-test, 537 already-tested n=1975
pop: Bugs — Defects4J bugs with an accessible trigger test, the RQ5 ground truth n=673
name: system ETest — GPT-3.5 Turbo fine-tuned on 5% of the Defects4J scenarios (balanced), queried with the five-question prompt and classified by the Voter; temperature 2.0
name: config rag — Retrieval-Augmented Generation: LlamaIndex indices of the whole code base and tests (text-embedding-ada-002) added to the prompt
name: config 3shot — few-shot learning, one labelled scenario per class prepended to the prompt
name: config 6shot — few-shot learning, two labelled scenarios per class
name: config 9shot — few-shot learning, three labelled scenarios per class
name: baseline Random — random classifier, equal class probability, scikit-learn, ten independent runs
name: baseline FASTpp — FAST++ [14], Cruciani et al.: TF-IDF + K-means test-suite reduction, classes read off the inverse prioritisation order
name: baseline FieldReady — field-ready testing [22], Gazzola et al., trigger 1.4%; selected scenarios = error-prone, others = already-tested; cannot say need-test
name: baseline Coverage — direct computation: execute the scenario and measure the branch-coverage increment over the suite
name: baseline GPT35Turbo — vanilla GPT-3.5 Turbo (OpenAI API), the model E-Test fine-tunes
name: baseline GPT4Turbo — vanilla GPT-4 Turbo (OpenAI API)
name: baseline GPT4o — vanilla GPT-4o (OpenAI API)
name: baseline Llama3 — Llama3 family via Ollama on the authors' A100 cluster; size as config
name: baseline DeepseekR1 — DeepSeek R1 family via Ollama; size as config
name: config 1b — 1B parameters
name: config 3b — 3B parameters
name: config 8b — 8B parameters
name: config 70b — 70B parameters
name: config 1.5b — 1.5B parameters
name: config 7b — 7B parameters
name: config 14b — 14B parameters
name: config 32b — 32B parameters
name: benchmark defects4j — Defects4J bugs [30], 17 projects; 669 reproduced for the dataset, 673 with trigger tests for RQ5
name: benchmark github — 50 reproducible bugs from Spring Boot, ShardingSphere, Dolphinscheduler, Micrometer (issues after 2020-01-01, ≥5 comments)
name: term scenario — ⟨In, M, T⟩: an input, a method with its context data, and the suite for the method
name: term already-tested — In is equivalent (same partition) to a test in T
name: term need-test — In equivalent to no test in T and M succeeds
name: term error-prone — In equivalent to no test in T and M fails
name: term not-yet-tested — need-test ∪ error-prone; the two classes that matter for testing
name: term total — Total Avg. F1: mean of the three per-class F1-scores
name: term queries — the five yes/no questions Q1–Q5 (similar, cover, differently, correct, reveal) the Voter combines by Table 2
note: The paper reports no statistical test anywhere; "significantly" (abstract, RQ2 and RQ3 findings) is informal. Every number is a mean of three runs (p6 l17-21).
note: Loci index the arXiv v1 PDF named in paper-version:; the ICSE camera-ready will re-flow pages and lines.

# ---- Contributions offered, not measured (v1.1 propose)
propose(contribution)
  propose(taxonomy(scenarios))
    taxonomy(scenarios, ETest) ∈ {already-tested, need-test, error-prone} @ §2 p2 l6-14 p3 l4-22 -- relative to a suite T: In in the same partition as a test in T; not, and M succeeds; not, and M fails
  propose(definition(eer-improving-test-suite))
    definition(eer-improving-test-suite) ? @ abstract §1 §5 p1 l47-51 p2 l53-56 p2 l23-26 p11 l24-32 -- a suite that grows automatically from scenarios that become available during the software lifetime, notably production monitoring; the "novel viewpoint" contribution
  propose(dataset(scenarios))
    count(scenarios, dataset, n=1975) = 1975 @ abstract §2.2 p1 l39 p2 l8-11 p4 l50-54 -- 1,825 from Defects4J plus 150 mined from GitHub
      count(scenarios, dataset, error-prone) = 719 @ p5 l25-29 p5 l46 -- 669 reproduced Defects4J bugs plus 50 GitHub bugs; 166 further bugs discarded for exceeding the context limit (footnote 8, p5 l70)
      count(scenarios, dataset, need-test) = 719 @ p5 l29-39 p5 l46 -- the error-prone scenarios re-run on the repaired method: missing by construction, no longer failing
      count(scenarios, dataset, already-tested) = 537 @ p5 l40-47 -- EvoSuite inputs not in T, succeeding, adding no branch coverage, on the buggy M
      count(scenarios, dataset, github) = 150 @ p4 l51-52 p5 l21-23 -- 50 non-trivial reproducible bugs from four highly-starred projects (Table 1)
    effort(scenarios, dataset, construction) = 180 person-hour @ p4 l52-53

# ---- Classification quality (RQ1, RQ2)
improve(quality)
  increase(f1(classification, scenarios))
    f1(classification, scenarios, total, n=1975, ETest) = 0.55 @ abstract §3.1 §3.2 table3 fig4 p1 l45 p2 l41-42 p7 l37 p8 l13-17 p9 l47-60 -- Total Avg. F1, mean of three runs, ± 0.01; fine-tuned GPT-3.5 Turbo at temperature 2 -- SPECFAIL:STATISTICS
      stat: n=3
      note: ± 0.01 is the spread over three repetitions; stat: has no item for a dispersion that is not a CI, and n=3 here is repetitions, not scenarios.
      f1(classification, scenarios, total, ETest) > 0.39 vs Llama3[8b,rag], FASTpp, Random, FieldReady @ abstract p1 l41-45 p9 l55-60 -- "significantly better than state-of-the-art": best of the rest 0.39 (Llama3 8B with RAG), 0.34 (FAST++), 0.33 (random), 0.30 (field-ready); no test
        note: The abstract (p1 l44-45) calls 0.39 the best "vanilla LLM"; in Table 3 that row is Llama3 8B with RAG, and the best vanilla row is Deepseek R1 14B at 0.34.
        unless: f1(classification, scenarios, total) increasing-in training-contamination @ §3.6 p11 l17-24 | Defects4J is likely in the LLMs' training set; the 150 GitHub scenarios mitigate it but are not reported separately
      f1(classification, scenarios, total, ETest) = +61.8 % vs FASTpp @ abstract §3.2 p2 l45-48 p8 l64-65 p9 l62-65 -- relative, 0.55 over 0.34; the RQ2 text (p8 l64-65, p9 l43-44) quotes E-Test as 54%, Table 3 says 0.55
      f1(classification, scenarios, total, ETest) = +83.3 % vs FieldReady @ abstract §3.2 p2 l45-48 p9 l43-45 p9 l62-65 -- relative, 0.55 over 0.30
      f1(classification, scenarios, total, ETest) = +66.6 % vs Random @ §3.1 p8 l63-65 -- relative, 0.55 over 0.33
      f1(classification, scenarios, total, ETest) = +80 % vs GPT35Turbo @ §3.1 table3 p7 l20 p7 l37 p8 l54-60 -- the fine-tuning gain: relative, 0.30 → 0.55
      f1(classification, scenarios, total, ETest[rag]) = 0.50 @ table3 p7 l39 p8 l66-71 -- E-Test with RAG; lower total than E-Test (0.55): "the relatively small impact of RAG"
    f1(classification, scenarios, already-tested, ETest) = 0.78 @ table3 p7 l37 p8 l70-76 -- best already-tested F1 in the table; "E-Test can indeed largely improve the test suite without a combinatorial explosion"
      f1(classification, scenarios, already-tested, ETest) = +0.63 vs GPT35Turbo @ p8 l58-60 -- the paper writes "+63%": an absolute gain, 0.15 → 0.78, beside the relative "80%" of the previous sentence
      f1(classification, scenarios, already-tested, ETest) > 2× vs Random @ p8 l72-74 -- "more than double than both the random classifier and all LLMs": 0.78 over 0.35
      ! f1(classification, scenarios, already-tested, ETest) = 1.8× vs Llama3[1b] @ table3 p7 l10 p7 l37 p8 l72-74 -- the best vanilla already-tested F1 is Llama3 1B at 0.43; 0.78/0.43 is not "more than double"
    f1(classification, scenarios, error-prone, ETest) = 0.53 @ table3 p7 l37 p8 l70-71 p8 l74-75 -- best error-prone F1
      f1(classification, scenarios, error-prone, ETest) = +0.25 vs GPT35Turbo @ p8 l58-60 -- written "+25%": absolute, 0.28 → 0.53
    f1(classification, scenarios, need-test, ETest[rag]) = 0.56 @ table3 p7 l39 p8 l68-70 -- E-Test with RAG is best for need-test
    ! f1(classification, scenarios, need-test, ETest) = -0.12 vs GPT35Turbo @ table3 p7 l20 p7 l37 p8 l60-63 -- fine-tuning drops need-test F1 0.46 → 0.34, "an acceptable consequence of the improved alignments" for the other classes
    f1(classification, scenarios, not-yet-tested, ETest[rag]) = 0.53 @ table3 p7 l39 p8 l68-69 -- average F1 over need-test and error-prone; E-Test without RAG 0.43
    f1(classification, scenarios, total, Llama3[8b,rag]) = +0.07 vs Llama3[8b] @ §3.1 table3 p7 l12 p7 l26 p7 l76-79 -- RAG's best case, 0.32 → 0.39; "RAG only marginally improves the results"
      because: share(scenarios, suite-over-16k-tokens) = 6.6 % @ p7 l77-80 → share(scenarios, rag-useful) = 6.6 % → f1(classification, scenarios, total) = +0.07
      unless: f1(classification, scenarios, total) ≥ +12 % @ fig3 p8 l48-53 | test suite larger than 16K tokens
    f1(classification, scenarios, total, suite=large, rag) ≥ +12 % vs Llama3, GPT35Turbo, GPT4Turbo @ fig3 p7 l42-71 p8 l48-53 -- scenarios whose suite exceeds 16K tokens only; each model with RAG against itself without; "the relevance of RAG to scale up"; figure-only values -- SPECFAIL:OTHER
      note: The GPT-4 Turbo RAG runs were stopped early as "extremely expensive" (p7 l74-77); the paper says its RAG results "may underestimate the contribution of RAG" (p8 l48).
  increase(precision(classification, scenarios))
    precision(classification, scenarios, total, ETest) = 0.55 @ §1 p2 l41-42 table3 p7 l37 -- mean of the three per-class precisions 0.67, 0.49, 0.49
    ! precision(classification, scenarios, need-test, ETest) = +0.22 vs FASTpp @ table3 p7 l33 p7 l37 p8 l61-63 -- FAST++ 0.27; E-Test beats FAST++ "for all indexes but for the recall of need-test"
  increase(recall(classification, scenarios))
    recall(classification, scenarios, total, ETest) = 0.59 @ §1 p2 l41-42 table3 p7 l37 -- mean of 0.94, 0.26, 0.58
    ! recall(classification, scenarios, need-test, ETest) = -0.01 vs FASTpp @ table3 p7 l33 p7 l37 p8 l61-63 -- the one index where FAST++ wins: Table 3 gives 0.27 vs 0.26, the text says "57% over 54%", numbers that appear nowhere in the table
    ! recall(classification, scenarios, already-tested, ETest) = -0.06 vs FieldReady @ table3 p7 l35 p7 l37 p9 l29-39 -- field-ready misses no already-tested scenario (recall 1.00) against E-Test's 0.94, "only slightly worse"; the text (p9 l30) calls this index "the recall of need-test", where Table 3 gives field-ready 0.00
      because: trigger(field-ready, selection) = 1.4 % @ p8 l72 p9 l32-34 → share(scenarios, selected, error-prone) ≈ 0 → recall(classification, scenarios, already-tested) = 1.00

explain(quality)
  explain(f1(classification, scenarios))
    f1(classification, scenarios) depends-on llm @ §3.1 table3 p7 l4-39 p8 l43-47 -- RQ1 finding: "the LLM does have an impact on E-Test"; twelve vanilla models span 0.24–0.34 total F1, E-Test 0.55
      f1(classification, scenarios, total, {Llama3, DeepseekR1, GPT35Turbo, GPT4Turbo, GPT4o}) ≤ +0.01 vs Random @ §3.1 table3 p7 l10-22 p7 l31 p7 l56-69 -- twelve vanilla LLMs, total F1 0.24–0.34 against 0.33: "do not significantly improve over the random classifier"; only Deepseek R1 14B is above it, by 0.01 ("+1%"); no test
      f1(classification, scenarios, already-tested, {Llama3, DeepseekR1}) ≥ +0.02 vs Random @ p7 l57-60 table3 p7 l10 p7 l17 -- only Llama3 1B (0.43, +0.08) and Deepseek R1 14B (0.37, +0.02) beat random (0.35) on already-tested
      f1(classification, scenarios, not-yet-tested, {Llama3, GPT35Turbo}) = 0.37 @ p7 l69-71 table3 p7 l12 p7 l20 -- Llama3 8B and GPT-3.5 Turbo "perform equally well" on not-yet-tested
    f1(classification, scenarios, total, DeepseekR1) decreasing-in size @ §3.1 fig4 p8 l4-24 p8 l23-34 -- inverse scaling: smaller models beat 70B "for all temperatures"; the 14B model peaks at 0.34 ± 0.01 (T = 0.75) against 0.28 ± 0.05 for 70B (T = 2)
      f1(classification, scenarios, total, temperature=0.75, DeepseekR1[14b]) = 0.34 @ fig4 table3 p7 l17 p8 l25-28
      f1(classification, scenarios, total, temperature=2, DeepseekR1[70b]) = 0.28 @ fig4 p8 l28-30 -- Table 3 (T = 0.75) reports 0.25
      because: share(training-set, already-tested) > share(training-set, not-yet-tested) @ p8 l35-41 → imitation(llm, unwanted) increasing-in size → f1(classification, scenarios, total) decreasing-in size
      assume: share(training-set, already-tested) > share(training-set, not-yet-tested)
      note: "We argue that the results may depend on the frequencies of the types of test cases in the training set" [40]: the mechanism is conjectured, not measured.
    f1(classification, scenarios, total, Llama3) decreasing-in size @ §3.1 fig4 p8 l26-42 p8 l30-34 -- Llama3 8B peaks at 0.32 ± 0.00 (T = 0.75) against 0.25 ± 0.00 for 70B (T = 2)
      f1(classification, scenarios, total, temperature=0.75, Llama3[8b]) = 0.32 @ fig4 table3 p7 l12 p8 l30-33
      f1(classification, scenarios, total, temperature=2, Llama3[70b]) = 0.25 @ fig4 table3 p7 l13 p8 l33-34
    temperature(prompt, ETest) no-effect-on f1 @ §3.1 fig4 p6 l11-15 p8 l17-22 -- "stable performance": 0.52 ± 0.03 across T ∈ {0, 0.75, 1.5, 2}, best 0.55 at T = 2; no test -- SPECFAIL:CONDITION-RULE
      stat: n=3
      f1(classification, scenarios, total, temperature=2, ETest) = 0.55 @ fig4 p8 l13-17 p6 l11-15 -- the temperature used everywhere else
    shots(prompt, GPT4Turbo) no-effect-on f1 @ §3.1 table3 p7 l21-25 p7 l72-75 -- few-shot learning "does not improve the results": total F1 0.24 vanilla, 0.26 / 0.24 / 0.23 with 3 / 6 / 9 shots; abandoned; no test -- SPECFAIL:CONDITION-RULE
      f1(classification, scenarios, total, GPT4Turbo[3shot]) = 0.26 @ table3 p7 l23
      f1(classification, scenarios, total, GPT4Turbo[6shot]) = 0.24 @ table3 p7 l24
      f1(classification, scenarios, total, GPT4Turbo[9shot]) = 0.23 @ table3 p7 l25
    f1(classification, scenarios, total, ETest) depends-on queries @ §3.3 fig5 p9 l4-25 p9 l67-86 p9 l4-12 -- RQ3: which subset of Q1–Q5 is in the prompt "significantly" changes the F1; no test
      f1(classification, scenarios, total, queries=all, ETest) > 0.48 @ fig5 p9 l4-5 p9 l82-86 p9 l6-12 -- 0.55 with all five queries against the best three-query subsets (1-3-5, 1-4-5) at 0.48
        assume: interpretability(query-terms, llm) increasing-in stackoverflow-frequency @ §2.1 p4 l13-24
      f1(classification, scenarios, total, queries=three, ETest) ∈ [0.25, 0.48] @ fig5 p9 l4-9 p9 l15-18 -- the ten three-query subsets; "nonevent performance of different combinations of three queries, due to the different dependencies among queries"
      f1(classification, scenarios, total, queries=single, ETest) = 0.27 @ fig5 p9 l5 p9 l71-76 -- one generic "answer 1, 2 or 3" query
      ! f1(classification, scenarios, total, queries=three, ETest) < 0.27 @ fig5 p9 l4-9 p9 l4-5 -- 1-3-4, 2-4-5 and 3-4-5 score 0.25, below the single query: "three queries only do not always perform better than a single query"

# ---- Efficiency (RQ4)
improve(performance)
  reduce(latency(classification))
    latency(classification, scenario, {ETest, GPT35Turbo, GPT4Turbo, Llama3}) ∈ [0.81, 24.97] s @ §3.4 fig6 p9 l19-44 p9 l80-82 p10 l4-9 -- worst-case range of all LLM response times; "dramatically better than the direct computation of branch coverage" (5.12–168.14 s); no ratio given
      because: latency(coverage, direct) increasing-in suite-size @ p10 l28-34 → latency(classification, scenario, llm) independent-of suite-size @ §2.1 p3 l52-58 → latency(classification, scenario) < 25 s
      unless: latency(classification, scenario) depends-on hardware @ §3.6 p11 l8-15 | Llama on the authors' cluster, GPT on the OpenAI API
      latency(classification, scenario, ETest) = 1.24 s @ fig6 p9 l31 -- median; GPT-3.5 Turbo 1.02, GPT-4 Turbo 2.17, Llama3 8B 3.63, Llama3 70B 15.37 -- SPECFAIL:OTHER
      latency(classification, scenario, {GPT35Turbo, GPT4Turbo, ETest}) < 3.63 s vs Llama3 @ p9 l83-85 p10 l4-5 -- "slightly better results of the GPT family with respect to the Llama family", medians 1.02–2.17 against 3.63–15.37; attributed to training and to running Llama locally -- SPECFAIL:OTHER
      ! latency(classification, scenario, ETest[rag]) = 3.7× vs ETest @ fig6 p9 l31 p10 l9-11 -- the text reads the figure as "the low impact of RAG on the computation time"; the medians are 1.24 → 4.53 s (GPT-3.5 Turbo 1.02 → 3.68, GPT-4 Turbo 2.17 → 5.40)
    latency(classification, scenario, Coverage) = 19.97 s @ fig6 p9 l19 p10 l6-7 -- median of executing the scenario and measuring the branch-coverage increment; range 5.12–168.14 s
  bound(latency(setup))
    latency(setup, fine-tuning, ETest) = 684 s @ §3 p6 l22-23 -- OpenAI fine-tuning API, one-time
    latency(setup, rag-indexing, ETest[rag]) = 0.24 s @ §3 p6 l23-25 -- per 1,000 lines of code, one-time

bound(cost)
  bound(tokens(classification))
    tokens(classification, query, ETest) = 1652 @ §3.4 fig6 p9 l46-65 p10 l13-19 -- median tokens per query without RAG (GPT tokenizer)
      tokens(classification, query, ETest[rag]) = 2077 @ fig6 p9 l56 p10 l18-20 -- median per query with RAG; 8070 when all five queries are prompted at once with RAG: "a large impact of RAG"
        because: context(query, rag) ≤ window @ p10 l81-83 → tokens(classification, query) ≤ window
        note: The paper infers from the lower variance of per-query RAG prompting (fig6b) that "token consumption of suitably prompting with RAG grows less than prompting without RAG, and thus improves the efficiency of E-Test" (p10 l20-26); the variance itself is not tabulated.
    tokens(classification, query, {GPT35Turbo, GPT4Turbo, ETest}) ≈ 1× vs Llama3 @ fig6 p9 l56-58 p10 l17-18 -- "no significant differences between GPT and Llama tokenizers": medians 1652 / 2077 / 8070 against 1652 / 2062 / 8070; no test
  bound(retries(tests, generated))
    retries(tests, generated, syntax, ETest) = 2 @ §3.5 p10 l72-73 -- mean over the 23 tests that needed syntax retries; cap 5 per kind (Algorithm 1, p10 l4-34)
      stat: n=23
    retries(tests, generated, compile, ETest) = 1.8 @ p10 l76 -- mean over the 151 tests that needed compilation retries
      stat: n=151
    retries(tests, generated, assert, ETest) = 1 @ p10 l71 -- mean over the 85 tests that needed assertion retries
      stat: n=85

# ---- Test generation (RQ5)
find(bugs)
  find(bugs(defects4j))
    bugs(defects4j, revealed, n=673, ETest) = 83.2 % @ abstract §1 §3.5 fig7 p2 l48-52 p10 l46-48 p10 l75-76 p11 l4-5 -- 560 of the 673 failures documented in Defects4J are triggered by a generated test with branch coverage at or above the trigger test; "E-Test generates a high number of useful test cases"
      stat: n=673
      note: RQ5 uses 673 Defects4J bugs with trigger tests; the classification dataset uses 669 reproduced bugs (p5 l25-29). The paper does not reconcile the two counts.

characterize(share(tests, generated))
  share(tests, generated, syntactic, ETest) = 99.1 % @ §3.5 fig7 p10 l71-72 -- 667 of 673 parse (javalang); 23 needed retries
    share(tests, generated, syntactic, compiling, ETest) = 86 % @ fig7 p10 l73-75 -- 580 of 673; 87% of the syntactically correct tests; 151 needed retries
      share(tests, generated, syntactic, compiling, failure-revealing, ETest) = 83.5 % @ fig7 p10 l69-70 -- 562 of 673; 97% of the compiled tests trigger the ground-truth failure; 85 needed assertion retries
        share(tests, generated, syntactic, compiling, failure-revealing, coverage-preserving, ETest) = 83 % @ fig7 p10 l72-75 -- 560 of 673; 99.5% of the failure-revealing tests reach branch coverage equal to (82.2%) or above (1.0%) the trigger test

# ---- Asserted consequences, never measured
improve(usability)
  reduce(effort(test-suite, maintenance))
    effort(test-suite, maintenance, ETest) ? @ abstract p1 l46-48 -- "reducing manual effort required for maintaining test suites"

increase(share(executions, tested))
  share(executions, production, tested, ETest) ? @ abstract §2 §3.5 p1 l28-31 p2 l29-33 p10 l78-83 -- "reduces the gap between the execution space explored with a test suite and the executions experienced after testing"; no gap metric is defined or measured

bound(footprint)
  bound(size(test-suite))
    size(test-suite, augmented, ETest) ? @ §1 §3.1 p1 l62-63 p8 l72-76 -- "without a combinatorial explosion of the suite": inferred from the already-tested F1, no suite size is reported
      because: precision(classification, scenarios, already-tested) = 0.67 @ table3 p7 l37 → share(tests, added, redundant) decreasing-in precision → size(test-suite, augmented) ≤ bounded
      assume: share(tests, added, redundant) decreasing-in precision
