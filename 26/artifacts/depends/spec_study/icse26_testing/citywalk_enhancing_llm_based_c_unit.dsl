paper: citywalk_enhancing_llm_based_c_unit
title: CITYWALK: Enhancing LLM-Based C++ Unit Test Generation via Project-Dependency Awareness and Language-Specific Knowledge
venue: ICSE 2026 (as catalogued; the PDF read is the arXiv journal-manuscript layout, 33 pages)
paper-version: arXiv 2501.16155v2 (11 Aug 2025)
system: Citywalk
name: system Citywalk — CITYWALK: GPT-4o-based C++ unit test generator with configuration/cross-file dependency extraction, RAG intention contexts, C++ guidelines, step-by-step prompt, three-phase fixing
name: baseline GPT4o — GPT-4o with the basic prompt (ChatTester-style: task, intent, focal method, focal-class context); best baseline
name: baseline GPT35 — gpt-3.5-turbo-0125 with the basic prompt
name: baseline CodeGeeX4 — open-source 9B code LLM with the basic prompt
name: baseline DeepSeekV3 — open-source 671B MoE code LLM with the basic prompt
name: baseline ChatTester — LLM-based Java unit test generator [51], reproduced from its artifact, one fixing round
name: baseline HITS — LLM-based Java unit test generator via program slicing [45], reproduced, one fixing round
name: baseline TestPilot — LLM-based JavaScript unit test generator [33], reproduced, one fixing round
name: baseline Human — human-written test cases from the project repositories (§5.3)
name: baseline EvoSuite — search-based Java tool; its 34.1% mutation score is quoted from the SBST 2022 competition [34], another benchmark
name: baseline Universalmutator — the mutation tool's own paper [9], 35% average mutation score on its own C++ projects
name: config citywalk — the named LLM run inside CITYWALK (prompt, contexts and post-processing) instead of GPT-4o (§4.1.3)
name: config no-depc — CITYWALK without configuration dependencies Dep_c
name: config no-depd — CITYWALK without cross-file data dependencies Dep_d
name: config no-intent — CITYWALK without retrieved intention contexts
name: config no-step — CITYWALK without the step-by-step instruction prompt
name: config no-guide — CITYWALK without the language-specific domain-knowledge guidelines
name: config no-fix — CITYWALK without post-processing (no error-fixing phase)
name: config phase1 — CITYWALK with rule-based syntactic fixing only (Phase 1)
name: config phase12 — CITYWALK with Phases 1 and 2 (rule-based syntactic + compilation fixing)
name: benchmark hjson-cpp — JSON UI library, 25 focal methods, 36.0% complex, in GPT-4o training data
name: benchmark tinyxml2 — XML parser, 158 focal methods, 3.2% complex, single file, no gtest
name: benchmark yaml-cpp — YAML parser, 204 focal methods, 15.2% complex
name: benchmark re2 — regex engine, 146 focal methods, 28.1% complex (highest)
name: benchmark ninja — build system, 238 focal methods
name: benchmark leveldb — key-value store, 220 focal methods, 2.7% complex, 149K LoC
name: benchmark json-cpp — json.cpp, JSON library, 34 focal methods, single file, created after the GPT-4o cutoff
name: benchmark glomap — map library, post-cutoff
name: benchmark papy — JSON data generator, post-cutoff, no gtest
name: benchmark mlx — array framework, 206 focal methods, post-cutoff
name: term csr — compilation success rate: share of generated test cases that compile
name: term epr — execution pass rate: share of generated test cases that pass
name: term covl — llvm-cov line coverage of the focal methods
name: term covb — llvm-cov branch coverage of the focal methods
name: term pp — percentage points (the paper writes "%" for absolute differences of rates)
name: term complex-methods — share of focal methods with cyclomatic complexity > 10 (Table 3 col 7)
pop: Benchmark — ten open-source GitHub C++ projects, >50 stars, 1.9K-149.4K LoC, four created after the GPT-4o cutoff; focal methods n=1288
pop: Raters — participants with over three years of C++ development experience, blind to test-case source n=5
pop: Methods — focal methods with correct CITYWALK, LLM and human-written tests, from five benchmark projects n=25 sampling=random
family: correctness — csr, epr, errors, false-positives
family: coverage — covl, covb, mutation-score
family: testing — csr, epr, covl, covb, correctness, coverage, errors, share, count, rate, contribution
family: readability — naming, layout
family: usability — assertion-quality, adoption-effort
family: overhead — tokens, cost, latency
family: complexity — size, cc
family: contribution — novelty, guidelines, artifacts, support
family: prevalence — mock-frequency, mocks
family: validity — leakage

propose(contribution)
  novelty(framework, unit-test, cpp, Citywalk) ? @ p5 l6-8 -- "first attempt" at C++ unit test generation via project-dependency awareness and language-specific knowledge; unverifiable here
  guidelines(unit-test, cpp, Citywalk) = 10 @ table2 p10 l24-36 §2.5 p10 l50-56 -- three categories: compilation error (6), execution failure (2), poor coverage (2); derived from failed cases of DeepSeek-V3 and GPT-4o
  artifacts(zenodo, Citywalk) ? @ p5 l12 -- released for reproduction [53]; no artifact package examined in this study
  support(llm, plugin, Citywalk) = {GPT4o, CodeGeeX4, DeepSeekV3, GPT35} @ §4.1.3 p20 l50-56 p21 l39-42 -- "plug-and-play" with additional LLMs

characterize(correctness)
  errors(compilation, cpp, {DeepSeekV3,GPT4o}) = {undefined-symbol, access, type, other, test-setup, linker, syntax, namespace, multiple-definition, template} @ table1 p10 l9-18 §2.5 p9 l35-42 -- error patterns with more than ten occurrences, basic prompt, ten projects
    coded: raters=2 n=1000 first two authors manually classified >1000 failed test cases, ~5 hours, discrepancies resolved by discussion to consensus (p9 l29-32); no agreement statistic
    errors(compilation, cpp, undefined-symbol, {DeepSeekV3,GPT4o}) = 733 @ table1 p10 l9 p10 l41-43 -- most common pattern
      errors(compilation, cpp, undefined-symbol, DeepSeekV3) = 351 @ table1 p10 l9 -- member of the {DeepSeekV3,GPT4o} parent -- SPECFAIL:OTHER
      errors(compilation, cpp, undefined-symbol, GPT4o) = 382 @ table1 p10 l9 -- member of the {DeepSeekV3,GPT4o} parent -- SPECFAIL:OTHER
    errors(compilation, cpp, access, {DeepSeekV3,GPT4o}) = 304 @ table1 p10 l10 p10 l43-45
    errors(compilation, cpp, type, {DeepSeekV3,GPT4o}) = 301 @ table1 p10 l11
    errors(compilation, cpp, namespace, GPT4o) = 45 vs DeepSeekV3 @ table1 p10 l16 p10 l46-47 -- namespace errors frequent in GPT-4o, absent in DeepSeek-V3 (0) -- SPECFAIL:OTHER
  errors(cpp, failed-tests, Citywalk) = 1567 @ §4.1.2 p19 l73-74 -- across 1021 failed test cases in ten projects; a test case can hold several errors
    errors(cpp, failed-tests, compilation, Citywalk) ≈ 75% @ fig8 p19 p19 l77-78 -- pie chart share; compilation and execution are the two categories
      errors(cpp, failed-tests, compilation, access, Citywalk) = 318 @ fig8 p19 p19 l78-80 -- most common compilation sub-category: invalid access to private members
    errors(cpp, failed-tests, execution, Citywalk) ≈ 25% @ fig8 p19
      errors(cpp, failed-tests, execution, test-setup, Citywalk) = 212 @ fig8 p19 p19 l80-82 -- most common execution sub-category; pie label-to-number mapping read from layout
        because: configuration(mock-object) = hard-to-infer @ p19 l81-82 → inputs(test-data, valid) = hard-to-generate → errors(execution, test-setup) = most-common
      errors(cpp, failed-tests, execution, assertion, Citywalk) = 183 @ fig8 p19 p20 l43-45
        because: fix(post-hoc, assertion) = absent @ p20 l43-45 → assertions(incorrect) = unrepaired → errors(execution, assertion) = frequent
        unless: feedback(error-message, expected-output) = given @ p20 l45-48 → false-positives(execution-fix) increasing-in feedback -- the paper declines the fix because of false positives (§5.4)
  false-positives(execution-fix, compiler-feedback, GPT4o) ≥ 1 @ fig12 p28 §5.4 p27 l45-49 -- iterative fixing from error messages made GPT-4o copy the observed value "str" into the assertion
    because: feedback(compiler, execution) = reveals-actual-output @ p28 l43-44 → assertions(generated) = reproduce-observed-behavior @ p28 l44 → false-positives(execution-fix, compiler-feedback) ≥ 1
  false-positives(execution-fix, Citywalk) ? @ p28 l44-46 -- CITYWALK avoids compiler feedback for execution failures by design; detection of false positives is future work, not measured

improve(correctness)
  csr(unit-test, cpp, Citywalk) = 83.39% vs GPT4o, CodeGeeX4, DeepSeekV3, GPT35, ChatTester, HITS, TestPilot @ table4 p16 l14 §4.1.1 p16 l48-53 abstract p1 l25-27 -- best on all four metrics against seven baselines; greedy decoding, temperature 0, zero-shot
    stat: n=1288
    because: awareness(dependency, configuration) = in-prompt @ §2.3 p7 l58-66 → errors(compilation, missing-framework) decreasing-in awareness @ p17 l37-40 → csr(unit-test, cpp) increasing-in awareness
    assume: leakage(training-data, gpt4o) no-effect-on csr @ p28 l63-68 -- argued from same-architecture GPT-4o baseline and four post-cutoff projects, not tested
    unless: iterations(fixing, baseline) > 1 @ p19 l64-67 -- baselines were restricted to one fixing round; their reported numbers use more
    csr(unit-test, cpp, Citywalk) = +51.55 pp vs GPT4o @ p16 l52-53 -- paper writes "51.55%"; 83.39 - 31.84
    csr(unit-test, cpp, hjson-cpp, Citywalk) = 100% @ table4 p16 l14
    csr(unit-test, cpp, tinyxml2, Citywalk) = 97.25% @ table4 p16 l14 p17 l43-44 -- "exceeding 95%"
    csr(unit-test, cpp, re2, Citywalk) = 64.85% @ table4 p16 l14 p17 l45-47
    csr(unit-test, cpp, leveldb, Citywalk) = 47.83% @ table4 p16 l14 p17 l47-50 -- lowest project despite few complex methods
      because: io(external, disk) = heavy @ p20 l36-38 → methods(dependent, redefined-or-undefined) increasing-in io @ p20 l38-40 → errors(multiple-definition, undefined-symbol) = frequent → csr(unit-test, cpp, leveldb) = lowest
      because: locks(synchronization) = present @ p20 l40-42 → complexity(test-generation) = high → csr(unit-test, cpp, leveldb) = lowest
  csr(unit-test, cpp, GPT4o) = 31.84% vs CodeGeeX4, DeepSeekV3, GPT35, ChatTester, HITS, TestPilot @ table4 p16 l10 p16 l51-52 -- GPT-4o is the best baseline on all four average metrics
  csr(unit-test, cpp, hjson-cpp, {CodeGeeX4,DeepSeekV3,GPT35}) = 0% @ table4 p16 l7-9 p17 l32-35 -- baselines compile nothing on projects without gtest
    because: framework(gtest, project) = absent @ p17 l32-33 → prompt(basic, configuration) = unaware → framework(test, generated) = gtest-by-default @ p17 l33-35 → errors(compilation) = all → csr(unit-test, cpp, hjson-cpp) = 0%
  csr(unit-test, cpp, {ChatTester,HITS}) ≤ 12.61% @ table4 p16 l11-12 p19 l60-61 -- the two Java-specific approaches score low on C++ (12.61%, 3.76%)
    because: prompt(design, java-specific) = language-unaware @ p19 l61-64 → csr(unit-test, cpp) = low
    unless: iterations(fixing) > 1 @ p19 l64-67 -- reproductions limited to one round, fewer than their original papers
  epr(unit-test, cpp, Citywalk) = 73.35% vs GPT4o, CodeGeeX4, DeepSeekV3, GPT35, ChatTester, HITS, TestPilot @ table5 p16 l28
    epr(unit-test, cpp, Citywalk) = +43.76 pp vs GPT4o @ p16 l53 -- 73.35 - 29.59
    epr(unit-test, cpp, tinyxml2, Citywalk) = 88.24% @ table5 p16 l28 p17 l44-45 -- "above 85%"
    epr(unit-test, cpp, json-cpp, Citywalk) = 98.91% @ table5 p16 l28
    epr(unit-test, cpp, leveldb, Citywalk) = 41.00% @ table5 p16 l28

reduce(rate(test-cases, failed))
  rate(test-cases, failed, Citywalk) = 36.66% vs TestPilot, GPT4o, GPT35, DeepSeekV3, ChatTester, CodeGeeX4, HITS @ table8 p17 l28 p18 l40-42 -- 1021 of 2785 fail to compile or execute; next best TestPilot 69.75%; "significantly fewer", no test

reduce(count(test-cases, generated))
  count(test-cases, generated, Citywalk) = 2785 vs CodeGeeX4, DeepSeekV3, GPT35, GPT4o, HITS @ table8 p17 l28 p18 l34-36 -- high coverage without sampling many test cases
  ! count(test-cases, generated, Citywalk) = 2785 vs ChatTester, TestPilot @ table8 p17 l25-28 p18 l35 -- these two generate fewer (1416, 2354)
  count(test-cases, generated, ChatTester) = 1416 @ table8 p17 l25 p18 l36-39 -- fewest of all
    because: prompt(chattester) = one-test-per-focal-method @ p18 l37-38 → count(test-cases, generated) = fewest

improve(coverage)
  covl(unit-test, cpp, Citywalk) = 44.46% vs GPT4o, CodeGeeX4, DeepSeekV3, GPT35, ChatTester, HITS, TestPilot @ table6 p16 l42 p16 l48-50
    covl(unit-test, cpp, Citywalk) = +24.78 pp vs GPT4o @ p16 l53 -- 44.46 - 19.68
    covl(unit-test, cpp, tinyxml2, Citywalk) = 77.61% @ table6 p16 l42 p17 l45 -- "exceeding 65%"
  covb(unit-test, cpp, Citywalk) = 37.70% vs GPT4o, CodeGeeX4, DeepSeekV3, GPT35, ChatTester, HITS, TestPilot @ table7 p17 l14
    covb(unit-test, cpp, Citywalk) = +21.55 pp vs GPT4o @ p16 l53 -- 37.70 - 16.15
    covb(unit-test, cpp, tinyxml2, Citywalk) = 65.66% @ table7 p17 l14 p17 l45
  mutation-score(unit-test, cpp, Citywalk) > 35% vs EvoSuite, Universalmutator @ §5.1 p25 l19-23 -- EvoSuite 34.1% (SBST 2022, Java benchmark [34]); universalmutator 35% (its own C++ projects [9]); different benchmarks, numbers quoted from other papers
    mutation-score(unit-test, cpp, tinyxml2, Citywalk) = 81.12% @ table18 p25 l7 p25 l11-12 -- 5088 of 6272 valid mutants killed, universalmutator
    mutation-score(unit-test, cpp, json-cpp, Citywalk) = 89.34% @ table18 p25 l8 p25 l11-12 -- 754 of 844
    mutation-score(unit-test, cpp, json-cpp, Citywalk) = +8.22 pp @ p25 l15-16 -- relative to tinyxml2, same system, other benchmark; `vs` takes a system -- SPECFAIL:OTHER
      because: cutoff(json-cpp, gpt4o-training) = after @ p14 l4-5 p25 l15 → memorization(training-data, json-cpp) = impossible → mutation-score(unit-test, cpp, json-cpp) = higher

characterize(validity)
  leakage(training-data, unit-test) no-effect-on mutation-score @ §5.1 p25 l15-18 -- "primarily driven by the designed components ... rather than memorization"; inferred from the json.cpp (post-cutoff) vs tinyxml2 gap, no test
  leakage(training-data, unit-test) no-effect-on csr @ §5.5 p28 l63-68 -- argued from CITYWALK's gain over the same-architecture GPT-4o baseline; GPT-4o training data undisclosed

improve(csr(unit-test, cpp, plugin))
  csr(unit-test, cpp, plugin) increasing-in parameters @ §4.1.3 p21 l35-37 -- "gains scale markedly with parameter count": DeepSeek-V3-671B gain > CodeGeeX4-9B gain; two points, GPT-3.5 size undisclosed
    csr(unit-test, cpp, plugin, CodeGeeX4[citywalk]) = +19.76 pp vs CodeGeeX4 @ table10 p20 l6-8 p21 l34-35 -- 20.98% to 40.74% avg; improved on all ten projects
    csr(unit-test, cpp, plugin, DeepSeekV3[citywalk]) = +37.94 pp vs DeepSeekV3 @ table10 p20 l9-11
    csr(unit-test, cpp, plugin, GPT35[citywalk]) = +23.66 pp vs GPT35 @ table10 p20 l12-14
improve(epr(unit-test, cpp, plugin))
  epr(unit-test, cpp, plugin) increasing-in parameters @ §4.1.3 p21 l35-37
    epr(unit-test, cpp, plugin, CodeGeeX4[citywalk]) = +21.36 pp vs CodeGeeX4 @ table11 p20 l20-22
    epr(unit-test, cpp, plugin, DeepSeekV3[citywalk]) = +33.43 pp vs DeepSeekV3 @ table11 p20 l23-25
    epr(unit-test, cpp, plugin, GPT35[citywalk]) = +23.71 pp vs GPT35 @ table11 p20 l26-28
improve(covl(unit-test, cpp, plugin))
  covl(unit-test, cpp, plugin) increasing-in parameters @ §4.1.3 p21 l35-37
    covl(unit-test, cpp, plugin, CodeGeeX4[citywalk]) = +14.42 pp vs CodeGeeX4 @ table12 p21 l6-8
    covl(unit-test, cpp, plugin, DeepSeekV3[citywalk]) = +21.79 pp vs DeepSeekV3 @ table12 p21 l9-11
    covl(unit-test, cpp, plugin, GPT35[citywalk]) = +21.67 pp vs GPT35 @ table12 p21 l12-14
improve(covb(unit-test, cpp, plugin))
  covb(unit-test, cpp, plugin) increasing-in parameters @ §4.1.3 p21 l35-37
    covb(unit-test, cpp, plugin, CodeGeeX4[citywalk]) = +10.93 pp vs CodeGeeX4 @ table13 p21 l21-23
    covb(unit-test, cpp, plugin, DeepSeekV3[citywalk]) = +19.30 pp vs DeepSeekV3 @ table13 p21 l24-26
    covb(unit-test, cpp, plugin, GPT35[citywalk]) = +16.86 pp vs GPT35 @ table13 p21 l27-29

explain(testing)
  csr(unit-test, cpp, Citywalk) depends-on project-complexity @ §4.1.1 p17 l41-50 -- "significantly affects"; three projects contrasted by share of complex methods, no test
    csr(unit-test, cpp, tinyxml2, Citywalk) = 97.25% @ table4 p16 l14 p17 l42-44 -- 3.2% complex methods
    csr(unit-test, cpp, re2, Citywalk) = 64.85% @ table4 p16 l14 p17 l45-47 -- 28.1% complex methods, the most
    unless: share(methods, complex, leveldb) = 2.7% @ table3 p14 l25 → csr(unit-test, cpp, leveldb) = 47.83% @ table4 p16 l14 p17 l47-50 -- few complex methods yet the lowest CSR; attributed to I/O and locks (§4.1.2)
  covl(unit-test, cpp, Citywalk) depends-on project-complexity @ p17 l41-47
    covl(unit-test, cpp, tinyxml2, Citywalk) = 77.61% @ table6 p16 l42 p17 l45
    covl(unit-test, cpp, re2, Citywalk) = 42.56% @ table6 p16 l42 p17 l45-47
  covl(unit-test, cpp, Citywalk) depends-on component @ §4.2.1 p21 l56-58 table14 p22 -- ablation, one component removed at a time; every ablation lowers CovL
    covl(unit-test, cpp, Citywalk[no-depc]) = -29.49 pp vs Citywalk @ table14 p22 l7 p22 l36-37
      because: framework(gtest, project) = absent @ p22 l31-33 → hallucination(framework, prompt) increasing-in absence @ p22 l32-33 → errors(compilation) = all → covl(unit-test, cpp) = -29.49 pp
    covl(unit-test, cpp, Citywalk[no-depd]) = -12.98 pp vs Citywalk @ table14 p22 l8
    covl(unit-test, cpp, Citywalk[no-intent]) = -10.40 pp vs Citywalk @ table14 p22 l9
    covl(unit-test, cpp, Citywalk[no-step]) = -10.19 pp vs Citywalk @ table14 p22 l10
    covl(unit-test, cpp, Citywalk[no-guide]) = -9.33 pp vs Citywalk @ table14 p22 l11
    covl(unit-test, cpp, Citywalk[no-fix]) = -7.03 pp vs Citywalk @ table14 p22 l12 p22 l37-38
    covl(unit-test, cpp, Citywalk[no-depc]) = -22.46 pp vs Citywalk[no-fix] @ p22 l36-39 -- post-hoc fixing alone (w/o Dep_c) loses more than proactive prevention alone (w/o fixing): -29.49 vs -7.03
  covb(unit-test, cpp, Citywalk) depends-on component @ §4.2.1 p21 l56-58 table15 p22
    covb(unit-test, cpp, Citywalk[no-depc]) = -24.58 pp vs Citywalk @ table15 p22 l19 p22 l37
    covb(unit-test, cpp, Citywalk[no-depd]) = -13.22 pp vs Citywalk @ table15 p22 l20
    covb(unit-test, cpp, Citywalk[no-intent]) = -10.82 pp vs Citywalk @ table15 p22 l21
    covb(unit-test, cpp, Citywalk[no-step]) = -10.32 pp vs Citywalk @ table15 p22 l22
    covb(unit-test, cpp, Citywalk[no-guide]) = -9.29 pp vs Citywalk @ table15 p22 l23
    covb(unit-test, cpp, Citywalk[no-fix]) = -8.60 pp vs Citywalk @ table15 p22 l24 p22 l38
    covb(unit-test, cpp, Citywalk[no-depc]) = -15.98 pp vs Citywalk[no-fix] @ p22 l36-39 -- -24.58 vs -8.60
  contribution(coverage, top3, Citywalk) = {depc, depd, intent} @ p22 l28-29 -- ranked by average CovL/CovB drop
  csr(unit-test, cpp, Citywalk) increasing-in fixing-phases @ §4.2.2 p23 l73-79 table16 p24 -- "all three phases exhibit non-negative performance impacts" (p24 l22-23); no test reported despite "statistical analysis"
    note: Table 16/17 leave the Avg column of the no-fixing row blank; the base averages are recoverable only as 83.39 - 41.55 and 73.35 - 35.92
    csr(unit-test, cpp, Citywalk[phase1]) = +3.10 pp vs Citywalk[no-fix] @ table16 p24 l7 p23 l76-77 -- marginal
      because: prompt(step-by-step, guidelines) = in-place @ p23 l80-82 → errors(syntactic, initial) = few → csr(unit-test, cpp) = +3.10 pp
    csr(unit-test, cpp, Citywalk[phase12]) = +29.80 pp vs Citywalk[phase1] @ table16 p24 l8 p23 l77-78 -- substantial
      because: feedback(compiler) = rule-diagnosable @ p23 l82-83 → errors(compilation, rule-fixable) = broad → csr(unit-test, cpp) = +29.80 pp
    csr(unit-test, cpp, Citywalk) = +8.65 pp vs Citywalk[phase12] @ table16 p24 l9 p23 l78-79 -- LLM fixing of the remaining, semantically complex errors
    csr(unit-test, cpp, Citywalk) = +41.55 pp vs Citywalk[no-fix] @ table16 p24 l9
  epr(unit-test, cpp, Citywalk) increasing-in fixing-phases @ §4.2.2 p23 l73-79 table17 p24
    epr(unit-test, cpp, Citywalk[phase1]) = +3.19 pp vs Citywalk[no-fix] @ table17 p24 l16 p23 l76-77
    epr(unit-test, cpp, Citywalk[phase12]) = +25.98 pp vs Citywalk[phase1] @ table17 p24 l17 p23 l77-78
    epr(unit-test, cpp, Citywalk) = +6.75 pp vs Citywalk[phase12] @ table17 p24 l18 p23 l78-79
    epr(unit-test, cpp, Citywalk) = +35.92 pp vs Citywalk[no-fix] @ table17 p24 l18

correlate(testing)
  correctness(unit-test, cpp) no-effect-on coverage @ §4.1.1 p19 l36-42 -- paper: correctness and coverage "do not necessarily indicate a positive correlation"; a "not always" claim with one counterexample and no test; no-effect-on overstates it -- SPECFAIL:OTHER
  csr(unit-test, cpp, yaml-cpp, DeepSeekV3) = 17.79% @ table4 p16 l8 p19 l47-50 -- lower CSR and EPR than the other LLM baselines on yaml-cpp
  covl(unit-test, cpp, yaml-cpp, DeepSeekV3) = 31.50% @ table6 p16 l36 p19 l50-55 -- yet second-highest coverage on yaml-cpp
    because: count(test-cases, generated, yaml-cpp) = 1147 @ table8 p17 l22 p19 l55-57 → share(test-cases, incorrect) = high @ p19 l57-58 → covl(unit-test, cpp, yaml-cpp) = high

characterize(complexity)
  size(test-case, lines, Citywalk) = 9.5 vs GPT4o, CodeGeeX4, DeepSeekV3, GPT35, ChatTester, HITS, TestPilot @ table9 p18 l7 p18 l45-49 -- "slightly greater scale"; baselines 5.9-8.0
    because: assertions(correct) = need-logic @ p18 l48-49 → size(test-case, lines) = larger
  cc(test-case, Citywalk) = 1.5 vs GPT4o, CodeGeeX4, DeepSeekV3, GPT35, ChatTester, HITS, TestPilot @ table9 p18 l8 -- average cyclomatic complexity; baselines 1.0-1.4

increase(mock-frequency(test-file))
  mock-frequency(test-file, cpp, Citywalk) = 41.73% vs CodeGeeX4, DeepSeekV3, GPT4o, HITS, ChatTester, GPT35, TestPilot @ table9 p18 l9 p18 l49-52 -- share of test files using mock objects; next CodeGeeX4 26.93%; "significantly higher", no test
characterize(mocks(test-case))
  mocks(test-case, best-practice, Citywalk) ? @ fig7 p18 l53-57 -- adherence to mocking best practices [38] assessed on one worked example (Plan::AddSubTarget, ninja); qualitative, evidenced, uncounted -- SPECFAIL:NO-NUMBER

find(bugs)
  bugs(tinyxml2, real, Citywalk) = 2 @ §5.1 p25 l24-33 fig11 p26 -- issues #323 (assert on XMLDocument::Value) and #825 (ToInt64 scanf format), both previously reported by developers

bound(overhead)
  latency(generation, focal-method, Citywalk) = 34.59 s vs HITS, ChatTester, DeepSeekV3, TestPilot, GPT4o, CodeGeeX4, GPT35 @ table19 p26 l58 §5.2 p25 l39-41 -- 4th fastest of 8; "significantly lower than the slowest baseline" HITS 184.39 s; "acceptable" is the paper's word
  tokens(generation, focal-method, Citywalk) = 5726 vs HITS, DeepSeekV3, GPT4o, CodeGeeX4, ChatTester, GPT35, TestPilot @ table19 p26 l59 p25 l42-43 -- higher than every baseline except HITS (11736)
  cost(generation, focal-method, Citywalk) ≈ +0.03 usd vs TestPilot @ p26 l46 -- incremental cost per method over the cheapest baseline
  tokens(prompt, max, Citywalk) = 14733 @ p15 l44-45 -- longest prompt fits every evaluated context window; no truncation

improve(readability)
  naming(test-case, cpp, n=25, Citywalk) = 2.87 vs DeepSeekV3, GPT4o, CodeGeeX4, GPT35 @ table20 p27 l38 §5.3 p27 l18-20 -- mean of 5 raters, 1-3 scale, blind; +1.41% over best baseline DeepSeek-V3 (2.83)
  naming(test-case, cpp, n=25, Citywalk) = +0.23 vs Human @ table20 p27 l38-39 p27 l21-23 -- 2.87 vs 2.64
  layout(test-case, cpp, n=25, Citywalk) = 2.70 vs GPT4o, DeepSeekV3, CodeGeeX4, GPT35 @ table20 p27 l38 p27 l20 -- +10.66% over GPT-4o (2.44)
  layout(test-case, cpp, n=25, Citywalk) = +0.07 vs Human @ table20 p27 l38-39 p27 l21-23 -- 2.70 vs 2.63

improve(usability)
  assertion-quality(test-case, cpp, n=25, Citywalk) = 2.46 vs DeepSeekV3, GPT4o, GPT35, CodeGeeX4 @ table20 p27 l38 p27 l20-21 -- +18.27% over DeepSeek-V3 (2.08)
  ! assertion-quality(test-case, cpp, n=25, Citywalk) = -0.41 vs Human @ table20 p27 l38-39 p27 l23-25 -- "slightly lower assertion quality" than human-written (2.87)
  adoption-effort(test-case, cpp, n=25, Citywalk) = 2.70 vs DeepSeekV3, GPT4o, CodeGeeX4, GPT35 @ table20 p27 l38 p27 l21 -- +7.14% over DeepSeek-V3 and GPT-4o (2.52)
  adoption-effort(test-case, cpp, n=25, Citywalk) = -0.05 vs Human @ table20 p27 l38-39 p27 l23-24 -- "comparable" (2.70 vs 2.75)
