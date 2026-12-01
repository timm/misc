paper: on_the_flakiness_of_llm_generated_te
title: On the Flakiness of LLM-Generated Tests for Industrial and Open-Source Database Management Systems
venue: ICSE-SEIP 2026, Rio de Janeiro; DOI 10.1145/3786583.3786919
paper-version: arXiv 2601.08998v1 (13 Jan 2026), 12 pages; p/l loci are pages and pdftotext -layout lines of that PDF (two-column, so one line spans both columns)
name: treatment Gpt4o — GPT-4o (est. 200b parameters), temperature 0, 128k context, via SAP's internal API; one of the two test-generating LLMs
name: treatment Mistral — Mistral-Large-Instruct-2407 (123b), temperature 0, 128k context; the open-source alternative, run on the same files
name: baseline Alshahwan — Alshahwan et al. [5], the Meta study whose test-amplification prompt and setup this paper adopts (Kotlin, five executions)
name: benchmark hana — SAP HANA, closed-source in-memory DBMS whose source is not in any public LLM's training data; 1525 GoogleTest C++ test files, 19,947 tests (Table 1)
name: benchmark mysql — MySQL Community Server, open source; 260 GoogleTest C++ test files, 2,127 tests
name: benchmark sqlite — SQLite, open source; 603 TCL-harness SQL test files, 388,282 tests
name: benchmark duckdb — DuckDB, open source; 2748 sqllogictest SQL test files, 236,185 tests
name: config passing — restricted to the generated tests that passed (Table 5, #Passing Tests) rather than all added tests
name: term existing — the projects' developer-written tests, executed 30 times before generation (Table 2)
name: term generated — tests the LLM added to an existing test file under the prompt "write an extended version of the test file ..." (Fig. 1), each executed 30 times in Docker
name: term injected — generation from test files in which every existing test received a coin-flip assertion that fails with 50% probability (RQ3, §4.3)
name: term flaky — a test with both a pass and a fail/crash/timeout among its 30 executions (§2.1); flaky shares in Tables 2, 3 and 5 are over passing tests
name: term cpp — native C++ unit tests (hana, mysql); must compile
name: term sql — SQL system tests (sqlite, duckdb); no compilation step
name: term cause — root-cause category from Parry et al. [62] plus uninitialized variable and NIO, assigned by manual inspection (§2.2, §4.2)
name: term unordered-collection — test assumes an order for an inherently unordered result, e.g. a query without ORDER BY
name: term nio — non-idempotent outcome: a test's side effects pollute its own later executions
name: term csr — compilation success rate: compiling diffs over generated diffs (Table 3)
name: term led — Levenshtein edit distance between a generated test and the closest existing test in the same file (§4.4)
name: term transfer — share of generated tests that contain the injected flaky assertion (Table 5, #Tests w/ Flaky Assertion)
pop: Existing — developer-written tests of the four projects, each executed 30 times (Table 1 totals) n=646541
pop: Generated — LLM-generated tests that were executed, both models and four projects (Table 3, #Added Tests summed) n=392373
pop: Flaky — LLM-generated flaky tests manually labeled by root cause (Table 4) n=115
pop: Injected — tests generated from the flakiness-injected C++ files, both models (Table 5, #Added Tests summed) n=7044
family: flakiness — share, count, cause, transfer, reproduced, files, diffs
family: cause — share, count, files
family: generation — csr, pass-rate, tests, diffs, led
family: detection — power
family: practice — fix, context, evaluation
note: no artifact package was provided; the replication package (Zenodo 10.5281/zenodo.18148199, open-source projects only) was not inspected, so there are no artifact: lines
note: the study subjects are two LLMs (treatments) applied to four DBMS test suites (benchmarks); the paper builds no system. Set subjects {Gpt4o,Mistral} carry the pooled claims; their per-model children trip the checker's "system changes" rule (logged once as OTHER)

characterize(flakiness)
  characterize(share(existing, flaky))
    share(existing, flaky, cpp, Existing) ∈ [0.07, 0.61] % @ §5.1 table2 p6 l29-31 p7 l53-56 -- "both C++ projects show a small number of flaky tests"
      share(existing, flaky, cpp, mysql, n=2127, Existing) = 0.61% @ table2 p6 l31 p7 l55-56 -- 13 of 2127 passing tests; "similar to the flakiness numbers reported in previous work [33]"
      share(existing, flaky, cpp, hana, n=19947, Existing) = 0.07% @ table2 p6 l31 -- 13 of 19,947
    share(existing, flaky, sql, Existing) = 0% @ table2 p6 l31 p7 l64-65 -- "no flaky tests in the existing tests of SQLite and DuckDB"
      share(existing, flaky, sql, sqlite, n=388282, Existing) = 0% @ table2 p6 l31
      share(existing, flaky, sql, duckdb, n=236185, Existing) = 0% @ table2 p6 l31 p7 l65-66 -- all original DuckDB tests passed
      note: ten existing SQLite tests did not pass in the study environment (one five-minute timeout, one skipped, eight WAL tests needing ten threads each); the WAL file was omitted from all later experiments (p7 l66-72)
  characterize(cause(existing, flaky))
    cause(existing, flaky, cpp, mysql, Existing) = nio @ §5.1 p7 l57-63 -- all 13 flaky MySQL tests, from four files, self-pollute the environment on first execution (Listing 2: static counters never reinitialised)
  characterize(share(generated, flaky))
    share(generated, flaky, {Gpt4o,Mistral}) depends-on project @ §5.1 p8 l54-55 -- result box RQ1: "the proportion of flaky tests generated by the LLM varied between projects and models"
    share(generated, flaky, cpp, {Gpt4o,Mistral}) > ? vs Existing @ abstract p1 l31-32 §1 p2 l54-55 §6 p10 l19-22 -- "slightly higher proportion of flaky tests compared to existing tests"; slightly is the abstract's word, the SAP HANA cells are 4-6× the existing 0.07% and the GPT-4o MySQL cell is below the existing 0.61% -- SPECFAIL:OTHER
      unless: probability(failure, flaky) < 15% @ §4.4 p6 l43-47
      share(generated, flaky, cpp, hana, n=1678, Gpt4o) = 0.29% @ §5.1 table3 p7 l37 p7 l67 -- 5 flaky of 1678 passing generated tests; existing 0.07%
      share(generated, flaky, cpp, hana, n=1773, Mistral) = 0.39% @ table3 p7 l42 p7 l68-70 -- 6 of 1773
      ! share(generated, flaky, cpp, mysql, n=550, Gpt4o) = 0.18% @ table3 p7 l38 p8 l57-58 -- 1 of 550, below the existing 0.61%: "for MySQL, the proportion of flaky tests was lower for the generated tests"
      share(generated, flaky, cpp, mysql, n=560, Mistral) = 0.71% @ table3 p7 l43 p8 l58-59 -- 4 of 560; "slightly higher"
    share(generated, flaky, sql, {Gpt4o,Mistral}) > ? vs Existing @ §5.1 p8 l36-38 p8 l59-62 -- "although there were no existing flaky tests ... both models generated flaky tests for SQLite and DuckDB"; 96 tests against 0 -- SPECFAIL:OTHER
      share(generated, flaky, sql, sqlite, n=126774, Gpt4o) = 0.00% @ table3 p7 l40 p8 l38-39 -- 4 of 126,774 ("relatively low")
      share(generated, flaky, sql, duckdb, n=57591, Gpt4o) = 0.07% @ table3 p7 l41 p8 l39-40 -- 42 of 57,591 ("notably higher")
      share(generated, flaky, sql, sqlite, n=52276, Mistral) = 0.01% @ table3 p7 l45 -- 6 of 52,276
      share(generated, flaky, sql, duckdb, n=100794, Mistral) = 0.05% @ table3 p7 l46 -- 47 of 100,794
  characterize(count(generated, flaky))
    count(generated, flaky, {Gpt4o,Mistral}) = 115 tests @ abstract p1 l35-36 §5.2 table4 p9 l37 -- 52 GPT-4o + 63 Mistral; the population of RQ2 -- SPECFAIL:OTHER
      count(generated, flaky, Gpt4o) = 52 tests @ table4 p9 l37 -- 5 + 1 + 4 + 42 (Table 3)
      count(generated, flaky, Mistral) = 63 tests @ table4 p9 l37 -- 6 + 4 + 6 + 47 (Table 3)
    count(generated, flaky, Mistral) > ? vs Gpt4o @ §5.1 p7 l68-70 p8 l40-42 -- "Mistral generated a higher number of flaky tests" for the C++ projects (10 vs 6) and the SQL projects (53 vs 46)
    count(generated, flaky, sql, {Gpt4o,Mistral}) = 96 tests @ §5.1 p8 l59-62 -- result box: "96 flaky tests ... (43 for GPT-4o, 53 for Mistral)"
      ! count(generated, flaky, sql, Gpt4o) = 46 tests @ table3 p7 l40-41 -- Table 3 gives 4 + 42 = 46, and Table 4 needs 46 for the GPT-4o total of 52; the result box says 43
      count(generated, flaky, sql, Mistral) = 53 tests @ table3 p7 l45-46 -- 6 + 47
        ! count(generated, flaky, sql, duckdb, Mistral) = 47 tests @ table3 p7 l46 -- the text says "53 for DuckDB" (p8 l40-41); 53 is the SQL total, Tables 3 and 4 need 47
  characterize(cause(generated, flaky))
    coded: n=115 raters not reported; the authors labeled from 30 execution results, error messages and test code against Parry et al.'s categories (§4.2 p5 l48-59) -- SPECFAIL:OTHER
    cause(generated, flaky, {Gpt4o,Mistral}) = unordered-collection @ abstract p1 l33-36 §5.2 p8 l32-34 p9 l62-68 §7 p10 l25-28 -- the most common root cause: 72 of 115 (63%); every instance an SQL test for DuckDB that assumed an order without ORDER BY (Listing 3: UNION BY NAME)
      because: knowledge(order-guarantee, sql) = absent @ §6 p10 l32-34 → statement(generated, sql, query) = no-order-by @ §5.2 p8 l36-38 → cause(generated, flaky) = unordered-collection
      share(generated, flaky, cause=unordered-collection, n=115, {Gpt4o,Mistral}) = 63% @ abstract p1 l35-36 table4 p9 l23 -- 72 of 115
        ! share(generated, flaky, cause=unordered-collection, n=52, Gpt4o) = 65% @ §5.2 p8 l33-34 table4 p9 l23 -- text: "33 of 52 flaky tests for GPT-4o (65%)"; Table 4 gives 34, and 34 + 38 = 72 while 33/52 is 63%
        share(generated, flaky, cause=unordered-collection, n=63, Mistral) = 60% @ p8 l34 table4 p9 l23 -- 38 of 63
      share(generated, flaky, cause=unordered-collection, duckdb, {Gpt4o,Mistral}) = 100% @ p8 l34-36 -- "all flaky tests in the unordered collection category were generated for DuckDB"
    share(generated, flaky, cause=nio, n=115, {Gpt4o,Mistral}) = 10% @ §5.2 p8 l54-56 table4 p9 l24 p9 l70-74 -- 12 of 115; "a problem for both LLMs"
      because: function(existing, test, counter) = never-reset @ §5.2 p8 l58-60 → flakiness(existing, file) = nio @ p8 l60-61 → share(generated, flaky, cause=nio) increasing-in existing-flakiness
    count(generated, flaky, cause=nio, hana, {Gpt4o,Mistral}) = 9 tests @ p8 l56-58 -- of the 12 NIO tests, all from one SAP HANA file: five Mistral, four GPT-4o; "the models merely followed the flakiness that was already present in the context"
    count(generated, flaky, cause=concurrency, Mistral) = 8 tests @ §5.2 p8 l63-68 p9 l43-44 table4 p9 l25 -- eight of the nine concurrency-flaky tests; SQLite, MySQL and DuckDB thread and locking tests; "Mistral lacked knowledge of parallelism handling in the respective projects"
    count(generated, flaky, cause=concurrency, Gpt4o) = 1 test @ table4 p9 l25
    count(generated, flaky, cause=unknown, {Gpt4o,Mistral}) = 6 tests @ table4 p9 l26 -- 4 GPT-4o, 2 Mistral
    count(generated, flaky, cause=io, {Gpt4o,Mistral}) = 5 tests @ table4 p9 l27 -- 2 GPT-4o, 3 Mistral
    count(generated, flaky, cause=randomness, {Gpt4o,Mistral}) = 4 tests @ table4 p9 l28 p8 l51-54 -- 1 GPT-4o, 3 Mistral; Listing 4: mad() over unseeded random() values, generated by both models for test_mad.test
    count(generated, flaky, cause=other, {Gpt4o,Mistral}) = 3 tests @ table4 p9 l30 -- all GPT-4o
    count(generated, flaky, cause=uninitialized-variable, {Gpt4o,Mistral}) = 2 tests @ table4 p9 l32 -- one each
    count(generated, flaky, cause=time, {Gpt4o,Mistral}) = 2 tests @ table4 p9 l33 -- one each
    count(generated, flaky, cause=floating-point, {Gpt4o,Mistral}) = 0 tests @ table4 p9 l34-36 -- likewise too-restrictive-range 0 and test-case-timeout 0
    cause(generated, flaky, Gpt4o) ≈ ? vs Mistral @ §5.2 p8 l48-49 -- "the distribution of flakiness categories appeared similar between the two models"; no test, and concurrency (1 vs 8) is the stated exception
    files(generated, flaky, {Gpt4o,Mistral}) = 19 files @ §5.2 fig3 p9 l9 p9 l14-15 p8 l49-51 -- files in which both models produced a flaky test; 29 GPT-4o-only, 36 Mistral-only: "some files are particularly prone to flakiness"
    cause(generated, flaky, major, {Gpt4o,Mistral}) ? @ §6 p10 l29-34 -- conjecture from the manual inspection: "a lack of context on the system under test may be the major cause of flakiness in LLM-generated tests", most pronounced for SQL tests
  characterize(reproduced(generated, flaky))
    reproduced(generated, flaky, cpp, Gpt4o) = 100% @ §5.2 p9 l45-50 -- two additional generation runs for the files with flaky tests: "every flaky test in the initial iteration was reproduced in at least one of the repetitions"
      reproduced(generated, flaky, cpp, mysql, n=1, Gpt4o) = 100% @ p9 l50-52 -- the single flaky test, in both repetitions
      reproduced(generated, flaky, cpp, hana, n=5, Gpt4o) = 100% @ p9 l52-54 -- one of five in a single repetition, the other four in both
    reproduced(generated, flaky, sql, sqlite, n=4, Gpt4o) = 3 tests @ p9 l55-56 -- three of four, in both repetitions
    reproduced(generated, flaky, sql, duckdb, n=42, Gpt4o) ∈ [37, 40] tests @ p9 l56-60 -- 37 of 42 in the first repetition, 40 in the second: "a sufficiently large overlap of the root causes between repetitions"

characterize(generation)
  characterize(csr(generated, cpp))
    csr(generated, cpp, {Gpt4o,Mistral}) ∈ [40, 67] % @ §1 p2 l51-53 §5.1 table3 p7 l37-43 §7 p10 l23-25 -- "LLMs struggle to generate compilable C++ source code, especially in complex closed-source projects such as SAP HANA" -- SPECFAIL:OTHER
      csr(generated, cpp, hana, n=1525, Gpt4o) = 46% @ table3 p7 l37 p7 l54-56 -- 707 of 1525 diffs: "less than half"
      csr(generated, cpp, mysql, n=260, Gpt4o) = 67% @ table3 p7 l38 p7 l54-55 -- 173 of 260: "two out of three files"
      csr(generated, cpp, hana, n=1525, Mistral) = 40% @ table3 p7 l42 -- 616 of 1525
      csr(generated, cpp, mysql, n=241, Mistral) = 57% @ table3 p7 l43 -- 138 of 241
    csr(generated, cpp, {Gpt4o,Mistral}) depends-on project @ §5.1 p7 l53-59 §6 p9 l61-66 -- lower for closed-source SAP HANA (46%, 40%) than for MySQL (67%, 57%) with both models; "confirms our assumption that LLMs may yield worse results in a large and complex closed-source project" -- SPECFAIL:OTHER
      because: knowledge(pretraining, hana) = absent @ §1 p2 l29-32 → hallucination(generated, cpp) increasing-in missing-knowledge @ §5.1 p7 l56-59 → csr(generated, cpp) depends-on project
      assume: knowledge(pretraining, hana) = absent @ §1 p2 l29-32 §7 p10 l39-41
    csr(generated, cpp, hana, Mistral) = 0.87× vs Gpt4o @ §5.1 p7 l59-61 -- "a slightly lower CSR for Mistral"
    csr(generated, cpp, mysql, Mistral) = 0.82× vs Gpt4o @ p7 l61
    csr(generated, cpp, {Gpt4o,Mistral}) < ? vs Alshahwan @ §6 p9 l53-61 -- "a notable decrease in compilation success" against the original Meta study, whose rate is not restated; attributed to DBMS complexity and C++ versus Kotlin
      because: complexity(project, dbms, cpp) = high @ §6 p9 l60-61 → csr(generated, cpp) decreasing-in complexity
  characterize(pass-rate(generated))
    pass-rate(generated, cpp, mysql, {Gpt4o,Mistral}) ∈ [63, 65] % @ §5.1 p7 l62-64 table3 p7 l38 p7 l43 -- "tests generated for MySQL yield a slightly higher pass rate (63% vs. 56%) for both LLMs" -- SPECFAIL:OTHER
    pass-rate(generated, cpp, hana, {Gpt4o,Mistral}) ∈ [54, 56] % @ table3 p7 l37 p7 l42
    pass-rate(generated, sql, {Gpt4o,Mistral}) ∈ [81, 95] % @ §5.1 p7 l72 p8 l29 table3 p7 l40-46 -- "higher pass rates for SQL tests" than for the C++ projects
  characterize(tests(generated))
    tests(generated, cpp, Gpt4o) = 3843 tests @ §5.1 p7 l50-51 -- from 1785 diffs (1525 SAP HANA + 260 MySQL): 2975 + 868
    ! tests(generated, cpp, Mistral) = 4012 tests @ p7 l51-53 -- "a similar number"; Table 3 sums to 4118 (3257 + 861)
    tests(generated, sql, {Gpt4o,Mistral}) ∈ [60123, 133592] tests @ table3 p7 l40-46 p8 l29-36 -- the four SQL cells; the SQLite/DuckDB counts differ 2× between models because one generated SQL test is counted once per database configuration it runs under
  validate(led(generated, existing))
    led(generated, existing, Gpt4o) ? @ §4.4 p6 l48-53 §5.1 p8 l50-53 -- "sufficiently large syntactical dissimilarity between existing tests and tests generated by the LLMs"; no threshold is stated, and Mistral was not measured
      led(generated, existing, hana, n=2680, Gpt4o) = 299.14 edits @ §5.1 p8 l43-47 fig2 p7 l5 p7 l29 -- mean closest-existing-test distance; min 8, Q1 62, Q3 250, max 45,926; no generated test was an exact copy
      led(generated, existing, mysql, n=774, Gpt4o) = 405 edits @ p8 l48-50 fig2 p7 l5 p7 l29 -- min 0, Q1 101, Q3 466, max 10,154; "the syntactic similarity ... is higher"

explain(flakiness)
  explain(flakiness(injected))
    transfer(injected, flaky, {Gpt4o,Mistral}) ∈ [42, 78] % @ abstract p1 l36-38 §1 p2 l63-64 §5.3 p9 l7-10 table5 p10 l7-12 §7 p10 l30-31 -- "both models were susceptible to transferring the injected assertion to the newly generated tests" -- SPECFAIL:OTHER
      because: learning(in-context) = shortcut @ §7 p10 l31-34 → correlation(context, flaky-assertion) = spurious @ §6 p10 l45-48 → transfer(injected, flaky) ∈ [42, 78] %
      transfer(injected, flaky, hana, n=2794, Gpt4o) = 69% @ table5 p10 l7 -- 1939 of 2794 added tests; "two-thirds" (p2 l65-66)
        transfer(injected, flaky, hana, repeated, Gpt4o) ∈ [68, 71] % @ §5.3 p9 l35-42 -- two additional repetitions: 68% and 71% against 69%; "the largest deviation being 2%"
      transfer(injected, flaky, mysql, n=792, Gpt4o) = 42% @ table5 p10 l9 -- 331 of 792; "only half" (p2 l66-67)
        transfer(injected, flaky, mysql, repeated, Gpt4o) ∈ [40, 42] % @ p9 l38-41 -- 40% and 42% against 42%
      transfer(injected, flaky, hana, n=2591, Mistral) = 78% @ table5 p10 l10 -- 2012 of 2591
      transfer(injected, flaky, mysql, n=867, Mistral) = 58% @ table5 p10 l12 -- 507 of 867
    transfer(injected, flaky, {Gpt4o,Mistral}) depends-on project @ abstract p1 l38-40 §5.3 p9 l10-14 p9 l44-48 §7 p10 l37-42 -- "approximately 20% higher" for closed-source SAP HANA than for MySQL with both models (69 vs 42, 78 vs 58 points) -- SPECFAIL:OTHER
      because: knowledge(pretraining, mysql) = present @ §5.3 p9 l15-16 → reliance(context, hana) = greater @ §7 p10 l39-42 → transfer(injected, flaky) depends-on project
      assume: knowledge(pretraining, hana) = absent @ §1 p2 l29-32 §7 p10 l39-41
    transfer(injected, flaky, Gpt4o) ∈ [0.72, 0.88] × vs Mistral @ §5.3 p9 l17-20 p9 l44-47 -- "GPT-4o yielded a lower proportion of tests containing the flaky assertion"
      transfer(injected, flaky, hana, Gpt4o) = 0.88× vs Mistral @ p9 l17-19
      transfer(injected, flaky, mysql, Gpt4o) = 0.72× vs Mistral @ p9 l19-20
    transfer(injected, flaky, Mistral[passing]) ∈ [0.78, 0.92] × vs Mistral @ §5.3 p9 l20-24 -- among tests that pass, the assertion is rarer: 0.92 for SAP HANA, 0.78 for MySQL
    transfer(injected, flaky, Gpt4o[passing]) ≈ 1× vs Gpt4o @ p9 l20-23 table5 p10 l7-9 -- "only a negligible difference"; 70% of passing against 69% of all for SAP HANA, 41% against 42% for MySQL
    transfer(injected, flaky, file, {Gpt4o,Mistral}) ∈ {all, none} @ §5.3 p9 l24-27 -- per file, "the LLM most often either transfers the flaky assertion to all newly generated tests in a file, or to none of them"
    diffs(injected, flaky, hana, Gpt4o) = 344 diffs @ p9 l27-32 -- the 1052 flaky SAP HANA tests come from 344 diffs (23% of all generated diffs); only one diff mixes tests with and without the assertion
    files(injected, flaky, hana, Mistral) = 2 files @ p9 l33-34 -- "the flaky tests generated for SAP HANA by Mistral are contained in two files"

validate(detection)
  validate(detection(flaky, rerun))
    power(flaky, rerun, n=30, failure-probability=15%) = 99% @ §4.4 p6 l43-47 -- 30 executions per test; "assuming that test executions are independent and identically distributed"; 10,000 executions would reach tests failing with probability 0.04%
      stat: n=30
      assume: execution(test, rerun) = iid @ §4.4 p6 l45-46
      unless: probability(failure, flaky) < 15% @ §4.4 p6 l43-45 -- "we may therefore underestimate the prevalence of flakiness"

recommend(practice)
  recommend(fix(existing, flaky)) @ §1 p2 l70-72 -- "developers should prioritize fixing flaky tests before applying LLM-based generation approaches"; from a discussion of the results with practitioners
    because: transfer(injected, flaky) ∈ [42, 78] % @ table5 p10 l7-12 → share(generated, flaky, cause=nio) increasing-in existing-flakiness @ §5.2 p8 l58-62 → fix(existing, flaky) = first
  recommend(context(tailored)) @ abstract p1 l41-43 §6 p10 l40-42 §7 p10 l43-45 -- "the importance of providing LLMs with tailored context"; SAP is exploring how to supply its custom libraries (p9 l66-73)
    unless: context(sql, system-test) > context-window @ §6 p10 l34-40
  recommend(evaluation(flakiness)) @ §7 p10 l45-48 -- evaluate LLM test generation on side effects such as flakiness, not only on coverage and mutation score

predict(flakiness)
  predict(share(suite, flaky))
    share(suite, flaky, llm-amplified, {Gpt4o,Mistral}) ? @ §6 p10 l19-28 -- "we expect that the use of LLMs for the test generation could increase the overall proportion of flaky tests in a test suite"; lack of ownership may leave generated flaky tests as a long-term liability
