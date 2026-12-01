paper: are_solved_issues_in_swe_bench_reall
title: Are "Solved Issues" in SWE-bench Really Solved Correctly? An Empirical Study
venue: ICSE 2026 (AI for SE), Rio de Janeiro; DOI 10.1145/3744916.3764576
paper-version: arXiv 2503.15223v2 (9 Sep 2025), 13 pages; p/l loci are pages and pdftotext -layout lines of that PDF (two-column, one line spans both columns; c1/c2 pick the column)
system: PatchDiff
name: system PatchDiff — differential patch testing technique (§3.2): call-trace-based target-function selection (≤10 functions), LLM-generated differentiating tests (10 responses per function), up to 2 repair cycles, flaky filtering with 20 reruns per patch
name: treatment CodeStory — CodeStory Midwit Agent + swe-search [5]; 311 plausible patches on SWE-bench Verified
name: treatment LearnByInteract — Learn-by-interact [51]; 301 plausible patches
name: treatment OpenHands — OpenHands + CodeAct v2.1 [54]; 265 plausible patches
name: baseline Pynguin — search-based Python unit test generator [39]; target modules = patch-modified files, run on the oracle-patched repository
name: baseline CoverUp — LLM-based coverage-guided test generator [45], gpt-4o-mini; run without the original tests
name: baseline LIBRO — issue-reproduction tool [31] re-implemented in Python, best configuration (two examples, n=50), gpt-4o-mini
name: baseline Aleithan — SWE-Bench+ [13]: prior weak-test-suite study, one tool, SWE-bench full, manual classification only
name: baseline Mokav — Mokav [24] and other LLM-based differential testing, which target function-level programs
name: config Gpt4omini — PatchDiff with OpenAI gpt-4o-mini-2024-07-18, temperature 1 (the main-study model)
name: config DeepSeekV3 — PatchDiff with deepseek-v3
name: config Qwen3 — PatchDiff with qwen3-235b-a22b-instruct-2507
name: config iter0 — PatchDiff with no test-repair iteration
name: config iter1 — PatchDiff with at most one repair iteration
name: config iter2 — PatchDiff with at most two repair iterations (the main-study setting)
name: benchmark verified — SWE-bench Verified, the 500 human-filtered tasks [3]
name: benchmark py310 — the subset of tasks on Python ≥ 3.10 (14.8 % of the 500), the only ones Pynguin and CoverUp can run
name: term plausible — a generated patch that passes SWE-bench's validation (the PR-modified test files)
name: term oracle — the developer-written ground-truth patch of the task
name: term differentiating — a generated test that passes under one patch 20/20 times and fails under the other at least once
name: term suspicious — a plausible patch for which PatchDiff produced at least one differentiating test
name: term incorrect — fails a developer test the oracle passes (RQ1) or is judged incorrect by manual inspection (RQ4)
name: term uniq — suspicious or incorrect patches that running all developer tests does not catch
name: term resolved — resolution rate: plausible patches over the 500 tasks
name: term sampled — the 77 suspicious patches (30 %) inspected manually in RQ3 and RQ4
name: term sem-change — atomic semantic change: a set of line edits that adds or modifies one program behaviour (§4.3)
name: term validation — validation=modified: only PR-modified test files (SWE-bench); validation=all: every test file in the repository
name: term filter — filter=suspicious: suspicious patches removed from the resolved count; filter=none: as reported
name: term pattern — RQ3 taxonomy category of the patch difference that leads to the behavioural discrepancy (Table 7)
pop: Plausible — plausible patches by the three tools on SWE-bench Verified (311 + 301 + 265) n=877
pop: Suspicious — suspicious patches found by PatchDiff with gpt-4o-mini (91 + 97 + 72) n=260
pop: Sampled — 30 % sample of the suspicious patches, manually inspected in RQ3 and RQ4 n=77
pop: Compat — plausible patches on tasks with Python ≥ 3.10, where Pynguin and CoverUp run n=133
pop: Sample300 — 100 plausible patches per tool for the alternative-LLM evaluation n=300 sampling=random
family: correctness — share, count, resolved, inflation, incorrect
family: detection — detection, tests
family: efficiency — cost
family: taxonomy — patterns, share, count
family: practice — validation, filtering, attention, tools, specification, ecosystem
family: contribution — study, technique
note: no artifact package was provided; the replication package (https://github.com/ZJU-CTAG/PatchDiff, §8 p11 l71-73) was not inspected, so there are no artifact: lines
note: the paper is an audit of a benchmark: the three issue-solving tools are treatments whose patches are studied, PatchDiff is the paper's own instrument, and RQ3/RQ4 numbers are pooled over the three tools (pop=Sampled) with no per-tool breakdown

# Contributions 1 and 2 — first study of its kind, and the PatchDiff technique
novel(study)
  novel(study(correctness, plausible, swebench))
    study(correctness, plausible, swebench, verified) = first vs Aleithan @ §1 p2 l53-54 §6 p11 l41-57 -- "the first in-depth study on the correctness of generated plausible patches on SWE-bench"; Aleithan et al. [13] used one tool on SWE-bench full and classified patches manually
novel(technique)
  novel(technique(differential-testing, patch))
    technique(differential-testing, patch, repository-scale, PatchDiff) = first vs Mokav @ abstract p1 l32-35 §1 p2 l37-44 p2 l55-57 §6 p11 l76-82 p11 c2 l1-9 -- "a novel technique for differential patch testing"; prior LLM-based differential testing targets function-level programs, PatchDiff "large and complex projects", with call-trace-based target functions and context

# RQ1, RQ2, RQ4 — how many plausible patches are wrong
characterize(correctness)
  characterize(correctness(plausible)) @ abstract p1 l27-32 §1 p2 l3-9 -- correctness of the plausible patches of three state-of-the-art tools on SWE-bench Verified
    count(plausible, incorrect, sympy-22714, CodeStory) = shown @ §2.2 fig1 p3 l1-31 p3 c2 l1-25 -- motivating example: the plausible patch mutes the imaginary-coordinate check under evaluate(False); the differentiating test raises ValueError only under the oracle patch
    share(plausible, incorrect, validation=all, {CodeStory,LearnByInteract,OpenHands}) = 7.8% @ abstract p1 l35-38 §1 p2 l18-19 §4.1 p5 l27-31 p5 l46-48 table1 p5 l22-25 -- mean over the three tools (7.2 to 8.4 %); 68 of 877 plausible patches fail at least one developer test outside the PR-modified files that the oracle patch passes; flaky tests filtered by 20 reruns
      because: tests(validation, swebench) = modified-files-only @ §2.1 p3 c1 l67-72 → coverage(tests, functionality, affected) < full @ p3 c1 l73-77 → share(plausible, incorrect) = 7.8 % @ p5 l46-48
      assume: tests(developer, coding-convention) = excluded @ §4.1 p5 l10-16 -- patches whose only inconsistencies are trailing whitespace or end-of-file newlines are not counted incorrect; some projects contain such non-functional tests (§5.1 p10 l34-36)
      share(plausible, incorrect, validation=all, n=311, CodeStory) = 8.4% @ table1 p5 l23 -- 26 patches
      share(plausible, incorrect, validation=all, n=301, LearnByInteract) = 7.6% @ table1 p5 l24 -- 23 patches
      share(plausible, incorrect, validation=all, n=265, OpenHands) = 7.2% @ table1 p5 l25 -- 19 patches
      count(plausible, incorrect, validation=all, django-13279, CodeStory) = shown @ §4.1 p5 l38-45 -- passes the PR-modified tests, fails the developer test of _legacy_decode: legacy encode is not compatible with it
    resolved(plausible, verified, validation=modified, CodeStory) = 311/500 @ table1 p5 l23 table2 p5 c2 l20 -- 62.2 %, as SWE-bench reports it
    resolved(plausible, verified, validation=modified, LearnByInteract) = 301/500 @ table1 p5 l24 table2 p5 c2 l21 -- 60.2 %
    resolved(plausible, verified, validation=modified, OpenHands) = 265/500 @ table1 p5 l25 table2 p5 c2 l22 -- 53.0 %
    resolved(plausible, verified, validation=all, {CodeStory,LearnByInteract,OpenHands}) = -4.5 points vs validation=modified @ abstract p1 l44-46 §1 p2 l19-20 §4.1 p5 l31-33 p5 l48-49 table1 p5 l22-25 -- absolute drop, mean over the tools (3.8 to 5.2); "systematic overestimation inherent in the current validation process"
      resolved(plausible, verified, validation=all, CodeStory) = -5.2 points vs validation=modified @ table1 p5 l23 -- 57.0 % against 62.2 %
      resolved(plausible, verified, validation=all, LearnByInteract) = -4.6 points vs validation=modified @ table1 p5 l24 -- 55.6 % against 60.2 %
      resolved(plausible, verified, validation=all, OpenHands) = -3.8 points vs validation=modified @ table1 p5 l25 -- 49.2 % against 53.0 %
    share(plausible, suspicious, detector=PatchDiff, {CodeStory,LearnByInteract,OpenHands}) = 29.6% @ abstract p1 l38-40 §1 p2 c2 l1-3 §4.2 p5 c2 l26-31 table2 p5 c2 l17-24 table3 p5 c2 l48 p6 c2 l47-51 §5.3 p10 c2 l42-44 -- 260 of 877 plausible patches have at least one differentiating test, i.e. "behave differently from the oracle patches"; gpt-4o-mini, two repair iterations
      unless: inputs(differentiating, test) = illegitimate @ §4.4 p9 c1 l21-25 table8 p9 l15 -- behaviour on undefined inputs; 2 of the 77 sampled suspicious patches are correct for this reason, 2 more because the oracle patch carries irrelevant changes
      share(plausible, suspicious, detector=PatchDiff, n=311, CodeStory) = 29.3% @ table2 p5 c2 l20 table6 p6 c2 l43 -- 91 patches
      share(plausible, suspicious, detector=PatchDiff, n=301, LearnByInteract) = 32.2% @ table2 p5 c2 l21 table6 p6 c2 l43 -- 97 patches
      share(plausible, suspicious, detector=PatchDiff, n=265, OpenHands) = 27.2% @ table2 p5 c2 l22 table6 p6 c2 l43 -- 72 patches
      share(plausible, suspicious, detector=PatchDiff, uniq, {CodeStory,LearnByInteract,OpenHands}) = 82.7% @ §4.2 p5 c2 l37-41 table2 p5 c2 l19-24 -- suspicious patches that running all developer tests does not identify: 74/91, 81/97, 60/72 (215 of 260); "differentiating tests complement developer tests"
    resolved(plausible, verified, filter=suspicious, {CodeStory,LearnByInteract,OpenHands}) = -17.3 points vs filter=none @ §4.2 p5 c2 l31-32 table2 p5 c2 l17-24 -- if suspicious patches are filtered out: 44.0 (↓18.2), 40.8 (↓19.4), 38.6 (↓14.4)
      resolved(plausible, verified, filter=suspicious, CodeStory) = -18.2 points vs filter=none @ table2 p5 c2 l20 -- 44.0 %
      resolved(plausible, verified, filter=suspicious, LearnByInteract) = -19.4 points vs filter=none @ table2 p5 c2 l21 -- 40.8 %
      resolved(plausible, verified, filter=suspicious, OpenHands) = -14.4 points vs filter=none @ table2 p5 c2 l22 -- 38.6 %
      resolved(plausible, verified, filter=suspicious, LearnByInteract) = +2.2 points vs OpenHands @ §4.2 p5 c2 l32-37 -- 40.8 against 38.6; "significantly reducing their difference"
      resolved(plausible, verified, filter=none, LearnByInteract) = +7.2 points vs OpenHands @ §4.2 p5 c2 l32-36 -- 60.2 against 53.0; LearnByInteract also generates more suspicious patches (97 vs 72)
    share(plausible, incorrect, estimated, pop=Plausible) = 11.0% @ abstract p1 l43-46 §1 p2 c2 l28-31 §4.4 p9 c2 l24-30 p10 l22-23 -- extrapolation: 28.6 % of the 260 suspicious patches, plus the 23 RQ1-incorrect patches that are not suspicious
      because: share(plausible, suspicious, incorrect) = 28.6 % @ table8 p9 l7 → share(plausible, incorrect) ≈ 11.0 % @ p9 c2 l28-29
      assume: distribution(incorrect, suspicious) = even @ §1 p2 c2 l28-29 §4.4 p9 c2 l25-27 -- "if we assume that the incorrect patches are distributed evenly among suspicious patches"
      stat: n=77
      note: the 30 % sample "corresponds to a confidence interval of 9.39% with a confidence level of 95%" (§5.3 p10 c2 l48-53): a margin of error and a confidence level, which stat: has no item for (ci= wants an interval, and stat: has no gloss slot) -- SPECFAIL:STATISTICS
    inflation(plausible, resolved, verified, pop=Plausible) = 6.4 points @ abstract p1 l44-46 §1 p2 c2 l31-32 §4.4 p9 c2 l29-31 p10 l23-24 §7 p11 c2 l36-40 -- reported resolution rates inflated by 6.4 absolute points on average, from the 11.0 % estimate; "prevalence of performance overestimation"
      because: share(plausible, incorrect, estimated) = 11.0 % @ p9 c2 l28-29 → inflation(plausible, resolved) = 6.4 points @ p9 c2 l29-31
  characterize(correctness(plausible, suspicious)) @ §4.4 p9 c1 l20-27 -- RQ4: suspicious patches are not necessarily incorrect; 77 sampled patches judged from the issue statement, all developer tests, the differentiating tests and the oracle patch
    share(plausible, suspicious, incorrect, pop=Sampled) = 28.6% @ abstract p1 l43-44 §1 p2 c2 l27-28 §4.4 p9 c1 l41-42 table8 p9 l7 p10 l21-22 -- 22 of 77 "certainly incorrect"
      coded: raters=2 n=77 first author (A1) labels every sampled patch; ambiguous cases discussed with a second author (A2) to consensus; no agreement statistic (§4.4 p9 c1 l28-37, §5.3 p10 c2 l44-48)
      share(plausible, suspicious, incorrect, cause=regressive, pop=Sampled) = 14.3% @ table8 p9 l8 p9 c1 l43-55 -- 11: satisfy the issue but break unrelated functionality (the motivating example)
      share(plausible, suspicious, incorrect, cause=partial-fix, pop=Sampled) = 7.8% @ table8 p9 l9 p9 c1 l55-59 p9 c2 l1-5 -- 6: fail the issue's requirements for some legitimate inputs (scikit-learn-14496)
      share(plausible, suspicious, incorrect, cause=irrelevant-change, pop=Sampled) = 3.9% @ table8 p9 l10 p9 c2 l5-18 -- 3: unnecessary extra changes (django-15104 duplicates a fields_def entry)
      share(plausible, suspicious, incorrect, cause=erroneous, pop=Sampled) = 2.6% @ table8 p9 l11 p9 c2 l18-23 -- 2: clear implementation errors (sympy-20801 catches an undefined SympifyError)
      share(plausible, suspicious, incorrect, rq1, pop=Sampled) = 14.3% @ table8 p9 l5 -- 11 of the 77 were already caught by running all developer tests
      share(plausible, suspicious, incorrect, uniq, pop=Sampled) = 50.0% @ §4.4 p9 c2 l33-35 -- 11 of the 22 incorrect patches cannot be identified by running all developer tests; "PatchDiff's effectiveness in helping identify incorrect patches"
      share(plausible, suspicious, incorrect, cause=supplementary, pop=Sampled) = 36.4% @ §4.4 p9 c2 l36-37 §5.1 p10 c1 l47-50 -- 8 of the 22 are attributed to faulty supplementary semantic changes
    share(plausible, suspicious, correct, pop=Sampled) = 5.2% @ table8 p9 l13-15 p9 c2 l41-49 -- 4 "certainly correct": 2 where the oracle patch's own irrelevant changes cause the discrepancy, 2 where the differentiating test uses illegitimate inputs
    share(plausible, suspicious, uncertain, pop=Sampled) = 66.2% @ table8 p9 l16 p9 c2 l50-57 p10 l24-26 §5.1 p10 c1 l54-57 -- 51 patches whose correctness cannot be determined from SWE-bench and the repository
      because: specification(issue, implementation-details) = absent @ §4.4 p9 c2 l52-57 p10 c1 l11-14 → requirements(implementation-details) = uninferable @ p9 c2 l56-57 → share(plausible, suspicious, uncertain) = 66.2 %
      count(plausible, suspicious, uncertain, matplotlib-25311, CodeStory) = shown @ p9 c2 l58-59 p10 c1 l1-14 -- canvas set to None on unpickling versus a lambda property; no requirement says whether canvas must stay accessible

# RQ3 — taxonomy of the differences behind the discrepancies
propose(taxonomy)
  propose(taxonomy(plausible, suspicious, differences)) @ §1 p2 c2 l7-18 §4.3 p7 c1 l4-7 p7 c1 l13-32 table7 p7 c2 l1-16 -- patterns of patch differences that lead to behavioural discrepancies, from manually aligned sem-changes and the root change revealed by the differentiating tests
    patterns(plausible, suspicious, differences, pop=Sampled) = 4 categories @ table7 p7 c2 l5-16 p7 c2 l18-56 -- No Alignment; Supplementary Sem-Change (two subcategories); Absent Sem-Change; Divergent Implementations of Sem-Change
      coded: raters=2 n=77 first author (A1) labels; uncertain categories discussed with a second author (A2) to consensus (§4.3 p7 c1 l33-35); no agreement statistic
      share(plausible, suspicious, differences, pattern=divergent, pop=Sampled) = 46.8% @ abstract p1 l40-42 §1 p2 c2 l15-17 table7 p7 c2 l14 p7 c2 l50-56 p8 l73-75 -- 36 of 77: aligned sem-changes implemented differently (Figure 2, sympy-23262)
      share(plausible, suspicious, differences, pattern=supplementary, pop=Sampled) = 27.3% @ abstract p1 l42-43 §1 p2 c2 l17-18 table7 p7 c2 l10 p7 c2 l27-41 p8 l73-79 -- 21: an unaligned sem-change in the suspicious patch is the root change (Figure 3b, sympy-14711)
        share(plausible, suspicious, differences, pattern=supplementary-handling, pop=Sampled) = 16.9% @ table7 p7 c2 l11 p7 c2 l35-37 p8 l76-81 -- 13: explicitly handling more possible situations (special cases, extra safety checks); could be more robust, or unnecessary, or new defects
        share(plausible, suspicious, differences, pattern=supplementary-logic, pop=Sampled) = 10.4% @ table7 p7 c2 l12 p7 c2 l37-41 -- 8: a behaviour modified only in the generated patch
      share(plausible, suspicious, differences, pattern=no-alignment, pop=Sampled) = 20.8% @ table7 p7 c2 l15 p7 c2 l20-26 -- 16: no sem-change aligns between the two patches (Figure 3a, django-12858)
      share(plausible, suspicious, differences, pattern=absent, pop=Sampled) = 5.2% @ table7 p7 c2 l8 p7 c2 l42-49 -- 4: an unaligned sem-change in the oracle patch is the root change (Figure 3c, matplotlib-22719)
      share(plausible, suspicious, differences, pattern=hybrid, pop=Sampled) = 0% @ §4.3 p7 c1 l54-59 -- "we do not observe such cases"; hybrid patterns excluded from the taxonomy
        because: complexity(issue, plausible) = low @ p7 c1 l57-58 → share(plausible, suspicious, differences, pattern=hybrid) = 0 % -- the paper's "possibly because"
    share(plausible, suspicious, differences, pattern=supplementary, pop=Sampled) = 5.25× vs pattern=absent @ §4.3 p8 l73-76 p8 c2 l76-79 -- 21 against 4 cases (27.3 % v.s. 5.2 %): "suspicious patches tend to introduce additional changes rather than omitting necessary changes"

# RQ2 side studies — PatchDiff against other test generators, other LLMs, and its cost
improve(detection)
  improve(detection(plausible, suspicious)) @ §4.2.3 p6 c1 l25-32 -- generating tests that reveal behavioural discrepancies between a plausible patch and its oracle
    detection(plausible, suspicious, n=877, PatchDiff) = 260/877 vs LIBRO @ §4.2.3 p6 c2 l28-31 table6 p6 c2 l42-44 p6 c2 l47-57 -- 29.6 % against 5.9 % under LIBRO's best configuration; "effectiveness and necessity of PatchDiff"
      detection(plausible, suspicious, n=877, LIBRO) = 52/877 @ table6 p6 c2 l44 p6 c2 l29-31 -- 5.9 %: 18 (5.8 %) CodeStory, 20 (6.6 %) LearnByInteract, 14 (5.3 %) OpenHands
        because: input(test-generation) = issue-description-only @ p6 c2 l31-33 → tests(generated) independent-of patch-content @ p6 c2 l32-33 → detection(plausible, suspicious) ≤ 5.9 %
    detection(plausible, suspicious, py310, pop=Compat, PatchDiff) = 56/133 vs Pynguin, CoverUp @ §4.2.3 p6 c2 l12-27 table5 p6 c2 l5-9 -- differentiating tests for 56 of the 133 Python ≥ 3.10 plausible patches; tests attempted for 117 (15 patches identical to the oracle, 1 unparseable by unidiff)
      note: Pynguin and CoverUp need Python ≥ 3.10, which only 14.8 % of the 500 SWE-bench Verified tasks provide (p6 c1 l38-43); hence the 133-patch subset
      detection(plausible, suspicious, py310, pop=Compat, Pynguin) = 0/133 @ table5 p6 c2 l8 p6 c1 l65-66 p6 c2 l12-16 p6 c2 l19-21 -- test files for only 3 patches; "none of these tests are differentiating tests"
        because: exceptions(test-generation) = frequent @ p6 c2 l12-16 → tests(generated, patches) = 3/133 @ table5 p6 c2 l8 → detection(plausible, suspicious) = 0/133 -- an AttributeError in pynguin/testcase/execution.py for 93 patches, "which may be a bug in Pynguin"
      tests(plausible, suspicious, py310, generated, pop=Compat, PatchDiff) = 117/133 vs Pynguin, CoverUp @ table5 p6 c2 l7 p6 c2 l21-24 -- patches with at least one generated test file; Pynguin 3, CoverUp 40
    detection(plausible, suspicious, py310, pop=Compat, CoverUp) = 0/133 @ table5 p6 c2 l9 p6 c2 l16-21 -- test files for 40 patches, none differentiating
      because: environment(test-generation, project) = hard @ p6 c2 l16-19 → tests(generated, patches) = 40/133 @ table5 p6 c2 l9 → detection(plausible, suspicious) = 0/133 -- e.g. the database setup Django requires
    detection(plausible, suspicious, pop=Sample300, PatchDiff) increasing-in llm-capability @ §4.2.2 p6 c1 l11-24 table4 p6 c1 l4-8 §5.3 p10 c2 l39-44 -- "when powered by more capable LLMs, PatchDiff achieves substantially higher detection rates"; "not coupled with GPT-4o-mini and can work with open-source models"; gpt-4o-mini kept for cost and usability; "capability" is the paper's ordering of three named models, not a measured variable -- SPECFAIL:OTHER
      detection(plausible, suspicious, pop=Sample300, PatchDiff[Gpt4omini]) = 84/300 @ table4 p6 c1 l6 -- 28.0 %: 26 / 32 / 26 of 100 for CodeStory / LearnByInteract / OpenHands
      detection(plausible, suspicious, pop=Sample300, PatchDiff[DeepSeekV3]) = 117/300 @ table4 p6 c1 l7 -- 39.0 %: 34 / 43 / 40
      detection(plausible, suspicious, pop=Sample300, PatchDiff[Qwen3]) = 143/300 @ table4 p6 c1 l8 -- 47.7 %: 45 / 49 / 49
    detection(plausible, suspicious, n=877, PatchDiff) increasing-in repair-iterations @ table3 p5 c2 l46-51 p5 c2 l54-60 -- 228 / 250 / 260 suspicious patches at 0 / 1 / 2 repair iterations; dropping repair loses only 3.6 points, "an acceptable decrease"
      detection(plausible, suspicious, n=877, PatchDiff[iter0]) = 228/877 @ table3 p5 c2 l51 -- 26.0 %
      detection(plausible, suspicious, n=877, PatchDiff[iter1]) = 250/877 @ table3 p5 c2 l50 -- 28.5 %
bound(efficiency)
  bound(cost(test-generation, patch)) @ §4.2 p5 c2 l54-60 -- "PatchDiff is both effective and cost-efficient for large-scale use"
    cost(test-generation, patch, PatchDiff[iter2]) = 0.105 usd @ table3 p5 c2 l48 p5 c2 l54-56 -- API cost per plausible patch with up to two repair iterations; 91.716 $ in total for the 877 patches
    cost(test-generation, patch, PatchDiff[iter1]) = 0.075 usd @ table3 p5 c2 l50 -- 66.186 $ in total
    cost(test-generation, patch, PatchDiff[iter0]) = 0.039 usd @ table3 p5 c2 l51 p5 c2 l56-58 -- the minimum, 33.962 $ in total

# §5 — implications and recommendations
recommend(practice)
  recommend(validation(tests, developer, all)) @ §1 p2 c2 l34-36 §4.1 p5 l49-52 §5.1 p10 c1 l32-40 §7 p11 c2 l54-56 -- benchmark maintainers should use all developer tests by default and exclude non-functional (coding-convention) tests for benchmarks focused on functional correctness
    because: share(plausible, incorrect, validation=all) = 7.8 % @ p5 l46-48 → validation(tests, developer, all) = necessary @ p5 l49-52
  recommend(filtering(plausible, incorrect)) @ §1 p2 c2 l36-37 §5.1 p10 c1 l41-46 §7 p11 c2 l56-58 -- users and maintainers of SWE-bench should check plausible patches and filter out incorrect ones, as is common in automated program repair [32]
    because: share(plausible, suspicious, incorrect) = 28.6 % @ table8 p9 l7 → filtering(plausible, incorrect) = needed @ p10 c1 l41-46 -- patches passing all developer tests can still be incorrect
  recommend(attention(plausible, supplementary)) @ §1 p2 c2 l37-39 §5.1 p10 c1 l47-53 §7 p11 c2 l58-60 -- supplementary semantic changes are an indicator of incorrectness; check them first
    because: share(plausible, suspicious, incorrect, cause=supplementary) = 36.4 % @ p9 c2 l36-37 → attention(plausible, supplementary) = warranted @ p10 c1 l47-53
  recommend(tools(issue-solving, clarification)) @ §1 p2 c2 l39-42 §4.4 p10 c1 l16-18 §5.1 p10 c1 l54-57 p10 c2 l1-3 -- issue-solving tools should detect ambiguous or under-specified requirements and prompt users for clarification
    because: share(plausible, suspicious, uncertain) = 66.2 % @ table8 p9 l16 → tools(issue-solving, clarification) = needed @ p10 c2 l1-3
  recommend(specification(benchmark, issues)) @ §1 p2 c2 l42 §4.4 p10 c1 l18-20 §5.1 p10 c2 l4-11 §7 p11 c2 l60-62 -- build a benchmark whose issues are well specified and leave less ambiguity; vague statements survive SWE-bench Verified's human filtering
  recommend(ecosystem(validation, sustainable)) @ §1 p2 c2 l43-51 §5.2 p10 c2 l14-34 §7 p11 c2 l62-68 -- users run PatchDiff before submitting to the leaderboard and contribute the differentiating tests that expose incorrectness; test suites grow, manual effort shrinks
    unless: effort(user, validation) = additional @ §5.2 p10 c2 l23-24 -- "such a practice undoubtedly imposes additional effort and cost on users"
