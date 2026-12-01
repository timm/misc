paper: llm_based_automated_diagnosis_of_int
title: LLM-Based Automated Diagnosis Of Integration Test Failures At Google
venue: ICSE 2026 (AI for SE)
paper-version: arXiv 2604.12108v1 (13 Apr 2026), 12 pages; p/l loci are pages and pdftotext -layout lines of that PDF; two-column, so c1/c2 name the column of the line
system: AutoDiagnose
name: system AutoDiagnose — Auto-Diagnose: on every failing hermetic functional integration test it joins test-driver and SUT logs (INFO and above) by timestamp, prompts Gemini 2.5 Flash (temperature 0.1, top_p 0.8, no fine-tuning) with the Fig. 7 template, and posts a markdown finding with linked log lines to Critique
name: config filtered — planned variant (§8) that drops a log line when a similar line exists in a previous passing run of the test
name: baseline Manual — a developer diagnosing by hand from the test-driver and SUT logs; duration self-reported in Survey-2 (Fig. 1b)
name: baseline Tools — the 370 tools that posted at least 100 findings to Critique (Table 3); mostly deterministic lints, tests and style checks
name: baseline Traditional — statistical debugging, spectrum-based fault localization, delta debugging and failure sketching (§6), which need component-specific parsing rules or instrumentation
name: baseline AutoFL — Kang et al. [18], LLM-based fault localization from a failing unit test
name: baseline Passerine — Rondon et al. [41], LLM-agent bug fixing at Google
name: baseline EngineeringAgent — Maddila et al. [28], agentic repair of failing unit tests at Meta
name: term finding — a structured annotation a tool posts on a pending code change in Critique [47]; developers answer with Please fix (PF), Helpful (H) or Not helpful (N)
name: term feedback-rate — feedback reports over findings posted (Table 3)
name: term not-helpful-rate — N/(PF+H+N); Critique's guideline for a tool to keep posting is below 10%
name: term helpfulness-rate — H/(H+N)
name: term hermetic — integration test brought up entirely inside an isolated environment, no external services
name: term please-fix — PF: a reviewer asks the code author to act on the finding
pop: EngSat — Google-wide survey [5] of developers on internal developer tools, respondents n=6059
pop: Survey2 — follow-up survey on the frequency and diagnosis duration of unit vs integration test failures (Fig. 1), respondents n=116
pop: Survey3 — survey of teams on the kinds of integration tests they use (Fig. 2), respondents n=239
pop: Eval — integration test failures from 39 teams across Google, manually assessed by 3 expert developers (Table 1) n=71 sampling=random
pop: Failures — distinct failing integration tests diagnosed in production since May 2025 (Table 2) n=52635
pop: Interviewees — code-change authors who reported Helpful or Not helpful and reviewers who clicked Please fix, interviewed in person (§4.3, Fig. 8) n=11 sampling=self-selected
family: difficulty — rank, time, frequency, files, lines, causes, help, difficulty
family: diagnosis — scope, assistance, accuracy
family: cost — tokens, cost
family: adoption — count, rate
family: feedback — feedback-rate, not-helpful-rate, helpfulness-rate, rank, count, share
family: perception — usefulness, reception, sensitivity, expectation
family: maintainability — maintainability, robustness
note: no artifact package; Auto-Diagnose, Critique and the logs are Google-internal, so there are no artifact: lines
note: Figs. 1a, 1b and 2 are bar charts whose per-bucket percentages exist only in the image; the text gives the direction and the modal category, which is what the tree carries

characterize(difficulty)
  characterize(difficulty(diagnosis, test=integration))
    rank(diagnosis, test=integration, complaint, pop=EngSat) ≤ 5 @ §1 p1 c2 l52-55 §2.1 p2 c1 l51-54 -- "one of the top five most frequent complaints" in EngSat
    time(diagnosis, test=integration, pop=Survey2) > ? vs test=unit @ abstract p1 c1 l23-25 §1 p1 c2 l55-59 §2.1 p2 c2 l46-50 fig1b p2 c2 l33 -- "significantly more time diagnosing integration test failures"
      because: error(driver-log) = generic @ §2.4 p4 c1 l19-24 → files(logs, test=integration) = 16 @ p4 c1 l25-29 table2 p5 l26 → noise(logs, benign-errors) = high @ p4 c1 l30-38 → load(cognitive, diagnosis) = high @ p4 c1 l38-44 → time(diagnosis, test=integration) > ?
      time(diagnosis, test=integration, pop=Survey2) > 1 h @ §1 p1 c2 l55-59 §2.1 p2 c2 l46-50 fig1b -- "often more than an hour and sometimes longer than a day"; the share of respondents per duration bucket is only in the Fig. 1b image -- SPECFAIL:LOCUS
    difficulty(diagnosis, test=integration, pop=Interviewees) = shown @ §4.3 p7 c2 l38-40 fig8 p8 c1 l5-20 -- P-1, P-2, P-3: "very tricky", error "hidden deep down in some log file"
    causes(diagnosis, test=integration, difficulty) ∈ {generic-driver-error, log-volume, low-signal-to-noise} @ §1 p1 c2 l45-51 §2.4 p4 c1 l19-44 -- argued from practice, not measured; the driver log shows a timeout, many heterogeneous files, benign warnings and errors
    help(diagnosis, test=integration, manual) ∈ {colleagues, infra-team} @ §2.4 p4 c1 l46-52 -- "two of the most common ways"; asserted
  frequency(failure, test=integration, pop=Survey2) < ? vs test=unit @ §2.1 p2 c1 l58-60 p2 c2 l39-41 fig1a -- unit failures daily and weekly, integration failures monthly
    frequency(failure, test=integration, pop=Survey2) = monthly @ p2 c2 l39-41 fig1a
  frequency(failure, test=unit, pop=Survey2) ∈ {daily, weekly} @ §2.1 p2 c1 l58-60 p2 c2 l39 fig1a
  files(logs, per-failing-test, pop=Failures) = 16 files @ §1 p2 c1 l4-6 table2 p5 l25-26 §4.2 p5 c2 l42-43 -- median; "in line with the difficulties of diagnosing integration test failures"
    stat: median=16 mean=26
  lines(logs, per-failing-test, pop=Failures) = 2801 lines @ §1 p2 c1 l4-6 table2 p5 l27-28 §4.2 p5 c2 l43-45 -- median
    stat: median=2801 mean=11058
  rank(integration-test, use, type=functional, pop=Survey3) = 1 @ §2.2 p3 c1 l21-23 fig2 p3 c1 l11-14 -- "the most frequently used integration tests across Google"; the per-kind percentages are only in the Fig. 2 image -- SPECFAIL:LOCUS

novel(diagnosis(test=integration, llm))
  scope(diagnosis, test=integration, llm, AutoDiagnose) = first vs AutoFL, Passerine, EngineeringAgent @ abstract p1 c1 l26-28 §1 p2 c1 l7-15 §6 p10 c1 l27-36 -- prior LLM diagnosis and repair work, and its benchmarks, target unit-level faults; integration failures "remain largely under-explored"

provide(assistance)
  provide(assistance(diagnosis, code-review))
    assistance(diagnosis, code-review, in-time, AutoDiagnose) = shown @ abstract p1 c1 l29-32 §3 p4 c2 l35-45 fig5 p5 l13 fig6 p5 l35-36 -- runs automatically on a test failure; conclusion, investigation steps and most relevant log lines posted as a Critique finding with the lines as links

improve(accuracy)
  improve(accuracy(diagnosis, root-cause))
    accuracy(diagnosis, root-cause, test=integration, pop=Eval, n=71, AutoDiagnose) = 90.14% @ abstract p1 c1 l33-35 §1 p2 c1 l25-28 §4.1 p4 c2 l65-67 table1 p5 l44 §7 p10 c1 l55-58 -- conclusion or any reported log line gives accurate context for the root cause, as judged by 3 experts with five or more years on the integration-test infrastructure team
      coded: raters=3 n=71 disagreements resolved in a joint meeting; no agreement statistic reported
      because: capacity(llm, text-processing, summarization) = high @ abstract p1 c1 l43-45 §3 p4 c2 l61-63 → accuracy(diagnosis, root-cause) = high
      because: reasoning(prompt, step-by-step) = guided @ §3 p4 c2 l16-23 → constraints(prompt, negative) = strict @ p4 c2 l21-22 → diagnoses(speculative, incomplete, irrelevant) = avoided @ p4 c2 l22-23 → accuracy(diagnosis, root-cause) = high
      unless: logs(component, crashed) = lost @ §4.1 p4 c2 l68-72 p5 c1 l47-50
      unless: quality(logs, component) = low @ §5 p8 c2 l61-64
      assume: accuracy(diagnosis, root-cause) independent-of prompt-wording @ §5 p8 c2 l52-59
      assume: accuracy(diagnosis, root-cause) independent-of llm-version @ §5 p8 c2 l47-51
      accuracy(diagnosis, root-cause, test=integration, pop=Eval, n=71, AutoDiagnose) = 64/71 failures @ §4.1 p4 c2 l65-67 table1 p5 l44

find(bugs)
  find(bugs(infrastructure))
    bugs(infrastructure, log-saving, AutoDiagnose) = 2 bugs @ §4.1 p4 c2 l68-72 p5 c1 l47-50 §7 p10 c1 l59-60 -- the 7 misdiagnoses trace to two test-infrastructure bugs, both reported to the owning teams
      count(misdiagnosis, cause=driver-log-lost, AutoDiagnose) = 4/7 failures @ p4 c2 l70-72 -- test driver log files not saved when the driver crashed
      count(misdiagnosis, cause=sut-log-lost, AutoDiagnose) = 3/7 failures @ p5 c1 l47-49 -- SUT component log files not saved when the component crashed
      count(diagnosis, needs-more-logs, AutoDiagnose) ≈ 20 diagnoses @ §4.3 p7 c2 l50-55 -- production findings saying "more information is needed", due to the same bugs (P-9)

reduce(latency)
  reduce(latency(diagnosis))
    latency(diagnosis, test=integration, AutoDiagnose) < ? vs Manual @ §4.2 p5 c2 l37-41 -- "significantly faster than the time developers typically spend on debugging integration tests" (Fig. 1b: often more than an hour)
      latency(diagnosis, test=integration, finding, AutoDiagnose) = 56 s @ table2 p5 l23 p5 c2 l37-39 -- p50 time from failure to finding posted in Critique
        stat: median=56
      latency(diagnosis, test=integration, finding, p90, AutoDiagnose) = 346 s @ table2 p5 l24 p5 c2 l38-39 -- 90th percentile; no stat: item for a percentile other than the median -- SPECFAIL:STATISTICS

bound(cost)
  bound(cost(diagnosis))
    cost(diagnosis, AutoDiagnose) ? @ §4.2 p5 c2 l45-47 -- "highly cost effective"; no price given
      because: model(llm) = gemini-2.5-flash @ §3 p4 c2 l24-25 → cost(diagnosis) = low
      tokens(diagnosis, input, AutoDiagnose) = 110617 tokens @ table2 p5 l29 p5 c2 l45-46 -- mean per execution
        stat: mean=110617
      tokens(diagnosis, output, AutoDiagnose) = 5962 tokens @ table2 p5 l30 p5 c2 l46 -- mean per execution
        stat: mean=5962

characterize(adoption)
  characterize(adoption(diagnosis, production))
    count(diagnosis, production, tests, AutoDiagnose) = 52635 tests @ abstract p1 c1 l35-37 §1 p2 c1 l28-29 table2 p5 l21 §4.2 p5 c1 l57-59 -- distinct failing tests since the Google-wide launch in May 2025
    count(diagnosis, production, executions, AutoDiagnose) = 224782 executions @ table2 p5 l22 p5 c1 l58
    count(diagnosis, production, code-changes, AutoDiagnose) = 91130 changes @ table2 p5 l19 p5 c1 l57-58
    count(diagnosis, production, authors, AutoDiagnose) = 22962 authors @ table2 p5 l20 p5 c1 l58

bound(feedback)
  bound(not-helpful-rate(finding))
    not-helpful-rate(finding, AutoDiagnose) < 10% @ §4.2 p7 c1 l56-63 §7 p10 c2 l4-5 -- Critique's guideline for a tool to continue posting findings [47]
      not-helpful-rate(finding, AutoDiagnose) = 5.8% @ abstract p1 c1 l37-38 §1 p2 c1 l30-31 table4 p7 l30-33 §4.2 p7 c1 l61-63 -- "in line with the accuracy results of our manual evaluation"
        count(finding, feedback, type=not-helpful, AutoDiagnose) = 30 reports @ table4 p7 l30 p7 c1 l54 -- from 28 distinct authors

characterize(feedback)
  characterize(feedback(finding))
    feedback-rate(finding, AutoDiagnose) ≈ ? vs Tools @ §4.2 p7 c1 l42-48 -- "developers were engaged with Auto-Diagnose in line with other tool findings"
      feedback-rate(finding, AutoDiagnose) = 0.0023 @ table3 p7 l10 p7 c1 l45-46
      feedback-rate(finding, Tools) = 0.0012 @ table3 p7 l8-9 p7 c1 l46-47 -- median across all findings; mean 0.1042
        stat: median=0.0012 mean=0.1042 n=370
    rank(finding, feedback-rate, n=370, AutoDiagnose) = 134 @ table3 p7 l11 p7 c1 l44-46 -- among the 370 tools that posted at least 100 findings
    count(finding, feedback, AutoDiagnose) = 517 reports @ table4 p7 l17-19 p7 c1 l50-54 -- from 437 distinct developers on 458 code changes
      share(finding, feedback, type=please-fix, AutoDiagnose) = 84.3% @ table4 p7 l21-22 p7 c1 l52 -- 436 reports by 370 distinct reviewers
      share(finding, feedback, type=helpful, AutoDiagnose) = 9.9% @ table4 p7 l24-25 p7 c1 l52-53 -- 51 reports by 43 distinct authors
      share(finding, feedback, type=not-helpful, AutoDiagnose) = 5.8% @ table4 p7 l30-31 p7 c1 l54 -- 30 reports by 28 distinct authors
    helpfulness-rate(finding, AutoDiagnose) = 62.96% @ table4 p7 l26 §4.2 p7 c2 l4-8 §7 p10 c2 l5-8 -- H/(H+N); "lower compared to our manual evaluation with 90.14% accurate diagnoses": a comparison between two measures of the same subject has no slot -- SPECFAIL:OTHER
      because: motivation(report, negative-experience) = higher @ p7 c2 l9-12 → share(feedback, negative) = over-represented @ p7 c2 l12-17 → helpfulness-rate(finding) < accuracy
    rank(finding, helpfulness-rate, n=370, AutoDiagnose) = 14 @ abstract p1 c1 l38-39 table4 p7 l27 §4.2 p7 c2 l18-22 §7 p10 c2 l8-11 -- top 3.78% of the 370 tools posting findings, most of which are deterministic checks
      because: frustration(diagnosis, test=integration) = high @ §2.1 p2 c1 l51-54 → resonance(diagnosis, helpful) = high @ p7 c2 l23-26 → rank(finding, helpfulness-rate) ≤ 14

characterize(perception)
  characterize(perception(diagnosis, automatic))
    usefulness(diagnosis, automatic, pop=Interviewees, AutoDiagnose) = shown @ abstract p1 c1 l40-42 §4.3 p7 c2 l41-45 fig8 p8 c1 l22-27 p8 c1 l29-37 §7 p10 c2 l12-14 -- P-4, P-1, P-7: "no need to go into logs", "a great step forward"
    reception(diagnosis, automatic, workflow, pop=Interviewees, AutoDiagnose) = shown @ abstract p1 c1 l40-42 §4.3 p7 c2 l44-49 fig8 p8 c1 l39-42 §7 p10 c2 l12-16 -- P-7: the diagnosis appears inside Critique during code review; "typically welcomed by developers"
    sensitivity(diagnosis, automatic, unhelpful, pop=Interviewees) = shown @ §4.3 p7 c2 l55-61 fig8 p8 c1 l44-46 -- P-9; "developers are highly sensitive to unhelpful Auto-Diagnose findings, especially when ... surfaced automatically"
    perception(diagnosis, automatic) depends-on accuracy @ abstract p1 c1 l45-48 §4.3 p8 c1 l70-73 §7 p10 c2 l21-23 -- "the accuracy of the tool plays a critical role in this perception"
      because: findings(unhelpful, automatic) = in-workflow @ p7 c2 l58-60 → sensitivity(developer, unhelpful) = high @ p7 c2 l56-58 → perception(diagnosis) depends-on accuracy
    expectation(diagnosis, automatic, fix, pop=Interviewees) = shown @ §4.3 p7 c2 l62-64 p8 c1 l63-66 fig8 p8 c1 l48-49 §7 p10 c2 l14-16 -- P-3: "it should give me the fix"; developers now expect fixes, not only diagnoses

improve(maintainability)
  improve(maintainability(diagnosis, logs))
    maintainability(diagnosis, logs, heterogeneous, AutoDiagnose) > ? vs Traditional @ §6 p9 c1 l50-54 -- "inherently more robust and maintainable"; asserted, not measured
      because: parsing(logs, heterogeneous) = semantic @ p9 c1 l51-52 → rules(parsing, component-specific) = none @ p9 c1 l52-54 → maintainability(diagnosis, logs) > ?

predict(accuracy)
  predict(accuracy(diagnosis, root-cause))
    accuracy(diagnosis, root-cause, AutoDiagnose[filtered]) > ? vs AutoDiagnose @ §8 p10 c2 l28-34 -- planned: drop ERROR-level lines that also appear in a previous passing run; "we predict that this will improve the accuracy"
      because: lines(log, level=error, recovered) = confusing @ p10 c2 l28-32 → noise(logs) decreasing-in filtering @ p10 c2 l32-33 → accuracy(diagnosis, root-cause) increasing-in filtering
