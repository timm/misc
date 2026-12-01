paper: do_unit_proofs_work_an_empirical_stu
title: Do Unit Proofs Work? An Empirical Study of Compositional Bounded Model Checking for Memory Safety Verification
venue: ICSE 2026 (formal methods), Rio de Janeiro
paper-version: arXiv 2503.13762v1 (17 Mar 2025), 13 pages; p/l loci are pages and pdftotext -layout lines of that PDF (two-column, one layout line spans both columns; c1/c2 pick the column)
system: Systematic
name: system Systematic — the paper's systematic unit-proofing method (§4.2): bottom-up angelic modeling driven by CBMC v6.3.1 coverage and error reports, all loop bounds start at 1, scope limited to one source file, stop on the three objective completeness criteria (§4.2.2)
name: baseline FreeRTOSExpert — the 8 pre-existing FreeRTOS unit proofs written by FreeRTOS engineers (2020) for the same functional units (§4.3.4)
name: baseline AWS — AWS's unit-proofing practice as reported by Chong et al. [31]: one engineer-month for 1,500 lines of code
name: treatment Llm — generative-AI (LLM) help for writing unit proofs, piloted by the authors and not reported in detail (§6.2)
name: term unit-proofing — specification-based compositional BMC: a harness per functional unit that models its environment and fixes BMC bounds
name: term memory-safety — no memory accessed unless explicitly allocated and in valid scope [70]
name: term recreated — a known NVD memory-safety CVE re-introduced into its functional unit by reverting its patch (§4.3.1)
name: term new — a previously unknown memory-safety defect exposed while writing a proof and reported to maintainers
name: term intervention — a change beyond the systematic approach needed to expose a recreated defect: raised loop bound, expanded unit scope, raised string-length bound
name: term step — the four development steps of §4.2: setup (steps 1-2, initial proof and termination), coverage (step 3), modeling (step 4, variable and function models)
name: term formula-size — size of the SAT formula CBMC solves for the proof
name: term variable-model — precondition on an input or global variable (6 types, Table 2)
name: term function-model — stub for an undefined function (Type 1 return value by type, Type 2 return value by program semantics, Type 3 inputs and return value; Table 3)
name: term exit-condition — loop class by exit condition (Table 4): constant, data-length, linked-list-length, string-function, other
pop: Defects — NVD memory-safety CVEs in Zephyr (30 of 69), Contiki-ng (25 of 47), RIOT (28) and FreeRTOS (8), re-introduced into their functional units n=89 sampling=stratified
pop: Proofs — systematic unit proofs, one per functional unit, across 22 components and 11 protocol implementations n=73
pop: Timed — the last 21 proofs written, whose development time per step was logged; the first 52 built experience n=21 sampling=last
pop: NewDefects — previously unknown defects exposed by the proofs n=19
pop: VariableModels — variable models in the 73 proofs n=367
pop: FunctionModels — function models in the 73 proofs n=113
pop: Loops — loops that needed a custom unwinding bound n=92
pop: Expert — FreeRTOS functional units with an existing expert proof n=8
pop: Functions — all functions of the four OSes, measured with Lizard n=?
family: contribution — study, method, dataset, taxonomy, count
family: defects — share, count, severity
family: proof — size, models, share, bounds, cost, files, coverage, exec-time
family: cost — dev-time, exec-time, throughput, cost-effectiveness
family: tooling — quality, share
family: method — method, cost
family: dataset — count
family: verification — verification
family: approach — consistency
family: generality — size, complexity, cost, count, share
note: no artifact package was provided; the paper's artifact (https://github.com/anon-dim98/icse26-artifacts, §9 p11 l17-22) was not inspected, so there are no artifact: lines
note: the population is software, not people: every claim is about the one method Systematic applied by the authors; FreeRTOSExpert is the only comparator with data, AWS the only cited one with a number

# Contributions — first study, systematic method, taxonomy, dataset
novel(study)
  novel(study(unit-proofing, memory-safety)) vs [31, 73, 77] @ abstract p1 l31-32 §1 p1 c2 l55-64 p2 l48-51 §2.4 p3 c2 l4-13 -- "the first empirical study on unit proofing for memory safety verification"; experience reports [31, 73, 77] give only high-level descriptions without empirical validation; FV studies [24, 57, 62] do not address unit proofing
propose(method)
  propose(method(unit-proofing, memory-safety)) @ abstract p1 l32-35 §1 p1 c2 l68-69 p2 l4 p2 l39-46 §4.2 p4 c2 l13-67 fig2 p5 l6-7 -- a method that "leverages verification feedback and objective criteria"
    defines: "a unit proof is complete when it builds, executes and terminates; it covers all reachable lines of the functional unit; and every reported memory-safety violation is traced to an unknown and resolved with a refined model, or identified as a real bug and fixed" @ §4.2.2 p4 c2 l13-35
    method(unit-proofing, memory-safety, strategy=bottom-up, Systematic) = shown @ §4.2.1 p4 l61-66 p4 c2 l4-7 fig3 p6 l33-42 -- angelic modeling [37] and assume-guarantee reasoning [34]: the coverage report and error traces drive the models of unknown variables and functions
    ~ cost(unit-proofing, memory-safety, strategy=top-down) > ? vs strategy=bottom-up @ §4.2.1 p4 c2 l8-11 -- top-down accurate models first "depends on existing specifications or project-wide knowledge, increasing its potential cost"; not measured
propose(taxonomy)
  taxonomy(models, variable, Systematic) = {pointer-not-null, pointer-offset, allocation-size, integer-range, integer-relationship, conditional} @ table2 p8 l4-12 fig3 p6 l33-42
    coded: raters=2 n=73 two authors developed the taxonomy together, characterised the proofs independently, then harmonised; no agreement statistic (§7 p10 c2 l30-33)
  taxonomy(models, function, Systematic) = {return-by-type, return-by-semantics, input-and-return} @ table3 p8 l15-27
    coded: raters=2 n=73 as for variable models (§7 p10 c2 l30-33)
  taxonomy(loops, exit-condition, Systematic) = {constant, data-length, linked-list-length, string-function, other} @ table4 p8 l30-39
provide(dataset)
  provide(dataset(unit-proofing, memory-safety)) @ §1 p2 l52-53 §9 p11 l17-22
    count(unit-proofing, memory-safety, proofs, pop=Proofs, Systematic) = 73 @ abstract p1 l36-37 §1 p2 l5-6 §4.1.2 p4 l45-48 -- 73 functional units in four embedded OSes (FreeRTOS, Zephyr, Contiki-ng, RIOT), 22 components, 11 protocols
    count(unit-proofing, memory-safety, recreated, pop=Defects, Systematic) = 89 @ §1 p2 l7 §4.1.2 p4 l31-40 -- from 152 NVD defects (Zephyr 69, Contiki-ng 47, RIOT 28, FreeRTOS 8); Zephyr and Contiki-ng down-sampled to 30 and 25
    count(unit-proofing, memory-safety, new, pop=NewDefects, Systematic) = 19 @ §1 p2 l52-53 §9 p11 l20-21

# RQ1 — detection of recreated and new memory-safety defects
find(defects)
  find(defects(memory-safety)) @ abstract p1 l35-45 §5.1 p6 c2 l50-55
    share(memory-safety, recreated, detected, pop=Defects, Systematic) = 66/89 @ abstract p1 l43 §1 p2 l14-16 table1 p6 l9 §5.1 p6 l52-54 p7 l44-45 -- 74 %, "exposed systematically"; §8 p11 l10 rounds to ~75 %
      because: inputs(unit-proofing, verified) = all-satisfying-models @ §2.3.2 p3 l41-43 → violations(memory-safety, reachable) = reported @ §4.3.1 p5 l51-53 → share(memory-safety, detected) = 66/89
      assume: knowledge(proof-writer, defect) = blind @ §4.3.1 p5 l13-19
      unless: scope(unit) = single-source-file @ p7 l11-15 → access(memory, invalid, other-file) = outside-unit @ §2.3.1 p3 l22-25
      share(memory-safety, recreated, detected, intervention=any, pop=Defects, Systematic) = 74/89 vs intervention=none @ abstract p1 l43-44 table1 p6 l9-13 §6.1 p10 l9-11 -- 83 %: 8 more (9 %) once bounds or scope were raised by hand
        count(memory-safety, recreated, detected, intervention=loop-bound, pop=Defects, Systematic) = 4 @ table1 p6 l11 §5.1 p6 c2 l56-58 p7 l4-10 -- string copies into fixed-size buffers (and CVE-2020-14935, a buffer in a loop)
          because: bounds(loop, unwinding) = raised-only-for-coverage @ p7 l4-6 → coverage(string-copy) = already-full @ p7 l5 → count(memory-safety, detected) = 0
        count(memory-safety, recreated, detected, intervention=scope, pop=Defects, Systematic) = 3 @ table1 p6 l12 p7 l11-15 -- e.g. CVE-2024-4785: the invalid access sits in a child function in another source file
          because: scope(unit) = single-source-file @ p7 l11-13 → access(memory, invalid) = outside-unit @ p7 l13-14 → count(memory-safety, detected) = 0
        count(memory-safety, recreated, detected, intervention=string-length, pop=Defects, Systematic) = 1 @ table1 p6 l13 p7 l6-8 -- CVE-2023-6749 needed a string-length bound of 32, default 20
    share(memory-safety, recreated, missed, pop=Defects, Systematic) = 15/89 @ table1 p6 l14 §5.1 p6 c2 l54-55 -- 17 %
      count(memory-safety, recreated, missed, cause=memory-exhaustion, pop=Defects, Systematic) = 10 @ §1 p2 l16-17 table1 p6 l15-16 p7 l16-26 p7 l46-47 -- 11 %; 4 before the defect was re-introduced (3 memmove, 1 undefined function; removing it resolved), 6 after expanding the unit to one more file
        because: scope(unit) = expanded-by-one-file @ p7 l24-25 → memory(cbmc) = exhausted @ p7 l26 → count(memory-safety, missed) = 10
      count(memory-safety, recreated, missed, cause=undefined-api, pop=Defects, Systematic) = 2 @ table1 p6 l18 p7 l27-28 -- unsafe sprintf
        because: support(cbmc, sprintf) = none @ p7 l28 → count(memory-safety, missed) = 2
      count(memory-safety, recreated, missed, cause=timer-event, pop=Defects, Systematic) = 1 @ table1 p6 l19 p7 l28-31 -- CBMC does not support timer event processing
      count(memory-safety, recreated, missed, cause=modified-code, pop=Defects, Systematic) = 1 @ table1 p6 l17 p7 l28-30 -- target function substantially changed since the fix
      count(memory-safety, recreated, missed, cause=unknown, pop=Defects, Systematic) = 1 @ table1 p6 l20 p7 l31
    count(memory-safety, new, pop=NewDefects, Systematic) = 19 @ abstract p1 l44-45 §1 p2 l17-18 table1 p6 l22 §5.1 p6 c2 l54-55 p7 l32-34 p7 l44-45 -- in 73 verified functions
      count(memory-safety, new, os=riot, pop=NewDefects, Systematic) = 9 @ p7 l33
      count(memory-safety, new, os=zephyr, pop=NewDefects, Systematic) = 5 @ p7 l33
      count(memory-safety, new, os=contiki, pop=NewDefects, Systematic) = 5 @ p7 l33-34
      count(memory-safety, new, os=freertos, pop=NewDefects, Systematic) = 0 @ p7 l34-36
        ~ because: verification(freertos, functions) = done-by-freertos-team @ p7 l34-36 → count(memory-safety, new) = 0
      count(memory-safety, new, type=oob-read, pop=NewDefects, Systematic) = 12 @ table1 p6 l24
      count(memory-safety, new, type=oob-write, pop=NewDefects, Systematic) = 5 @ table1 p6 l23
      count(memory-safety, new, type=null-deref, pop=NewDefects, Systematic) = 1 @ table1 p6 l25
      count(memory-safety, new, type=underflow, pop=NewDefects, Systematic) = 1 @ table1 p6 l26
      count(memory-safety, new, fixed, pop=NewDefects, Systematic) = 5/19 @ p7 l36-41 -- fixed and assigned CVE identifiers; the rest under investigation
    severity(memory-safety, new, fixed, Systematic) > 8.0 cvss @ p7 l38-41 -- the five fixed defects' CVSS scores, "indicating high severity"

# RQ2 — size, models and loop bounds of the systematic proofs
characterize(proof)
  characterize(proof(unit)) @ §5.2 p7 l50-52 p8 l50-54
    size(unit, loc, pop=Proofs, Systematic) = 20 loc @ §5.2.1 p7 l54-58 fig4 p7 l19 p8 l50-51 -- mean proof size
      stat: mean=20 n=73
    size(unit, loc, pop=Proofs, Systematic) ≤ 50 loc @ p7 l56-58 p7 c2 l42-43 -- only five of 73 proofs exceed 50 lines; "realistic functional units in embedded software typically require small unit proofs, typically less than 50 lines, and only a few models"
      stat: q93=50 n=73
    size(unit, loc, pop=Proofs, Systematic) correlates-with size(function, loc) @ §1 p2 l24-25 §5.2.1 p7 l60-64 fig4 p7 l19 -- "a direct correlation": "larger units require proportionally larger proofs"
      stat: fit=r2=0.328
      size(unit, loc, per=function-loc, pop=Proofs, Systematic) ≈ 0.1 × @ p7 l62-64 -- "averaging approximately one-tenth of the unit's size"; per=function-loc stands in for a ratio of two measures -- SPECFAIL:OTHER
    models(unit, variable, pop=Proofs, Systematic) = 5 @ §5.2.1 p7 l66-69 fig5 p7 l37-39 p8 l50-51 -- mean
      stat: mean=5 n=73
    models(unit, function, pop=Proofs, Systematic) = 2 @ p7 l68-69 fig5 p8 l51 -- mean
      stat: mean=2 n=73
    models(unit, pop=Proofs, Systematic) increasing-in proof-size @ p7 l69-70 fig5 p7 l37-39
    share(unit, variable-model, type=pointer-not-null-or-allocation-size, pop=VariableModels, Systematic) = 76% @ §5.2.2 p7 l47-48 p8 l51-52 table2 p8 l12 -- RQ2 finding: "76 % of variable models can be derived statically"
      assume: derivation(variable-model, pointer-not-null) = static @ p7 l49-50 §6.2 p10 l46-50
      share(unit, variable-model, type=pointer-not-null, pop=VariableModels, Systematic) = 201/367 @ table2 p8 l12 §6.2 p10 l46-47 -- 55 %
      share(unit, variable-model, type=allocation-size, pop=VariableModels, Systematic) = 78/367 @ table2 p8 l8-11 -- 21 %: per-OS cells 31 + 9 + 32 + 6
      ! share(unit, variable-model, type=allocation-size, pop=VariableModels, Systematic) = 106/367 @ table2 p8 l12 -- printed Total cell; 106/367 is 29 %, not the printed 21 %, and the per-OS cells sum to 78
      ! share(unit, variable-model, type=allocation-size, pop=VariableModels, Systematic) = 22% @ §6.2 p10 l49-50 -- "22 % of derived models constrained buffer sizes"
    share(unit, variable-model, type=pointer-offset, pop=VariableModels, Systematic) = 13/367 @ table2 p8 l12 -- 4 %
    share(unit, variable-model, type=integer-range, pop=VariableModels, Systematic) = 37/367 @ table2 p8 l12 -- 10 %
    share(unit, variable-model, type=integer-relationship, pop=VariableModels, Systematic) = 32/367 @ table2 p8 l12 -- 9 %
    share(unit, variable-model, type=conditional, pop=VariableModels, Systematic) = 5/367 @ table2 p8 l12 -- 1 %
    share(unit, function-model, type=return-by-type, pop=FunctionModels, Systematic) = 86/113 @ §5.2.2 p7 l53-60 table3 p8 l27 -- 76 %; the text calls these "only return value modeling", though Type 2 (19) also models only the return value
      ! share(unit, function-model, type=return-unconstrained, pop=FunctionModels, Systematic) = 77% @ §5.2 p8 l52-53 -- RQ2 finding box; Table 3 gives 86/113 = 76 %
    share(unit, function-model, type=return-by-semantics, pop=FunctionModels, Systematic) = 19/113 @ table3 p8 l27 -- 17 %
    share(unit, function-model, type=input-and-return, pop=FunctionModels, Systematic) = 8/113 @ table3 p8 l27 -- 7 %
    cost(unit, modeling, memory-safety, pop=FunctionModels, Systematic) < ? vs scope=full-semantics @ §5.2.2 p7 l61-67 -- "memory safety verification primarily relies on return value modeling, reducing the cost compared to verification tasks requiring full semantic behavior modeling"; the alternative is not measured
      because: share(function-model, return-by-type) = 86/113 @ table3 p8 l27 → effort(modeling, input-behaviour) = avoided @ p7 l55-57 → cost(modeling, memory-safety) < ?
    share(unit, loop, bound=2-or-3, pop=Loops, Systematic) = 58/92 @ §5.2.3 p7 l70-71 p8 l42 table4 p8 l39 p8 l53-54 -- 63 %: 40 at b=2, 18 at b=3; RQ2 finding "63 % of loops require bounds <= 3"
    bounds(unit, loop, pop=Loops, Systematic) depends-on exit-condition @ p8 l42-48 p8 l54 table4 p8 l30-39
      bounds(unit, loop, exit-condition=constant, pop=Loops, Systematic) = full-unrolling @ table4 p8 l33 p8 l43 -- 33 loops; max b = 65
      bounds(unit, loop, exit-condition=data-length, pop=Loops, Systematic) ∈ [2, 3] @ table4 p8 l34 p8 l44-45 -- 13 loops: 10 at b=2, 3 at b=3
      bounds(unit, loop, exit-condition=linked-list-length, pop=Loops, Systematic) ∈ [2, 3] @ table4 p8 l35 p8 l44-45 -- 18 loops: 16 at b=2, 2 at b=3
      bounds(unit, loop, exit-condition=string-function, pop=Loops, Systematic) = max-string-length @ table4 p8 l36 p8 l45-48 -- 21 loops, max b = 65; memcmp loops take the memcmp size argument

# RQ3 and §6.1 — development and execution cost, cost-effectiveness
bound(cost)
  bound(cost(unit-proofing, memory-safety)) @ abstract p1 l45-47 §1 p2 l18-21 §5.3 p9 l29-33
    dev-time(unit-proofing, memory-safety, pop=Timed, Systematic) = 87 min @ abstract p1 l46 §1 p2 l19-20 -- mean over the 21 timed proofs; median 72 min (p2 l20-21, p8 c2 l33, p9 l30-31, p10 l18-19)
      stat: mean=87 median=72 n=21
      assume: experience(proof-writer) = gained-on-first-52-proofs @ §4.3.3 p5 l49-53
      note: durations exclude the one-time per-OS setup (build system, headers, compile flags; Zephyr's West build needed a full kernel build) (§5.3.1 p8 c2 l45-53)
      ! dev-time(unit-proofing, memory-safety, pop=Timed, Systematic) = 82 min @ §5.3 p9 l29-30 -- RQ3 finding box: "On average, unit proofs take 82 minutes to develop"
      dev-time(unit-proofing, memory-safety, step=modeling, pop=Timed, Systematic) > shown vs step=setup, step=coverage @ fig6 p8 l29 p8 c2 l32-35 §6.2 p10 l43-45 -- "significant time devoted to modeling unknown variables and functions"; "the most time-consuming aspect of unit proofing"
        ~ dev-time(unit-proofing, memory-safety, step=modeling, pop=Timed, Systematic) increasing-in unit-size @ p8 c2 l39-44 -- the two longest step-4 durations (4 h 15 min, 2 h) were for units of 412 and 766 LoC with 17 and 19 variable models; two points, and not ordered by size
          because: size(unit, loc) = large @ p8 c2 l39-40 → models(variable) increasing-in unit-size @ p7 l68-70 → dev-time(unit-proofing, step=modeling) increasing-in unit-size
    exec-time(unit-proofing, memory-safety, pop=Proofs, Systematic) = 61 s @ abstract p1 l46-47 §1 p2 l20-21 p9 l29-31 -- mean; median 25 s
      stat: mean=61 median=25 n=73
      exec-time(unit-proofing, memory-safety, pop=Proofs, Systematic) < 60 s @ §5.3.2 fig7 p8 c2 l55-57 p9 l18-19 -- 87.67 % of the proofs (64 of 73) finish in under 60 s
        stat: q87=60 n=73
        because: bounds(loop, unwinding) = minimal @ p8 c2 l57-58 → scope(unit) = limited @ p8 c2 l58 → exec-time(unit-proofing) < 60 s
      exec-time(unit-proofing, memory-safety, pop=Proofs, Systematic) ≤ 180 s @ p8 c2 l56-57 -- "only 5 taking longer than 3 minutes"
        stat: q93=180 n=73
    throughput(unit-proofing, memory-safety, loc-per-workday, Systematic) ≈ 1200 loc vs AWS, [47] @ §6.1 p10 l18-28 §8 p11 l11-12 -- extrapolated from the median proof (185 LoC of RIOT's _parse_options() in 72 min) over an 8-hour day; "significantly faster than other verification efforts, often measured in person-years [47]"
      because: knowledge(project-wide) = minimal @ p10 l23-26 → dev-time(proof, isolated) = short @ p10 l25-26 → throughput(unit-proofing, loc-per-workday) ≈ 1200 loc
      assume: rate(verification, loc-per-minute) independent-of unit-size
      throughput(unit-proofing, memory-safety, loc-per-workday, AWS) = 75 loc @ §2.4 p3 c2 l14-17 §6.1 p10 l26-28 -- [31]: a new engineer took one month to verify 1,500 lines
    cost-effectiveness(unit-proofing, memory-safety, Systematic) = ? @ abstract p1 l38-43 §1 p2 l50-51 §6.1 p10 l28-32 §8 p11 l12-14 -- "unit proofs are cost-effective" / "a cost-effective strategy for mitigating these defects"; evidenced by the detection share (RQ1) set against development and execution time (RQ3) and the cost of memory-safety defects [75] -- SPECFAIL:NO-NUMBER
      because: cost(defects, memory-safety) = high @ §1 p1 l58-63 p10 l28-30 → dev-time(proof) = 87 min @ p2 l19 → cost-effectiveness(unit-proofing, memory-safety) = ?
predict(effect)
  predict(effect(exec-time)) @ §4.3.3 p6 l47-50
    r2(exec-time, predictor=formula-size, pop=Proofs, Systematic) > r2(exec-time, predictor=program-size, pop=Proofs, Systematic) @ §1 p2 l25-28 §5.3.2 p9 l23-25 -- "verification formula size better predicts execution time than does program size"; data and charts only in the artifact
      r2(exec-time, predictor=formula-size, pop=Proofs, Systematic) = 0.852 @ p2 l28 p9 l24
      r2(exec-time, predictor=program-size, pop=Proofs, Systematic) = 0.029 @ p2 l28 p9 l24-25
      ! share(exec-time, formula-size, pop=Proofs, Systematic) = 85% @ §5.3 p9 l32-33 -- RQ3 finding box: "Verification formula size accounts for 85 % of the execution time"; R² = 0.852 is explained variance, not a share of the time
    recommend(effect(exec-time, formula-size)) @ p9 l25-27 -- formula size "can be used to predict the verification time and help when determining appropriate size of a functional unit"

# §6.1 — incremental verification
enable(verification)
  enable(verification(unit-proofing, memory-safety)) @ §6.1 p10 l12-14
    verification(unit-proofing, memory-safety, incremental, Systematic) = shown @ §6.1 p10 l12-17 p10 l32-36 -- "unit proofing supports incremental verification, enabling teams to uncover defects without verifying the entire code base": 19 new defects from proofs of 73 functions; "each unit proof contributes value"

# RQ4 — systematic vs expert-written FreeRTOS proofs
improve(proof)
  improve(proof(unit)) @ §1 p2 l29-33 §5.4 p9 l48-54 p9 c2 l16-19
    size(unit, pop=Expert, Systematic) < shown vs FreeRTOSExpert @ §1 p2 l29-33 fig8 p9 l45-46 -- "systematic unit proofs are smaller, faster, and achieve better coverage than those developed by project experts"; 8 pairs, values only in Figure 8, no test
    files(unit, scope, pop=Expert, Systematic) < shown vs FreeRTOSExpert @ §5.4 p9 l50-54 fig8 p9 l45-46 -- fewer files in scope
      unless: files(scope, included) = only-when-necessary @ p9 l56-57 → count(memory-safety, missed) = 3 @ p9 l58-60 table1 p6 l12
    models(unit, variable, pop=Expert, Systematic) < shown vs FreeRTOSExpert @ §5.4 p9 l52-54 fig8 p9 l45-46 p9 c2 l16-17 -- fewer modeled variables
      because: files(scope, included) = only-when-necessary @ p9 l56-57 → size(unit, functional) = smaller @ p9 l60-62 → models(unit, variable) < shown
    bounds(unit, loop, pop=Expert, Systematic) < shown vs FreeRTOSExpert @ §5.4 p9 l54 fig8 p9 l45-46 -- lower loop bounds
    exec-time(unit, pop=Expert, Systematic) < shown vs FreeRTOSExpert @ §5.4 p9 l54 fig8 p9 l45-46 p9 c2 l16-17 -- faster execution
      because: files(scope, included) = all-reachable @ p9 l60-62 → size(unit, functional) increasing-in files @ p9 l61-62 → exec-time(unit) < shown
    coverage(unit, pop=Expert, Systematic) > shown vs FreeRTOSExpert @ §5.4 p9 l54 p9 l65-67 fig8 p9 l45-46 p9 c2 l16-18 -- better coverage
      coverage(unit, harness=process-received-tcp-packet, pop=Expert, FreeRTOSExpert) = 10.76% @ p9 l66-68 p9 c2 l4-7
        because: assumption(packet-length) = fixed-invalid @ p9 c2 l4-6 → reachable(code, lines) = few → coverage(unit) = 10.76%
        unless: criterion(completeness, coverage) = used @ p9 c2 l6-7
      coverage(unit, harness=dns-parse-dns-reply, pop=Expert, FreeRTOSExpert) = 5.75% @ p9 c2 l7-9 -- "indicating a broader concern"
recommend(approach)
  recommend(approach(unit-proofing, systematic)) @ §5.4 p9 c2 l16-19 §3 p3 c2 l26-32 -- "Observed errors and inconsistencies in existing FreeRTOS proofs indicate the need for a uniform and systematic approach"
    consistency(approach, unit-proofing, systematic, packet-buffer, pop=Expert, FreeRTOSExpert) = shown @ p9 c2 l9-14 -- ProcessICMPPacket_harness.c models variable-length packet buffers with an upper bound, DNS_ParseDNSReply_harness.c fixed sizes; [21]: fixed sizes can hide defects triggered by smaller packets

# RQ5 and §7 — generalisability
characterize(generality)
  characterize(generality(functions)) @ §4.3.5 p6 c2 l33-45 §5.5 p9 c2 l46-63
    size(functions, nloc, sample=proved, pop=Functions, Systematic) > shown vs sample=all @ fig9 p9 c2 l40-42 §5.5 p9 c2 l47-50 -- "among the larger" functions in each OS (Lizard NLOC); distributions compared by plots only
    complexity(functions, ccn, sample=proved, pop=Functions, Systematic) > shown vs sample=all @ fig9 p9 c2 l40-42 p9 c2 l49-50 -- "more complex" (Lizard cyclomatic complexity)
    cost(functions, sample=remaining, Systematic) ≤ ? vs sample=proved @ §5.5 p9 c2 l50-59 p9 c2 l61-63 §7 p10 c2 l39-42 -- remaining functions "will require similarly sized or smaller unit proofs, fewer models, and overall similar or less effort"; "an upper bound on unit proof size and cost in embedded software"
      because: size(functions, sample=remaining) = smaller @ fig9 → size(unit-proof) increasing-in function-size @ fig4 p7 l60-64 → cost(functions, sample=remaining) ≤ ?
      assume: effort(verification) correlates-with size(program) @ §4.3.5 p6 c2 l39-41
      unless: r2(exec-time, predictor=program-size) = 0.029 @ p9 l24-25
    count(functions, components, pop=Proofs, Systematic) = 22 @ §4.1.2 p4 l45-48 §7 p10 c2 l42-44 -- "our approach was effective across the 22 diverse components"; also 11 protocol implementations
    ~ generality(functions, embedded, Systematic) = ? @ §7 p10 c2 l44-46 -- "the uniformity of functions in Figure 9 suggests broader generalizability to other embedded software"
      unless: architecture(software, event-driven-global-state) = absent @ §7 p10 c2 l51-55
  ~ share(memory-safety, recreated, detected, engineer=other, Systematic) ≈ ? vs engineer=authors @ §7 p10 c2 l46-51 -- "We believe that other engineers following our approach would achieve similar results"; four authors wrote proofs with clear stopping criteria

# §6.2 — tooling recommendations
recommend(tooling)
  recommend(tooling(unit-proofing)) @ §6.2 p10 l39-42
    share(unit-proofing, variable-model, type=pointer-not-null, pop=VariableModels, Systematic) = 55% @ §6.2 p10 l43-49 table2 p8 l12 -- "could be identified through static analysis of pointer usage [40, 55, 78]"
    share(unit-proofing, loop, exit-condition=constant-or-string-function, pop=Loops, Systematic) = 59% @ §6.2 p10 l54-60 table4 p8 l33-36 -- (33 + 21)/92 loops "could be inferred through static analysis of loop exit conditions and buffer accesses"
    recommend(tooling(unit-proofing, error-trace)) @ §6.2 p10 c2 l4-12 -- analyse error traces to generate models; precondition inference [27, 35, 63, 66] works only on formal logic or abstract states
    quality(unit-proofing, Llm) = ? @ §6.2 p10 c2 l18-22 -- LLMs piloted, "find them currently weak"; no data reported
      ~ because: nature(llm, output) = probabilistic @ p10 c2 l21 → examples(training, unit-proof) = rare @ p10 c2 l21-22 → quality(unit-proofing) = ?
