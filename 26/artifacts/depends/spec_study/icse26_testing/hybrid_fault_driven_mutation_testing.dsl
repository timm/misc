paper: hybrid_fault_driven_mutation_testing
title: Hybrid Fault-Driven Mutation Testing for Python
venue: ICSE 2026
paper-version: arXiv 2601.19088v2
system: PyTation
name: system PyTation — hybrid static/dynamic mutation testing tool for Python implementing the seven anti-pattern operators
name: baseline CosmicRay — Cosmic Ray, general-purpose Python mutation testing tool [1]; run on 11 of the 13 benchmarks
name: config remfuncarg — RemFuncArg: remove one optional argument from a call
name: config remconvfunc — RemConvFunc: remove an explicit type-conversion call
name: config remelcont — RemElCont: remove one element from a container literal
name: config remexpcond — RemExpCond: remove one sub-condition from a compound condition
name: config chusedattr — ChUsedAttr: replace an accessed attribute with another attribute of the same object
name: config remattracc — RemAttrAcc: replace obj.attr with obj
name: config remmetcall — RemMetCall: replace obj.method() with obj
name: benchmark funcy — functional toolkit, Table 2 row 5, 96% line coverage
name: benchmark structlog — logging framework, Table 2 row 9
name: benchmark flask — web framework, Table 2 row 10
name: benchmark schedule — job scheduler, Table 2 row 2
name: benchmark marshmallow — serialisation library, Table 2 row 8
name: term anti-pattern — recurring Python coding practice that reduces reliability; each operator reverts a PySStuBs fix to its faulty form
name: term unique-mutants — mutants not dynamically subsumed by any mutant of the other tool (Definition 1, p8)
name: term cross-kill — killed mutants shared by both tools over the union of killed mutants (formula p8)
name: term test-overlap — tests killing mutants of both tools over the union of killing tests (formula p8)
pop: Benchmarks — open-source Python projects from GitHub with pytest suites, under active development or maintenance n=13
family: technique — technique, operators, candidates
family: inadequacies — inadequacies, mutation-score, survivors
family: mutants — equivalent-mutants, invalid-mutants
family: complementarity — complementarity, count, mutation-score, unique-mutants, cross-kill, test-overlap, association, survivors
family: overhead — runtime
family: benchmarks — loc, coverage

propose(technique)
  propose(technique(mutation, python))
    operators(mutation, python, anti-pattern, PyTation) = 7 operators @ abstract p1 l12-14 table1 p2 l4-14 §2 p2 l53-62 -- RemFuncArg, RemConvFunc, RemElCont, RemExpCond, ChUsedAttr, RemAttrAcc, RemMetCall; derived from PySStuBs single-statement bug/fix patterns [29]
    technique(mutation, python, hybrid, PyTation) ? @ abstract p1 l16-18 p2 l25-28 §3 p5 l31-52 -- static AST traversal plus DynaPyt runtime instrumentation; runtime heuristics prune likely-equivalent and uncovered candidates
      candidates(mutation, python, hybrid, by=operator, PyTation) depends-on analysis-mode @ §3.1 p5 l31-43 p5 l67-77 -- RemElCont and RemExpCond found statically; the other five need runtime traces
    technique(mutation, python, open-source, PyTation) = released @ p2 l29-32 p11 l9-12 -- github.com/SEatSFU/pytation with experimental data and scripts

find(inadequacies)
  find(inadequacies(tests, python))
    inadequacies(tests, python, PyTation) ? @ abstract p1 l25-28 p2 l39-41 p9 l30-33 -- RQ1: faults missed by existing suites, including in high-coverage projects
      assume: placement(mutants, covered-locations) independent-of killability @ §3.1.3 p6 l49-52 -- coverage-guided placement ensures executability only; execution alone does not kill
      mutation-score(tests, python, n=13, PyTation) = 88% @ §5.2.1 table3 p8 l23 p8 l63-67 -- mean over 13 projects; range 72–100%; 309 mutants per project on average
      mutation-score(tests, python, by=operator, n=13, PyTation) ∈ [58, 96]% @ table3 p8 l23 p8 l68-71 p9 l17-20 -- lowest for RemElCont, RemExpCond, RemFuncArg, RemConvFunc (58–84%); highest for ChUsedAttr, RemAttrAcc, RemMetCall
        mutation-score(tests, python, by=operator, n=13, PyTation[remelcont]) = 58% @ table3 p8 l23
        mutation-score(tests, python, by=operator, n=13, PyTation[remfuncarg]) = 77% @ table3 p8 l23
        mutation-score(tests, python, by=operator, n=13, PyTation[remexpcond]) = 82% @ table3 p8 l23
        mutation-score(tests, python, by=operator, n=13, PyTation[remconvfunc]) = 84% @ table3 p8 l23
        mutation-score(tests, python, by=operator, n=13, PyTation[remmetcall]) = 93% @ table3 p8 l23
        mutation-score(tests, python, by=operator, n=13, PyTation[chusedattr]) = 94% @ table3 p8 l23
        mutation-score(tests, python, by=operator, n=13, PyTation[remattracc]) = 96% @ table3 p8 l23
      survivors(tests, python, by=operator, PyTation[remconvfunc]) ≈ 16% @ p9 l4-8
        because: typing(python) = dynamic @ p9 l4-7 → errors(type, conversion-removed) = runtime-only → survivors(tests, python, by=operator) ≈ 16%
      survivors(tests, python, by=operator, PyTation[remfuncarg]) ≈ 23% @ p9 l9-12
        because: arguments(python, defaulted-or-variadic) = permitted @ p9 l9-12 → calls(argument-removed) = still-valid → survivors(tests, python, by=operator) ≈ 23%
      survivors(tests, python, by=operator, PyTation[remexpcond]) ≈ 18% @ p9 l13-16
        because: coverage(python, branch) = not-reported-by-default @ p9 l15-16 → conditions(compound, sub-clause) = untested → survivors(tests, python, by=operator) ≈ 18%
      survivors(tests, python, by=operator, PyTation[remmetcall]) > 0 @ p9 l20-24 -- "some mutants still survived"; Table 3 mean score 93%
        because: truthiness(python, object) = permissive @ p9 l22-24 → expression(call-removed) = valid → survivors(tests, python, by=operator) > 0
      survivors(tests, python, funcy, signature-repr, PyTation[remelcont]) = 1 mutant @ p9 l29-50 -- RemElCont on the kwargs generator expression survived despite 96% line coverage
        because: assertions(tests, behavioural) = missing @ p9 l48-50 → mutant(covered, idiomatic) = executed-not-checked → survivors(tests, python, funcy) = 1 mutant
      inadequacies(tests, python, idiomatic-code, PyTation) = observed @ p9 l25-28 -- Pythonic idioms impaired testability; recurring pattern among surviving mutants -- SPECFAIL:NO-NUMBER
      inadequacies(tests, python, exception-handling, PyTation) = observed @ p9 l51-55 -- exception handling, debugging logic and edge cases poorly tested; module-import coverage inflated while mutants there survived -- SPECFAIL:NO-NUMBER

reduce(equivalent-mutants)
  reduce(equivalent-mutants(mutation, python))
    equivalent-mutants(mutation, python, n=13, PyTation) = 1.61% @ §5.2.1 p9 l56-57 abstract p1 l31-33 -- mean per project; range 0–4.74%
      coded: raters=2 n=805 two independent non-author examiners inspected 20% of RQ1 mutants, at least 10 per operator per project (n derived: 20% of the 4,023 mutants in Table 3); no agreement statistic reported -- SPECFAIL:OTHER
      because: elements(container, removed) = unused @ p9 l60-62 → coercion(type, implicit) = behaviour-preserving @ p9 l62-64 → equivalent-mutants(mutation, python) > 0
    equivalent-mutants(mutation, python, n=13, PyTation) < 5.7% vs CosmicRay @ p9 l57-59 -- CosmicRay value (mean 5.7%, std-dev 7.6%) taken from Guerino et al. [20], not measured in this paper -- SPECFAIL:OTHER
    equivalent-mutants(mutation, python, pruned-candidates, PyTation) = 3.67% @ p9 l59-60 -- share of candidates pruned by runtime heuristics as likely equivalent before execution
      because: type(argument, runtime) = matches-conversion-result @ §3.1.2 p6 l17-23 → candidates(mutation, likely-equivalent) = skipped → equivalent-mutants(mutation, python) = reduced

bound(invalid-mutants)
  bound(invalid-mutants(mutation, python))
    invalid-mutants(mutation, python, share, PyTation) = 13% @ table4 p9 l8-14 p9 l25-26 -- sum of Table 4 "% of Total" column; text: "only a small fraction"; syntactic invalids rare, most arise at runtime; removed before scoring
    invalid-mutants(mutation, python, n=11, PyTation) = 29 mutants @ table5 p10 l20 -- mean per project over the 11 CosmicRay-compatible projects
    invalid-mutants(mutation, python, n=11, CosmicRay) = 51 mutants @ table5 p10 l20 p9 l38-44
    invalid-mutants(mutation, python, by=operator, PyTation[chusedattr]) = 313 mutants @ table4 p9 l8 p9 l26-28 -- 15.6% of ChUsedAttr mutants, 7.05% of all; largest source
    invalid-mutants(mutation, python, by=operator, PyTation[remelcont]) = 78 mutants @ table4 p9 l10 p9 l26-28 -- 66.1% of RemElCont mutants
    invalid-mutants(mutation, python, by=project, n=11, PyTation) ∈ [0, 178] mutants @ table5 p10 l9-19 p9 l19-21 -- text: "Flask, Marshmallow, and Schedule accounted for most invalids"; 8 of 11 projects have 9 or fewer
      because: binding(project, late) = heavy @ p9 l21-23 → references(attribute, post-mutation) = unresolved → invalid-mutants(mutation, python, by=project) = concentrated
      invalid-mutants(mutation, python, by=project, n=11, schedule, PyTation) = 178 mutants @ table5 p10 l10
      invalid-mutants(mutation, python, by=project, n=11, marshmallow, PyTation) = 98 mutants @ table5 p10 l15
      ! invalid-mutants(mutation, python, by=project, n=11, flask, PyTation) = 2 mutants @ table5 p10 l17 -- Table 5 gives Flask only 2 invalids, yet the text names Flask among the three projects holding most

characterize(complementarity)
  characterize(complementarity(python)) @ abstract p1 l25-31 p2 l43-46 p10 l30-42 -- RQ2: PyTation's mutants complement Cosmic Ray's: distinct behaviour under test, a novel fault model
    count(mutants, python, n=11, PyTation) = 248 mutants @ §5.2.2 table5 p10 l20 p9 l35-37 -- mean per project after removing invalids
    count(mutants, python, n=11, CosmicRay) = 2537 mutants @ table5 p10 l20 p9 l35-37
    mutation-score(tests, python, n=11, PyTation) = 89% @ table5 p10 l20 p9 l45-47 -- RQ2.1; range 77–100%
      note: p9 l51-52 calls PyTation's score "lower but still substantial" although 89% > 67%
    mutation-score(tests, python, n=11, CosmicRay) = 67% @ table5 p10 l20 p9 l45-47 -- range 0–100%
    unique-mutants(mutants, python, dynamic-subsumption, n=11, PyTation) = 69% vs CosmicRay @ §5.2.2 table5 p10 l20 p9 l56-58 -- RQ2.2: not dynamically subsumed by any Cosmic Ray mutant
    unique-mutants(mutants, python, dynamic-subsumption, n=11, CosmicRay) = 77% vs PyTation @ table5 p10 l20 p9 l58-59
    unique-mutants(mutants, python, scope, PyTation) ≈ 17% vs CosmicRay @ p10 l25-27 p10 l66-67 -- mutants in code scopes Cosmic Ray never mutated (smaller functions, return expressions)
    cross-kill(mutants, python, n=11, {PyTation, CosmicRay}) = 3.52% @ table5 p10 l20 p9 l63-64 p10 l23 -- mean; low rate read as behavioural diversity
      because: operators(mutation, anti-pattern) = distinct-fault-model @ p10 l23-27 → tests(killing) = different-per-tool → cross-kill(mutants, python) = low
      unless: count(mutants) = unequal-between-tools @ p10 l46-47 -- cross-kill is sensitive to differing mutant counts; read together with test overlap and correlation
    test-overlap(tests, python, n=11, {PyTation, CosmicRay}) = 9.24% @ table5 p10 l20 p10 l29-35 -- RQ2.3: tests killing Cosmic Ray mutants rarely killed PyTation's
    association(tests, mutants, python, {PyTation, CosmicRay}) = ns @ p10 l37-45 -- Pearson and Spearman on the test×mutant contingency table, Cramér's V on 2×2 tool–outcome tables; p > 0.05; coefficients not reported
      stat: test=pearson test=spearman test=cramers-v
    survivors(tests, python, structlog, maybe-timestamper, PyTation[remfuncarg]) = 1 mutant @ p10 l52-64 -- utc argument removed, defaulted to UTC, survived; Cosmic Ray's mutant in the same scope was killed

bound(overhead)
  bound(overhead(mutation, python))
    runtime(mutation, python, per-project, PyTation) = 66.76 min @ §5.2.3 p10 l43-45 -- RQ3: mean over 13 benchmarks; median 5.55 min
      stat: n=3
      runtime(mutation, python, per-project, PyTation) ∈ [0.35, 462.93] min @ p10 l51-53 -- best python-patterns, worst django-rest-framework
      runtime(mutation, python, per-project, identification, PyTation) = 211.56 s @ p10 l47-49 -- static 0.09 s, dynamic 211.47 s
      runtime(mutation, python, per-project, execution, PyTation) = 63.09 min @ p10 l45-50 -- mutation injection and test execution; the dominant phase
      runtime(mutation, python, per-project, post-processing, PyTation) = 1.41 µs @ p10 l50-51 -- as printed; "negligible"
    runtime(mutation, python, per-mutant, PyTation) ≈ 25.2 s/mutant vs CosmicRay @ p10 l53-55 -- CosmicRay 24.8 s/mutant; "comparable"
    runtime(mutation, python, per-mutant, CosmicRay) = 24.8 s/mutant @ p10 l53-55
    runtime(mutation, python, per-project, dynamic-analysis, PyTation) ≈ 3.5 min @ p10 l55-56 -- overhead of dynamic analysis alone; consistent with the 211.47 s above
    runtime(mutation, python, parallel, {PyTation, CosmicRay}) ? @ p10 l56-57 -- both tools support parallel execution, said to mitigate runtime cost; not measured
    note: timings averaged over three runs on an Apple M2 (8-core, 3.49 GHz), macOS 14.5, 16 GB RAM @ p8 l49-53

characterize(benchmarks)
  characterize(benchmarks(python))
    loc(python, Benchmarks) ∈ [700, 20K] LoC @ §5.1.1 p7 l45 -- text: mean 7.1K
    ! loc(python, Benchmarks) ∈ [745, 19729] LoC @ table2 p7 l6-21 -- Table 2: mean 6,517; disagrees with the text's 7.1K
    coverage(python, line, Benchmarks) ∈ [74, 99]% @ §5.1.1 p7 l46 -- text: mean 93%
    ! coverage(python, line, Benchmarks) ∈ [83, 99]% @ table2 p7 l6-21 -- Table 2: minimum 83 (blinker), mean 95; disagrees with the text's 74% and 93%
