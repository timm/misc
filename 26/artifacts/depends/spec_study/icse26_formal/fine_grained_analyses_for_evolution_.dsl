paper: fine_grained_analyses_for_evolution_
title: Fine-Grained Analyses for Evolution-Aware Runtime Verification
venue: ICSE 2026
paper-version: ICSE '26 camera-ready, ACM, 13 pages
system: FineMOP
family: approach — analysis, tool
family: performance — time
name: system FineMOP — Maven plugin embodying six fine-grained evolution-aware RV analyses
name: config mthd — method-level change analysis, results projected to the class level
name: config mthdnop — method-level analysis, no projection; re-monitors specs with events in impacted methods
name: config mthdfm — MthdNoP plus finer monitoring: only impacted methods signal events at runtime
name: config hybrid — method-level analysis that falls back to class level when that could be unsound
name: config hybridnop — Hybrid without projection to the class level
name: config fine — class-level analysis plus field/method reasoning that ignores 13 semantics-modifying change kinds
name: config best — per project, the fastest safe FineMOP analysis
name: config c1 — FineMOP analysis applied on top of Ps1c
name: config cl3 — FineMOP analysis applied on top of Ps3cl
name: config rts — combined with one of the four regression test selection tools
name: config starts — combined with STARTS (class-level static RTS)
name: config ekstazi — combined with Ekstazi (class-level dynamic RTS)
name: config finestarts — combined with FineSTARTS (STARTS skipping semantics-modifying changes)
name: config fineekstazi — combined with FineEkstazi (Ekstazi skipping semantics-modifying changes)
name: baseline Ps1c — ps_1^c from eMOP: class-level, most conservative, safe-by-design evolution-aware RV
name: baseline Ps3cl — ps_3^cl from eMOP: class-level, least conservative, unsafe-by-design but fast
name: baseline JavaMOP — evolution-unaware RV (TraceMOP version); re-monitors all specs in every revision
name: baseline IMOP — iMOP, instrumentation-driven evolution-aware RV [39]
name: term spec — formal specification of correct JDK API usage; 160 specs used
name: term safety — finding all new violations after a change
name: term affected — a spec with events in program elements impacted by a change
name: term instrumentation-dominated — project whose RV overhead is dominated by instrumentation, not monitoring
name: term rts-comparison — FineMOP alone vs JavaMOP plus an RTS tool, on 51 projects
name: term rts-combination — FineMOP plus an RTS tool, on 51 projects
pop: Projects — open-source Java GitHub projects, 33 monitoring-dominated from [38] and 35 instrumentation-dominated from [39] n=68 sampling=purposive
pop: Revisions — up to 20 revisions per project where Java files changed, code compiles, tests pass with and without JavaMOP n=1104 sampling=purposive
pop: RTSProjects — Projects on which Ekstazi and FineEkstazi run n=51 sampling=convenience

# ---------------------------------------------------------------- novelty, tool
novel(analysis(rv, evolution-aware, fine-grained)) vs [73, 112] @ p2 l9-12 c1 l68-70 c1 §6 p11 l9-11 c2 -- first six fine-grained analyses for evolution-aware RV
  because: granularity(analysis, change-impact) = class-level @ p1 l21-23 c2 → count(specs, unaffected, remonitored) > 0 @ p1 l23-27 c2 → analysis(rv, evolution-aware, fine-grained) = needed
provide(tool(rv, evolution-aware, fine-grained, rts-integration)) @ p2 l73-75 c1 §3.5 p6 l70-75 c1 -- Maven plugin: six analyses plus integration with four RTS tools

# ---------------------------------------------------------------- RQ1 speed
improve(performance(rv))
  increase(speedup(rv, evolution-aware))
    speedup(rv, evolution-aware, project, FineMOP) ≈ 1.7 × vs Ps1c @ abstract p1 l25-27 c1 p2 l39-41 c1 -- abstract gives only "up to 4.86x" -- SPECFAIL:STATISTICS
      stat: mean=1.7 q100=4.86 n=68
      because: granularity(analysis, change-impact) = method-level @ p1 l24-29 c2 → count(specs, affected) < class-level @ p3 l37-43 c1 → speedup(rv, evolution-aware) > 1
      assume: time(analysis, fine-grained) < time(remonitoring, avoided) @ p1 l36-40 c2
      artifact: cite [78,115,117] = extra fine-grained analysis time is often offset by lower end-to-end time; unsoundness mitigated by class-level fallback
      artifact: cite [34,69] = finer-grained analyses tend to be more costly and more unsafe
      unless: size(dependency-graph, method-level) > class-level @ p3 l61-68 c1 → time(analysis, fine-grained) > time(remonitoring, avoided)
      unless: time(rv, javamop) = fast @ p8 l37-41 c2 | changes = frequent-major, library-updates = regular
      speedup(rv, evolution-aware, project, FineMOP[mthdnop,c1]) ≈ 1.7 × vs Ps1c @ §4.2 p7 l58-61 c2 -- up to = max over projects -- SPECFAIL:STATISTICS
        stat: mean=1.7 q100=4.86 n=68
      wins(rv, evolution-aware, project, time-below-80pct, pop=Projects, FineMOP[best,c1]) = 50/68 vs Ps1c @ fig6 p8 l33-37 c1
      wins(rv, evolution-aware, project, speedup-2x, pop=Projects, FineMOP[best,c1]) = 14/68 vs Ps1c @ fig6 p8 l36-37 c1
      wins(rv, evolution-aware, project, outweighs-library-costs, FineMOP) = 67/68 vs Ps1c, Ps3cl @ §5 p10 l58-61 c2 -- all but one project
      ~ share(rv, evolution-aware, project, revisions-faster, FineMOP[best,c1]) = most vs Ps1c, Ps3cl @ fig8 p8 l28-31 c2 -- datasource-proxy; almost always faster
      count(rv, evolution-aware, project, trend=almost-always-faster, FineMOP[best]) = 25 @ fig8 p8 l41 c2
      count(rv, evolution-aware, project, trend=faster-than-ps1c-only, FineMOP[best]) = 16 @ fig8 p8 l32-34 c2 l41 c2
      count(rv, evolution-aware, project, trend=occasionally-slower, FineMOP[best]) = 4 @ fig8 p8 l34-41 c2
    speedup(rv, evolution-aware, project, FineMOP) ≈ 1.18 × vs Ps3cl @ p2 l42-46 c1 -- up to = max over projects -- SPECFAIL:STATISTICS
      stat: mean=1.18 q100=4.47 n=68
      unless: time(rv, evolution-aware) = fast @ §5 p10 l60-63 c2 → cost(analysis, extra) > savings(remonitoring)
      speedup(rv, evolution-aware, project, FineMOP[mthdnop,cl3]) ≈ 1.18 × vs Ps3cl @ §4.2 p7 l62-68 c2 -- up to = max over projects -- SPECFAIL:STATISTICS
        stat: mean=1.18 q100=4.47 n=68
      wins(rv, evolution-aware, project, time-below-80pct, pop=Projects, FineMOP[best,cl3]) = 13/68 vs Ps3cl @ fig7 p8 l37-39 c1
      wins(rv, evolution-aware, project, speedup-2x, pop=Projects, FineMOP[best,cl3]) = 2/68 vs Ps3cl @ fig7 p8 l39-41 c1
    speedup(rv, evolution-aware, project, FineMOP[mthdnop,c1]) ≈ 2.09 × vs JavaMOP @ §4.2 p7 l58-61 c2 -- up to = max over projects -- SPECFAIL:STATISTICS
      stat: mean=2.09 q100=6.77 n=68
    speedup(rv, evolution-aware, cumulative, FineMOP[mthdnop,c1]) ≈ 2 × vs JavaMOP @ §4.2 fig5 p7 l56-60 c2 -- fastest cumulatively of the analyses on Ps1c
    speedup(rv, evolution-aware, project, FineMOP[mthdnop,cl3]) ≈ 2.87 × vs JavaMOP @ §4.2 p7 l62-68 c2 -- up to = max over projects -- SPECFAIL:STATISTICS
      stat: mean=2.87 q100=7.31 n=68
    ! speedup(rv, evolution-aware, cumulative, FineMOP[mthdfm,c1]) < 1 × vs Ps1c @ §4.2 fig5 p7 l71-81 c2 -- slowest cumulatively on Ps1c
      because: cost(monitoring, disable, non-impacted-methods) = high @ p7 l75-79 c2 → speedup(rv, evolution-aware, cumulative) < 1 | project = instrumentation-dominated
      because: count(monitors, events) = fewest @ table3 p9 l72-75 c1 → cost(monitoring, disable) > savings(events, fewer) @ p9 l74-75 c1 → speedup(rv, evolution-aware, cumulative) < 1
    speedup(rv, evolution-aware, cumulative, instrumentation-excluded, FineMOP) > speedup(rv, evolution-aware, cumulative, FineMOP) @ fig5 p7 l79-83 c2 -- orange vs teal bars
    speedup(rv, evolution-aware, c1, FineMOP) > speedup(rv, evolution-aware, cl3, FineMOP) @ §4.2 p7 l70-71 c2 -- Ps3cl is already quite fast
    ~ speedup(rv, evolution-aware, other-class-level, FineMOP) ? @ §3.1 p3 l46-49 c2 -- results likely generalize to the other ten class-level analyses
    speedup(rv, evolution-aware, project, rts-comparison, FineMOP[best,c1]) ≈ 1.4 × vs max{JavaMOP[starts], JavaMOP[finestarts], JavaMOP[ekstazi], JavaMOP[fineekstazi]} @ §4.5 p10 l68-70 c1 -- up to = max over projects -- SPECFAIL:STATISTICS
      stat: mean=1.4 q100=12.3 n=51
      ! speedup(rv, evolution-aware, project, rts-comparison, FineMOP) = 12.3 × vs max{JavaMOP[starts], JavaMOP[finestarts], JavaMOP[ekstazi], JavaMOP[fineekstazi]} @ p2 l62-63 c1 -- intro states the per-project maximum as the result
      wins(rv, evolution-aware, project, rts-comparison, pop=RTSProjects, FineMOP[best,c1]) = 34/51 vs max{JavaMOP[starts], JavaMOP[finestarts], JavaMOP[ekstazi], JavaMOP[fineekstazi]} @ p10 l70-71 c1 p10 l5 c2
    speedup(rv, evolution-aware, rts-combination, FineMOP[rts]) > 1 × vs FineMOP, JavaMOP[rts] @ abstract p1 l29-30 c1 p2 l65-67 c1 -- FineMOP and RTS are complementary
      speedup(rv, evolution-aware, rts-combination, project, FineMOP[best,c1,rts]) ≈ 1.2 × vs max{JavaMOP[starts], JavaMOP[finestarts], JavaMOP[ekstazi], JavaMOP[fineekstazi]} @ §4.6 p10 l20-21 c2 -- up to = max over projects -- SPECFAIL:STATISTICS
        stat: mean=1.2 q100=3.5 n=51
        wins(rv, evolution-aware, rts-combination, project, pop=RTSProjects, FineMOP[best,c1,rts]) = 31/51 vs JavaMOP[rts] @ p10 l21-22 c2
  explain(speedup(rv, evolution-aware))
    speedup(rv, evolution-aware, rts-combination, test-selection) < speedup(rv, evolution-aware, rts-combination, spec-reduction) @ §4.6 p10 l37-41 c2 -- combination benefits more from fewer specs than from fewer tests
    ~ speedup(rv, evolution-aware, instrumentation-dominated, FineMOP) < speedup(rv, evolution-aware, instrumentation-dominated, IMOP) @ §5 p11 l7-10 c1 -- FineMOP alone may not offer as much speedup as iMOP
      because: instrumentation(specs, first-revision) = entire-codebase @ p11 l12-14 c1 → instrumentation(specs, unaffected) = not-undoable @ p11 l14-18 c1 → speedup(rv, evolution-aware, instrumentation-dominated) = limited
  reduce(time(rv, evolution-aware))
    time(rv, evolution-aware, project, FineMOP) = -5.68 min vs Ps1c @ p2 l39-41 c1 -- up to 45.02 minutes faster
      stat: mean=-5.68 q0=-45.02 n=68
    time(rv, evolution-aware, project, FineMOP) = -1.14 min vs Ps3cl @ p2 l43-45 c1 -- up to 41.85 minutes faster
      stat: mean=-1.14 q0=-41.85 n=68
    time(rv, evolution-aware, all-projects, FineMOP[best,c1]) = -6.44 h vs Ps1c @ p2 l48-49 c1 §4.2 p8 l21-24 c1
    time(rv, evolution-aware, all-projects, FineMOP[best,c1]) = -9.56 h vs JavaMOP @ §4.2 p8 l21-24 c1
    time(rv, evolution-aware, all-projects, FineMOP[best,cl3]) = -1.29 h vs Ps3cl @ p2 l49-51 c1 p8 l26-28 c1
    time(rv, evolution-aware, all-projects, FineMOP[best,cl3]) = -12.3 h vs JavaMOP @ p8 l26-28 c1
    time(rv, evolution-aware, cumulative, FineMOP[mthdnop,cl3]) = 38.0 % vs JavaMOP @ §4.2 fig5 p7 l62-66 c2 -- share of JavaMOP time
    ! time(rv, evolution-aware, project, library-update-heavy, FineMOP[best,c1]) > 0 vs Ps1c, Ps3cl @ §5 p10 l50-58 c2 -- P10, P60, P65 are slower than both baselines
      because: share(revisions, library-update) ∈ [35, 75] % @ p10 l55-56 c2 → count(specs, remonitored, all-classes) = all @ p10 l51-54 c2 → time(rv, evolution-aware) > 0
    time(rv, evolution-aware, all-projects, rts-combination, FineMOP[rts]) = -2.0 h vs FineMOP @ p2 l66-67 c1
    time(rv, evolution-aware, all-projects, rts-combination, FineMOP[rts]) = -2.9 h vs JavaMOP[rts] @ p2 l66-67 c1 -- "RTS plus RV"; which RTS tool is not said
    time(rv, evolution-aware, all-projects, rts-combination, FineMOP[best,c1,starts]) = -2.5 h vs JavaMOP[starts] @ §4.6 p10 l22-24 c2
    time(rv, evolution-aware, all-projects, rts-combination, FineMOP[best,c1,finestarts]) = -2.5 h vs JavaMOP[finestarts] @ §4.6 p10 l24 c2
    time(rv, evolution-aware, all-projects, rts-combination, FineMOP[best,c1,ekstazi]) = -2.9 h vs JavaMOP[ekstazi] @ §4.6 p10 l24-25 c2
    time(rv, evolution-aware, all-projects, rts-combination, FineMOP[best,c1,fineekstazi]) = -1.5 h vs JavaMOP[fineekstazi] @ §4.6 p10 l25-26 c2

# ---------------------------------------------------------------- relative overheads (RQ4, RQ5)
reduce(overhead(rv, relative))
  overhead(rv, relative, rts-comparison, FineMOP[best,c1]) = 5.8 × vs JavaMOP, JavaMOP[starts], JavaMOP[finestarts], JavaMOP[ekstazi], JavaMOP[fineekstazi] @ §4.5 p10 l63-68 c1 -- relative to tests without RV; FineMOP outperforms all RTS+JavaMOP combinations
    stat: n=51
  overhead(rv, relative, rts-comparison, JavaMOP) = 12.4 × @ §4.5 p10 l63-65 c1
  overhead(rv, relative, rts-comparison, JavaMOP[starts]) = 9.4 × @ §4.5 p10 l63-65 c1
  overhead(rv, relative, rts-comparison, JavaMOP[finestarts]) = 8.8 × @ §4.5 p10 l63-65 c1
  overhead(rv, relative, rts-comparison, JavaMOP[ekstazi]) = 10.7 × @ §4.5 p10 l63-65 c1
  overhead(rv, relative, rts-comparison, JavaMOP[fineekstazi]) = 9.3 × @ §4.5 p10 l63-65 c1
  overhead(rv, relative, rts-combination, FineMOP[best,c1,finestarts]) = 6.4 × vs JavaMOP[finestarts] @ §4.6 fig10 p10 l17-20 c2 -- fastest combination on average
bound(overhead(rv, rts-analysis))
  overhead(rv, rts-analysis, share-of-end-to-end, FineMOP[best,c1,rts]) = 1.2 % @ §4.6 p10 l26-28 c2
  overhead(rv, rts-analysis, share-of-end-to-end, FineMOP[best,cl3,rts]) = 1.5 % @ §4.6 p10 l26-28 c2
characterize(overhead(rv, evolution-aware, dynamic-analysis))
  overhead(rv, evolution-aware, dynamic-analysis) ≥ 2 × @ §3.1 p3 l57-59 c1 -- argued, not measured: design justification for static analysis
    because: runs(tests, dynamic-analysis) = 2 → overhead(rv, evolution-aware, dynamic-analysis) ≥ 2 ×

# ---------------------------------------------------------------- RQ2 precision
reduce(prevalence(rv, evolution-aware, specs, affected))
  defines: "Precision: re-monitoring only affected specs"
  count(rv, evolution-aware, specs, affected, revision, FineMOP) = -33 % vs Ps1c @ abstract p1 l26-27 c1 p2 l40-41 c1 -- up to 81.04% fewer
    stat: mean=-33 q0=-81.04
    share(rv, evolution-aware, specs, affected, revision, FineMOP[mthdnop,c1]) = 67.0 % vs Ps1c @ §4.3 table3 p9 l15 c1 l53-57 c1 -- lowest; MthdFM equal
  count(rv, evolution-aware, specs, affected, revision, FineMOP) = -29.91 % vs Ps3cl @ p2 l44-45 c1 -- up to 80.3% fewer
    stat: mean=-29.91 q0=-80.3
    share(rv, evolution-aware, specs, affected, revision, FineMOP[mthdnop,cl3]) = 70.09 % vs Ps3cl @ §4.3 table3 p9 l15 c1 l53-57 c1
  count(rv, evolution-aware, specs, affected, revision, FineMOP[mthdnop]) = -28.1 % vs FineMOP[mthd] @ §4.3 p9 l58 c1 -- 17.8 fewer specs per revision
  count(rv, evolution-aware, specs, affected, revision, FineMOP[hybridnop]) = -26.5 % vs FineMOP[hybrid] @ §4.3 p9 l59 c1 -- 16.9 fewer specs per revision
    because: projection(class-level) = absent @ p6 l11-15 c1 → count(specs, affected, unaffected-methods) = 0 → count(rv, evolution-aware, specs, affected) < projected
  count(rv, evolution-aware, specs, affected, revision, FineMOP[hybrid]) ≈ count(rv, evolution-aware, specs, affected, revision, FineMOP[mthd]) @ §4.3 p9 l60 c1
reduce(share(rv, evolution-aware, classes, impacted))
  share(rv, evolution-aware, classes, impacted, FineMOP[mthd,c1]) = 72.21 % vs Ps1c @ §4.3 table3 p9 l16 c1 l65-67 c1 -- fewest; Mthd, MthdNoP, MthdFM equal
    stat: mean=72.21 q0=32.02
  share(rv, evolution-aware, classes, impacted, FineMOP[mthdnop,cl3]) = 57.8 % vs Ps3cl @ §4.3 table3 p9 l16 c1 l65-68 c1
    stat: mean=57.8 q0=16.76
  share(rv, evolution-aware, classes, impacted, FineMOP[mthd]) < share(rv, evolution-aware, classes, impacted, FineMOP[fine]) @ §4.3 table3 p9 l68-69 c1 -- method-level reasoning more precise than Fine and Hybrid
reduce(prevalence(rv, evolution-aware, monitors))
  share(rv, evolution-aware, monitors, FineMOP[mthdfm,c1]) = 64.22 % vs Ps1c @ §4.3 table3 p9 l17 c1 l72-73 c1 -- fewest monitors
  share(rv, evolution-aware, monitors, FineMOP[mthdnop,c1]) = 66.42 % vs Ps1c @ table3 p9 l17 c1 l75-77 c1 -- next fewest, yet greatest overall time savings
  share(rv, evolution-aware, monitors, FineMOP[cl3]) ∈ [99.0, 99.26] % vs Ps3cl @ table3 p9 l17 c1 p9 l21-23 c2 -- only marginal reduction on Ps3cl
  count(rv, evolution-aware, monitors, rts-combination, FineMOP[rts]) = -32.7 % vs JavaMOP[rts] @ §4.6 p10 l29-31 c2
  count(rv, evolution-aware, monitors, rts-combination, FineMOP[rts]) = -26.0 % vs FineMOP @ §4.6 p10 l31-33 c2
  count(rv, evolution-aware, monitors, alone, FineMOP) = -9.1 % vs JavaMOP[rts] @ §4.6 p10 l33-37 c2
reduce(prevalence(rv, evolution-aware, events))
  share(rv, evolution-aware, events, FineMOP[mthdfm,c1]) = 63.79 % vs Ps1c @ §4.3 table3 p9 l18 c1 l72-73 c1 -- fewest events
  share(rv, evolution-aware, events, FineMOP[mthdnop,c1]) = 66.47 % vs Ps1c @ table3 p9 l18 c1
  share(rv, evolution-aware, events, FineMOP[cl3]) ∈ [98.97, 99.24] % vs Ps3cl @ table3 p9 l18 c1 p9 l21-23 c2
  count(rv, evolution-aware, events, rts-combination, FineMOP[rts]) = -32.2 % vs JavaMOP[rts] @ §4.6 p10 l29-30 c2
  count(rv, evolution-aware, events, rts-combination, FineMOP[rts]) = -22.6 % vs FineMOP @ §4.6 p10 l31-32 c2
  count(rv, evolution-aware, events, alone, FineMOP) = -12.4 % vs JavaMOP[rts] @ §4.6 p10 l33-37 c2
reduce(prevalence(rv, evolution-aware, instrumentation))
  share(rv, evolution-aware, instrumentation, FineMOP[mthdnop,c1]) = 66.58 % vs Ps1c @ §4.3 table3 p9 l19 c1 p9 l26-28 c2 -- MthdFM equal
    because: count(specs, affected) = fewer @ p9 l29-30 c2 → share(rv, evolution-aware, instrumentation) = fewer @ p9 l30-31 c2
  share(rv, evolution-aware, instrumentation, FineMOP[mthdnop,cl3]) = 90.09 % vs Ps3cl @ table3 p9 l19 c1
  count(rv, evolution-aware, instrumentation, rts-combination, FineMOP[rts]) = -29.3 % vs JavaMOP[rts] @ §4.6 p10 l30-31 c2
  count(rv, evolution-aware, instrumentation, rts-combination, FineMOP[rts]) = -14.6 % vs FineMOP @ §4.6 p10 l32-33 c2
  count(rv, evolution-aware, instrumentation, alone, FineMOP) = -17.2 % vs JavaMOP[rts] @ §4.6 p10 l34-37 c2
characterize(memory(rv, evolution-aware, peak))
  memory(rv, evolution-aware, peak, FineMOP[mthdnop,c1]) = 76.86 % vs Ps1c @ §4.3 table3 p9 l14 c1 -- lowest on Ps1c
  memory(rv, evolution-aware, peak, max-saving, FineMOP[c1]) = -2.05 GB vs Ps1c @ p9 l37-39 c1
  memory(rv, evolution-aware, peak, max-increase, FineMOP[cl3]) = 532.48 MB vs Ps3cl @ p9 l39-41 c1
    share(rv, evolution-aware, peak, above-baseline, FineMOP[cl3]) = 4/6 vs Ps3cl @ table3 p9 l14 c1 l35-36 c1 -- more memory than Ps3cl in most cases
  memory(rv, evolution-aware, peak, saving, FineMOP[c1]) > memory(rv, evolution-aware, peak, saving, FineMOP[cl3]) @ p9 l33-35 c1

# ---------------------------------------------------------------- RQ3 safety
preserve(safety(rv, evolution-aware))
  defines: "Safe: an evolution-aware RV technique is safe if it finds all new violations after changes [73]"
  assume: violations(old) = known-to-users @ §4.4 p9 l37-40 c2
  unless: setting(rv) = deployment @ §5 p11 l19-22 c1 -- FineMOP finds new violations, not all violations
  detections(rv, evolution-aware, violations, new, FineMOP) = 99.68 % vs Ps1c @ abstract p1 l28 c1 p2 l41-42 c1 §7 p11 l52-54 c2
    artifact: oracle vms-plus-manual-inspection (producers=2 kind=expert)
    because: granularity(analysis) = method-level @ p2 l47-48 c1 → soundness(analysis, method-level) = partial → detections(violations, new) < 100 %
    count(rv, evolution-aware, violations, new, Ps1c) = 943 @ §4.4 p9 l63-64 c2 -- found by VMS across 1,104 revisions of 68 projects
    count(rv, evolution-aware, violations, new, missed, pre-inspection, FineMOP[fine,c1]) = 70 vs Ps1c @ §4.4 table4 p10 l7 c1 p9 l64-66 c2 -- in 40 revisions of 15 projects
    count(rv, evolution-aware, violations, new, missed, post-inspection, FineMOP[fine,c1]) = 0 vs Ps1c @ §4.4 table4 p10 l8 c1 p9 l65-66 c2
    count(rv, evolution-aware, violations, new, missed, pre-inspection, FineMOP[mthdnop,c1]) = 101 vs Ps1c @ table4 p10 l7 c1
    count(rv, evolution-aware, violations, new, missed, post-inspection, FineMOP[mthdnop,c1]) = 2 vs Ps1c @ §4.4 table4 p10 l8 c1 p9 l67-69 c2 -- least safe; HybridNoP and MthdFM also miss two
      because: reinstrumentation(rv, library) = absent @ p9 l75-77 c2 → edges(dependency-graph) = missing @ p9 l74-75 c2 → count(violations, new, missed) > 0 | violating-trace-events = all-in-library
    share(rv, evolution-aware, violations, new, missed, FineMOP[c1]) ≤ 0.32 % vs Ps1c @ §4.4 p9 l69-71 c2
    share(rv, evolution-aware, violations, new, revisions, unsafe, FineMOP[c1]) ≤ 0.27 % vs Ps1c @ §4.4 p9 l70-71 c2
    ~ detections(rv, evolution-aware, violations, new, fine-grained, FineMOP) ≈ 100 % vs Ps1c @ §4.4 p9 l71-73 c2 -- "initial confidence" safety is not impacted much
    wins(rv, evolution-aware, violations, new, project, all-found, pop=Projects, FineMOP) = 66/68 vs Ps1c, Ps3cl @ §5 p10 l66-69 c2 -- and 1,102 revisions
    count(rv, evolution-aware, violations, new, missed, dynamic-features, FineMOP) = 0 @ §4.4 p10 l24-27 c1
      artifact: cite [69] = only 0.2% of 985 versions of 22 projects miss edges due to dynamic features, on average
    count(rv, evolution-aware, violations, new, missed, field-exclusion, FineMOP) = 0 @ §4.4 p10 l29-32 c1 -- variants that use fields dropped as less efficient
    detections(rv, evolution-aware, violations, new, rts-combination, FineMOP[best,c1,rts]) independent-of rts @ §4.6 p10 l43-47 c2 -- unsafe cases same as Table 4 post-inspection
  detections(rv, evolution-aware, violations, new, FineMOP) = 99.89 % vs Ps3cl @ p2 l45-47 c1
    share(rv, evolution-aware, violations, new, missed, FineMOP[cl3]) ≤ 0.11 % vs Ps3cl @ §4.4 p10 l42-44 c1
    share(rv, evolution-aware, violations, new, revisions, unsafe, FineMOP[cl3]) ≤ 0.09 % vs Ps3cl @ §4.4 p10 l42-44 c1
    count(rv, evolution-aware, violations, new, missed, post-inspection, FineMOP[fine,cl3]) = 0 vs Ps3cl @ §4.4 table4 p10 l8 c1 l33-37 c1 -- also Hybrid, Mthd
    count(rv, evolution-aware, violations, new, missed, post-inspection, FineMOP[mthdnop,cl3]) = 1 vs Ps3cl @ §4.4 table4 p10 l8 c1 l38-41 c1 -- also HybridNoP, MthdFM; same causes as on Ps1c
    count(rv, evolution-aware, violations, new, missed, project, FineMOP[cl3]) = 1 vs Ps3cl @ §4.2 p8 l55-56 c1 -- only P25
    count(rv, evolution-aware, violations, new, missed, pre-inspection, FineMOP[mthdfm,cl3]) = 136 vs Ps3cl @ table4 p10 l7 c1

# ---------------------------------------------------------------- recommendations
recommend(wins(rv, evolution-aware, project, fastest-safe))
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[mthdnop,c1]) = 48/68 @ §4.2 fig9 p8 l42-48 c1 l61-65 c1 -- recommended default: optimizes safe-by-design Ps1c, most often fastest
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[hybridnop,c1]) = 10/68 @ fig9 p8 l45-48 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[mthdfm,c1]) = 6/68 @ fig9 p8 l45-48 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[fine,c1]) = 2/68 @ fig9 p8 l45-48 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[mthd,c1]) = 2/68 @ fig9 p8 l45-48 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[hybrid,c1]) = 0/68 @ fig9 p8 l48-49 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, Ps1c) = 0/68 @ fig9 p8 l48-49 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[mthdnop,cl3]) = 20/68 @ fig9 p8 l49-53 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[mthd,cl3]) = 14/68 @ fig9 p8 l49-53 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[hybrid,cl3]) = 12/68 @ fig9 p8 l49-53 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[mthdfm,cl3]) = 10/68 @ fig9 p8 l49-53 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[hybridnop,cl3]) = 7/68 @ fig9 p8 l49-53 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, FineMOP[fine,cl3]) = 4/68 @ fig9 p8 l49-53 c1
  wins(rv, evolution-aware, project, fastest-safe, pop=Projects, Ps3cl) = 1/68 @ fig9 p8 l53-55 c1
  wins(rv, evolution-aware, project, fastest-safe, FineMOP) ≥ 2 @ §4.2 fig9 p8 l56-61 c1 -- every analysis is best at least twice on Ps1c or Ps3cl; justifies implementing all six
recommend(wins(rv, evolution-aware, project, first-revision-best))
  ~ wins(rv, evolution-aware, project, first-revision-best, top2-later, pop=Projects, FineMOP[best]) = 48/68 @ §4.2 p8 l66-69 c1 p8 l8-10 c2 -- run all analyses in the first revision, keep the best
  ~ speedup(rv, evolution-aware, project, first-revision-best, loss, FineMOP[best]) = -9.3 pp @ §4.2 p8 l11-13 c2 -- or 3.50 s per revision when the first-revision best later becomes second best -- SPECFAIL:OTHER
recommend(speedup(rv, evolution-aware, pre-commit, fastest))
  because: share(violations, new, missed) ≤ 0.32 % @ p10 l48-49 c1 → safety(rv, evolution-aware, pre-commit) = rarely-lost → speedup(rv, evolution-aware, pre-commit, fastest) = preferable
  unless: safety(rv, evolution-aware) = essential @ §4.4 p10 l50-51 c1 -- then use the fastest safe analysis

# ---------------------------------------------------------------- when each analysis wins (qualitative)
explain(wins(rv, evolution-aware, revision))
  ~ wins(rv, evolution-aware, revision, FineMOP[fine]) increasing-in harmless-semantics-modifying-changes @ §4.2 p8 l42-49 c2 -- preliminary qualitative analysis
    coded: raters=? n=146 revisions in 43 projects where one FineMOP analysis outperforms the others
  ~ wins(rv, evolution-aware, revision, FineMOP[hybrid]) increasing-in method-dependency-complexity @ §4.2 p8 l50-59 c2 -- also needs class-level changes mixed with finer ones; otherwise only marginal wins
    because: changes(class-level, finer) = mixed @ p8 l53-55 c2 → traversal(method-level-graph) = avoided @ p8 l56-57 c2 → wins(rv, evolution-aware, revision) increasing-in method-dependency-complexity
  ~ wins(rv, evolution-aware, revision, FineMOP[mthdfm]) increasing-in events-in-uninstrumented-methods @ §4.2 p8 l61-66 c2 -- or few instrumentation locations
    unless: count(events, monitors, reduction) = small @ p8 l66-69 c2 | instrumentation-points = many
  ~ wins(rv, evolution-aware, revision, FineMOP[mthdfm]) decreasing-in project-size @ §4.2 p9 l25-27 c1 -- small projects with frequent localized changes in methods with many events
  wins(rv, evolution-aware, revision, FineMOP[mthdnop]) > wins(rv, evolution-aware, revision, FineMOP[mthd]) @ §4.2 p9 l21-24 c1 -- Mthd appears faster only by seconds, maybe noise
    because: projection(class-level) = absent → precision(specs, affected) = higher @ p9 l29-30 c1 → wins(rv, evolution-aware, revision) = higher
  wins(rv, evolution-aware, revision, FineMOP[hybridnop]) > wins(rv, evolution-aware, revision, FineMOP[hybrid]) @ §4.2 p9 l28-30 c1
    because: projection(class-level) = absent → precision(specs, affected) = higher @ p9 l29-30 c1 → wins(rv, evolution-aware, revision) = higher
explain(wins(rv, evolution-aware, project))
  ~ wins(rv, evolution-aware, project, analysis-distribution, FineMOP[cl3]) = spread @ §4.3 p9 l23-25 c2 -- marginal monitor/event reductions likely make best-performer distribution on Ps3cl more even
    ~ because: share(monitors, events) ≈ 99 % @ table3 p9 l17-18 c1 → speedup(analysis, differences) = small → wins(rv, evolution-aware, project) = spread
