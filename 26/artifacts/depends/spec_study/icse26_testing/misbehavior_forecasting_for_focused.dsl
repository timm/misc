paper: misbehavior_forecasting_for_focused
title: Misbehavior Forecasting for Focused Autonomous Driving Systems Testing
venue: ICSE 2026
paper-version: arXiv 2512.18823v1 (21 Dec 2025), ACM two-column, 13 pages; camera-ready pagination not checked
system: Foresee
name: system Foresee — FOREcasting unSafe Events and Emergency situations: misbehavior forecaster (kinematic risk ranking of NPCs) + scenario clipper + scenario mutator; local fuzzing around near misses of failure-free CARLA tests
name: system Rf — per-scenario Random Forest classifier trained in §4.6 on exhaustive-search interactions (min TTC, relative distance, relative speed) to predict failure-prone ego–NPC interactions
name: baseline Random — same clipper and mutator, waypoint for local fuzzing picked at random (§4.3.1)
name: baseline SelfOracle — same clipper and mutator, forecaster replaced by the VAE reconstruction-error misbehavior predictor of Stocco et al. [49], retrained on Town10 (§4.3.1)
name: baseline Exhaustive — every second of the original simulation used as a clip centre; upper bound / ground truth, run for InterFuser only (§4.3.1)
name: baseline Proximity — Foresee's ranking replaced by step 1a only: all Close NPCs ranked by order of appearance (§4.3.2 ablation)
name: baseline DriveFuzz — feedback-directed ADS fuzzer of Kim et al. [28], two iterations on the same seed routes (§4.4.4)
name: baseline Plain — infractions on the original unfuzzed routes; the RQ4 base count (Table 5)
name: benchmark interfuser — InterFuser [43], end-to-end multi-modal ADS, CARLA leaderboard
name: benchmark transfuser — Transfuser [10], end-to-end transformer-fusion ADS, CARLA leaderboard
name: benchmark apollo — Baidu Apollo 8 [3], industrial-grade modular ADS (RQ5)
name: term near-miss — an intermediate state of a failure-free simulation where a small change would cause a failure (§1 p1 l38-41)
name: term risky-point — a simulation timestamp ranked by the forecaster as likely to cause an infraction; nrp = how many are clipped per test
name: term clip — sub-simulation of length ob+oa seconds centred on a risky point; clip=6s or clip=10s
name: term towns — CARLA maps Town01–Town04 (RQ5); all other RQs use Town10
name: term weather — Town10 under high cloudiness, fog, wetness, precipitation, sun at 45° (RQ5)
name: term fuzzing — RQ4 setting: Foresee applied to the routes DriveFuzz left failure-free after each iteration
name: term f1 — collision with off-road objects (pavements, poles); f2 pedestrian; f3 frontal; f4 lateral; f5 rear vehicle collisions (§4.5.2 p8 l66-70)
family: effectiveness — failures, rate, coverage, yield
family: efficiency — throughput, auc, speedup, time
family: generality — failures
family: dataset — size
pop: Routes — seed routes of five Town10 scenarios; failure-free ones kept as seeds (103 InterFuser, 111 Transfuser) n=120
pop: Tests — clipped-and-mutated test cases executed in RQ1–RQ3 (3 techniques × 4 mutations × (1,782 + 1,086) routes) n=34416
note: no artifact package was provided; the replication package https://github.com/ncsu-swat/foresee [54] was not inspected, so there are no artifact: lines
note: all numbers are means of 3 repetitions (p6 l43-44); fractional collision counts (93.67, 121.99) are such means

improve(effectiveness)
  increase(failures(collision, near-miss))
    assume: frequency(near-miss, simulation) > frequency(failure, simulation) @ §3 p3 l6-11
    failures(collision, near-miss, Foresee) ? vs Random, SelfOracle @ abstract p1 l32-33 §1 p2 l8-11 §4.5.2 p7 l76 fig3 p7 l26 -- "more effective ... than the baselines"; "outperforms the baselines in all configurations"; per-configuration distributions live only in Figure 3
      unless: failures(collision, near-miss) ≈ 0 @ p8 l26-27 p8 l49-52 | ads=transfuser, clip=6s
      failures(collision, near-miss, clip=10s, nrp=4, Foresee) = +128.70% vs Random @ abstract p1 l33-34 §1 p2 l52-53 §4.5.2 p8 l60-61 p9 l61-62 table3 p8 l22 -- 121.99 vs 53.34 collisions, both ADS pooled
        failures(collision, near-miss, interfuser, clip=10s, nrp=4, Foresee) = +186.69% vs Random @ p8 l56-57 table3 p8 l14 -- 93.66 vs 32.67
          stat: test=wilcoxon p<0.05 effect=d=medium
          note: "p value < 0.05 with a medium to large effect size" for InterFuser 6x2, 6x4, 10x2, 10x4; Holm–Bonferroni corrected; no d printed for the cell -- SPECFAIL:STATISTICS
        failures(collision, near-miss, transfuser, clip=10s, nrp=4, Foresee) = +37.06% vs Random @ p8 l58-59 table3 p8 l21 -- 28.33 vs 20.67; "very small effect size"
          stat: test=wilcoxon effect=d=0.11
      failures(collision, near-miss, clip=10s, nrp=4, Foresee) = +38.09% vs SelfOracle @ abstract p1 l33-34 §1 p2 l50-52 §4.5.2 p8 l60-61 p9 l61-62 table3 p8 l22 -- 121.99 vs 88.34 collisions, both ADS pooled
        failures(collision, near-miss, interfuser, clip=10s, nrp=4, Foresee) = +44.09% vs SelfOracle @ p8 l56-57 table3 p8 l14 -- 93.66 vs 65.00
          stat: test=wilcoxon p<0.05 effect=d=medium
        failures(collision, near-miss, transfuser, clip=10s, nrp=4, Foresee) = +21.38% vs SelfOracle @ p8 l58-59 p8 l54-56 table3 p8 l21 -- 28.33 vs 23.34; "small effect size for 10x4", medium for 10x1 and 10x2; p not stated -- SPECFAIL:STATISTICS
          stat: test=wilcoxon effect=d=small
      failures(collision, near-miss, interfuser, clip=6s, nrp=1, Foresee) = ns vs SelfOracle @ p8 l35-38 -- at 6x1 and 10x1 only Foresee vs Random is significant
        stat: test=wilcoxon
      failures(collision, near-miss, interfuser, clip=10s, nrp=1, Foresee) = ns vs SelfOracle @ p8 l35-38
        stat: test=wilcoxon
      failures(collision, near-miss, Foresee) moderated-by ads @ p8 l38-47 -- "autopilot-dependent, as expected": InterFuser (stable) gains from richer sampling (10x2, 10x4, 6x4); Transfuser (failure-prone) is served by 10x1, 10x2
        because: stability(ads) = high @ p8 l39-40 → information(search-space, sampling) increasing-in sampling @ p8 l41-44 → failures(collision, near-miss) increasing-in sampling
      failures(collision, near-miss, types, clip=10s, nrp=4, Foresee) > ? vs Random, SelfOracle @ p8 l61-63 table3 p8 l22 -- "higher diversity of failure kinds"; F4 (lateral) dominates every technique: 89.99 of Foresee's 121.99 -- SPECFAIL:NO-MEASURE
  explain(rate(failure))
    rate(failure, test-case, clip=10s, nrp=4, Foresee) = 6.74% @ §1 p2 l49-50 table3 p8 l22 -- "up to 6.74% additional failures from near misses": 121.99 collisions over 1,811 test cases
    rate(failure, risky-point, interfuser, Foresee) ∈ [17.95, 34.19] % @ §4.5.1 p7 l61-65 table2 p7 l25 -- collisions per risky point, over 6 configurations
      rate(failure, risky-point, interfuser, clip=6s, Foresee) increasing-in nrp @ p7 l55-60 -- 17.95% (16.33/91), 22.86% (41/179.33), 26.51% (73/275.33) at nrp = 1, 2, 4
      rate(failure, risky-point, interfuser, clip=10s, Foresee) increasing-in nrp @ p7 l62-65 -- 27.27% (24/88), 32.76% (57/174), 34.19% (93.67/274)
    rate(failure, risky-point, transfuser, Foresee) ∈ [15.6, 16.7] % @ p7 l64-65 -- the RQ1 box quotes the clip=10s band only; clip=6s gives 3.8–4.6%
      rate(failure, risky-point, transfuser, clip=6s, Foresee) increasing-in nrp @ p7 l60-62 -- 3.8% (3/78), 3.9% (5/128), 4.6% (8/173)
      rate(failure, risky-point, transfuser, clip=10s, Foresee) ∈ [15.6, 16.7] % @ p7 l65-67 -- 16.0%, 16.7%, 15.6% at nrp = 1, 2, 4: "diminishing returns as more points are fuzzed"; a saturating trend, neither increasing-in nor no-effect -- SPECFAIL:DIRECTION
  characterize(coverage(collision, near-miss))
    coverage(collision, near-miss, interfuser, clip=6s, nrp=4, Foresee) = 26.94% vs Exhaustive @ §4.5.1 p7 l53-55 table2 p7 l25 -- 73 of 271 collisions found by exhaustive clipping
    coverage(collision, near-miss, interfuser, clip=10s, nrp=4, Foresee) = 40.14% vs Exhaustive @ p7 l55-58 -- 93.67 of 233.33; best of the 12 configurations
  increase(yield(collision, risky-point))
    yield(collision, risky-point, clip=10s, Foresee) ? vs Proximity @ §4.5.2 p9 l37-39 p9 l63-69 table4 p8 l26-27 -- ablation: "consistently improves efficiency, measured as collisions per risky point"
      yield(collision, risky-point, interfuser, clip=10s, nrp=2, Foresee) = 3.3× vs Proximity @ p9 l40-43 table4 p8 l40 -- 0.33 vs 0.10 collisions per risky point: 57/174 against 19/181
      yield(collision, risky-point, interfuser, clip=10s, nrp=4, Foresee) = 3.8× vs Proximity @ p9 l43-45 table4 p8 l40 -- 0.34 vs 0.09: 93/274 against 30/335 (Table 4 prints 0.33)
      yield(collision, risky-point, transfuser, clip=10s, nrp=4, Foresee) = 1.8× vs Proximity @ p9 l45-51 table4 p8 l52 -- 0.16 vs 0.09: 28/179 against 34/384
        ! failures(collision, near-miss, transfuser, clip=10s, nrp=4, Proximity) = 34 collisions @ p9 l46-47 table4 p8 l50 -- the ablated baseline finds more collisions than Foresee (28) in absolute terms; the box's "improves failure discovery efficiency" holds per risky point, not per count
  increase(failures(collision, fuzzing))
    failures(collision, fuzzing, interfuser, Foresee) = +93.94% vs DriveFuzz @ abstract p1 l36-37 §1 p2 l58-60 §4.5.4 p9 l77-78 p10 l4-7 table5 p9 l28 -- 31 additional failures (19 + 12) on routes DriveFuzz left failure-free, against DriveFuzz's own 33 (18 + 15)
    failures(collision, fuzzing, interfuser, {DriveFuzz, Foresee}) = +376.47% vs Plain @ p9 l75-77 table5 p9 l28 -- 17 → 81 failures over two iterations
    failures(collision, fuzzing, transfuser, Foresee) = +45.95% vs DriveFuzz @ p9 l79-83 p10 l5-7 table5 p9 l36 -- 17 (11 + 6) against DriveFuzz's 37 (21 + 16)
    failures(collision, fuzzing, transfuser, {DriveFuzz, Foresee}) = +600% vs Plain @ p9 l82-83 table5 p9 l36 -- 9 → 63
    ! failures(collision, fuzzing, transfuser, scenario=7, Foresee) = 6 collisions @ table5 p9 l32 p9 l84-86 p10 l7-9 -- box: "Foresee detected failures where DriveFuzz found none"; Table 5 gives DriveFuzz 4 + 0 and Foresee 2 + 4 in Scenario 7 (3 + 2 and 4 + 0 in Scenario 8); only the unfuzzed Plain count is zero

recommend(config(clip, nrp))
  config(clip, nrp, Foresee) = 10x4 @ p7 l66-69 p7 l55-58 p8 l59-62 -- clip=10s, nrp=4: "best trade-off in terms of failure rate" and best coverage of Exhaustive among the 12 configurations

improve(efficiency)
  increase(throughput(collision, discovery))
    because: length(test, clip) < length(test, full) @ §3.1 p3 l56-61 §4.1 p5 l43-45 → time(test, execution) decreasing-in length @ p6 l63-68 → throughput(collision, discovery) increasing-in reuse
    throughput(collision, discovery, interfuser, clip=6s, nrp=4, Foresee) = +269.76% vs Exhaustive @ §4.5.3 p9 l72-77 -- 15.53 collisions/h (73 in 4.7 h) against 4.2/h (271 in 64 h)
    throughput(collision, discovery, interfuser, clip=10s, nrp=4, Foresee) = +318.29% vs Exhaustive @ §1 p2 l56-58 p9 l77-80 -- 14.64 collisions/h (93.67 in 6.4 h) against 3.5/h (233.33 in 66.5 h)
  increase(auc(collision, time))
    auc(collision, time, clip=10s, nrp=4, Foresee) ? vs SelfOracle, Random @ §4.4.3 p6 l38-42 §4.5.3 p9 l81-87 fig4 p9 l25-27 -- area under cumulative collisions-over-time
      auc(collision, time, interfuser, clip=10s, nrp=4, Foresee) = 1910171.65 @ p9 l40
      auc(collision, time, interfuser, clip=10s, nrp=4, Foresee) = 1.44× vs SelfOracle @ p9 l40-41 p9 l50-52
      auc(collision, time, interfuser, clip=10s, nrp=4, Foresee) = 2.62× vs Random @ p9 l41-42 p9 l52
      auc(collision, time, transfuser, clip=10s, nrp=4, Foresee) = 223400.39 @ p9 l43
      auc(collision, time, transfuser, clip=10s, nrp=4, Foresee) = 1.27× vs SelfOracle @ p9 l43-44 p9 l54-56
      auc(collision, time, transfuser, clip=10s, nrp=4, Foresee) = 1.74× vs Random @ p9 l43-44 p9 l54-56
  increase(speedup(collision, discovery))
    speedup(collision, discovery, clip=10s, nrp=4, Foresee) = 1.42× vs SelfOracle @ abstract p1 l35 §1 p2 l54-55 p9 l44-45 p9 l56 -- "faster"; equals the ratio of AUCs summed over both ADS (2133572 / 1502414)
    speedup(collision, discovery, clip=10s, nrp=4, Foresee) = 2.49× vs Random @ abstract p1 l35 §1 p2 l55 p9 l45 p9 l56 -- ratio of summed AUCs (2133572 / 857464)
  characterize(time(experiment))
    time(experiment, rq1-rq3, n=34416) = 215.1 hours @ §4.4.3 p6 l60-62 p6 l67-69 p7 l37-39 -- 34,416 test cases × 22.5 s mean run (15 s per 6s clip, 30 s per 10s clip), "around 9 days"
    time(experiment, exhaustive, interfuser) = 43 days @ p7 l39-43 -- clips from every second of every seed, 3 repetitions
    time(experiment, rq4) = 16 hours @ p7 l52-55 -- 120 full scenarios and 480 10s clips per ADS

improve(generality)
  find(failures(collision, generalization))
    failures(collision, generalization, towns, n=2386, Foresee) = 291 collisions @ §4.5.5 p10 l16-31 table6 p10 l26 p10 l53-58 -- Town01–Town04, InterFuser and Transfuser, config 10x4, "previously failure-free scenarios"
      failures(collision, generalization, towns, interfuser, n=1307, Foresee) = 176 collisions @ p10 l30-31 table6 p10 l10-22
      failures(collision, generalization, towns, transfuser, n=1079, Foresee) = 115 collisions @ p10 l29-30 table6 p10 l12-24
      failures(collision, generalization, towns, type=f4, Foresee) = 181 collisions @ p10 l25-27 table6 p10 l26 -- lateral, the most common type
      failures(collision, generalization, towns, type=f3, Foresee) = 10 collisions @ p10 l27-28 table6 p10 l26 -- frontal, the rarest
    failures(collision, generalization, apollo, n=144, Foresee) = 30 collisions @ p10 l33-42 table6 p10 l34 p10 l57 -- Town01 and Town03; modular industrial-grade ADS
      failures(collision, generalization, apollo, type=f1, Foresee) = 21 collisions @ table6 p10 l34 p10 l38-40 p10 l62-65 -- object collisions (walls, poles, benches), 21 of 30, plus 5 stuck
        because: trajectory(avoidance, planner) = sharper @ p10 l55-59 → oscillation(control, ego) increasing-in time @ p10 l59-61 → drift(ego, lane) = off-lane @ p10 l61-62 → failures(collision, apollo, type=f1) = majority @ p10 l62-65
    failures(collision, generalization, weather, n=776, Foresee) = 46 collisions @ p10 l43-51 table6 p10 l41 p10 l57-58 -- heavy weather on Town10, no model-swap or steering mutation (p7 l71-73)
      failures(collision, generalization, weather, type=f4, Foresee) = 34 collisions @ p10 l44-46 table6 p10 l41 -- lateral; also 8 pedestrian (F2) and 4 rear (F5; the text says "F4"), no frontal or object collisions
        because: visibility(weather, heavy) = low @ p10 l49-50 → failures(collision, weather, type=f4) increasing-in low-visibility @ p10 l50
      failures(collision, generalization, weather, type=f5, Foresee) = 4 collisions @ p10 l46 p10 l50-51 table6 p10 l41
        because: speed(ego, risky-situation) = low @ p10 l47-51 → failures(collision, weather, type=f5) increasing-in slowness @ p10 l50-51

characterize(quality(prediction, failure-prone))
  recall(prediction, failure-prone, interaction, Rf) ∈ [0.64, 0.86] @ §4.6 p10 l62-72 -- per-scenario Random Forest on min TTC, relative distance, relative speed from the exhaustive-search logs
    ! recall(prediction, failure-prone, interaction, scenario=9, Rf) = 0.31 @ p10 l71-72 -- outside the band the sentence quotes
  precision(prediction, failure-prone, interaction, Rf) ∈ [0.12, 0.41] @ p10 l72
  quality(prediction, failure-prone, boundary) ? @ p10 l72 p10 l45-46 -- "the boundary between safe and unsafe behaviors is complex"; failures "rarely stemmed from a single extreme factor (e.g., low TTC), but instead from nuanced combinations" (p10 l47-54); the RQ1 exhaustive data and the RF models evidence it, so ? is wrong -- SPECFAIL:NO-NUMBER
    unless: failures(near-miss) increasing-in extremity @ p11 l14-20 | ttc, distance, speed

propose(dataset)
  size(dataset, failures, Foresee) > 609 failures @ §1 p2 l12-14 p2 l48-49 -- "a dataset of ADS failures to evaluate ... failure prediction systems and test generators"; tool and data public [54]
