paper: improving_code_reviewer_recommendation
title: Improving Code Reviewer Recommendation: Accuracy, Latency, Workload, and Bystanders
venue: arXiv:2312.17169v2 [cs.SE], 5 May 2025 (icse26_human set)
system: RevRecV2
name: system RevRecV2 — LambdaMART reviewer recommender on eight low-latency features (Table 1); Expt 1 test, Expt 2 control
name: system RevRecWL — RevRecV2 re-ranked (top five only, θ=0.1) by the candidate's time spent reviewing in the last 7 days; Expt 2 test, shipped variant
name: system BystanderRecRnd — assigns one of RevRecV2's top three at random to diffs that had only a team assigned; Expt 3 test
name: baseline RevRecV1 — Meta's 2018 blame-based recommender trained by a genetic algorithm; Expt 1 control
name: baseline TeamOnly — Expt 3 control: the diff is assigned to a team or group with no individual reviewer
name: config timespent — RevRecWL workload weight = time spent reviewing in the last 7 days (backtest row; the variant shipped)
name: config activity — RevRecWL workload weight = reviewer activity in the last 7 days (WhoDo's measure [3])
name: config meetings — RevRecWL workload weight = number of upcoming meetings in the next 7 days
name: term diff — Meta's term for a pull request
name: term reviewer-recommendation — the ranked list of candidate reviewers shown to the diff author
name: term top1 — TopN accuracy, N=1: fraction of diffs where a top-N recommended reviewer commented or acted
name: term top3 — as top1 with N=3
name: term top5 — as top1 with N=5 (the five candidates Phabricator displays)
name: term abtest — measured in the randomized A/B trial in production
name: term backtest — measured on 1.2M historical diffs from early 2023, actual reviewer taken as gold standard
name: term timeinreview — time a diff waits for or is under review, excluding author rework (review cycle time)
name: term timespent — time a reviewer spends on the diff review page (the rubber-stamping guardrail)
name: term clicks — the author selects a recommended reviewer from the recommender component
name: term workload — time a candidate reviewer spent looking at diffs in the last week
name: term coverage — diffs for which the recommender produced any recommendation
name: term importance — LambdaMART feature importance (mean entropy reduction over the boosted trees)
name: term rollout — share of engineers or diffs receiving the recommender in production
name: term bystander-effect — nobody on an assigned team feels responsible, so action is delayed
name: term team-only — diffs whose only assigned reviewer is a team or group
note: No artifact: Meta cannot release the data, even anonymised (§8.1 p17 l8-9); every number comes from the internal A/B tool's summary tables. -- SPECFAIL:EVIDENCE-KIND
note: Loci are pages and pdftotext lines of the arXiv v2 PDF (23 pp., single column), not of a camera-ready. -- SPECFAIL:LOCUS
note: The paper evaluates three recommenders in three experiments; the header's single system: slot holds only the first. -- SPECFAIL:NO-SUBJECT

# Expt 1 — RevRecV2 vs RevRecV1, 82k diffs, Spring 2022
increase(accuracy(reviewer-recommendation))
  increase(accuracy(reviewer-recommendation, top1))
    accuracy(reviewer-recommendation, top1, abtest, n=82k-diffs, RevRecV2) = +9.14 pp vs RevRecV1 @ §5 table4 table5 p12 l36 p12 l44-46 p13 l6-8 -- 43.40 → 52.54 %; Fisher test, p ≪ 0.01; unit is the diff, 82k evenly split -- SPECFAIL:NO-MEASURE SPECFAIL:STATISTICS SPECFAIL:POPULATION
    accuracy(reviewer-recommendation, top1, abtest, RevRecV2) = 52.54 % @ table5 p13 l7
  increase(accuracy(reviewer-recommendation, top3))
    accuracy(reviewer-recommendation, top3, abtest, RevRecV2) = +14.19 pp vs RevRecV1 @ abstract §5 table4 table5 p1 l25-26 p2 l37-38 p12 l37 p13 l8 p13 l44 -- 59.05 → 73.24 %; Fisher, p ≪ 0.01 -- SPECFAIL:STATISTICS
    accuracy(reviewer-recommendation, top3, abtest, RevRecV2) = 73.24 % @ table5 p13 l7 p13 l44 p20 l15

reduce(latency(reviewer-recommendation))
  reduce(latency(reviewer-recommendation, p90))
    latency(reviewer-recommendation, p90, RevRecV2) = 300 ms @ §5 table6 p13 l14-16 p20 l42 -- RevRecV1: 4.43 s; measured on a dashboard outside the A/B framework, so no statistical test (p12 l19-21, p13 l32-33)
    latency(reviewer-recommendation, p90, RevRecV2) = -14× vs RevRecV1 @ abstract table4 p2 l38-39 p12 l39 p13 l29-30 -- "14x improvement", 4.43 s → 0.3 s: a reduction factor, which is neither a signed percentage nor a ratio of the baseline -- SPECFAIL:OTHER
    latency(reviewer-recommendation, p90) ≤ 300 ms @ §10 p20 l41-44 p21 l4-5 -- recommendation to future work: above 300 ms at p90 the suggestion likely loads after the author has already chosen reviewers; no system, no experiment -- SPECFAIL:NO-VERB
  reduce(latency(reviewer-recommendation, p99))
    latency(reviewer-recommendation, p99, RevRecV2) = 1.26 s @ table6 p13 l14-16 -- RevRecV1: 12.37 s
    latency(reviewer-recommendation, p99, RevRecV2) = -9× vs RevRecV1 @ table4 p12 l40 p13 l30 -- "9x improvement" -- SPECFAIL:OTHER
    note: The Table 6 caption (p13 l11-12) says p90 and p95; the columns, Table 4 and the text report p90 and p99.

increase(clicks(reviewer-recommendation))
  clicks(reviewer-recommendation, abtest, RevRecV2) = +27.4 % vs RevRecV1 @ abstract table4 table7 p2 l39-40 p12 l38 p13 l23-25 p20 l43 -- 6,420 → 8,179 diffs with a clicked recommendation; Fisher, p ≪ 0.01 -- SPECFAIL:NO-MEASURE SPECFAIL:STATISTICS
    note: The prose at p13 l35 says 27.3%; Table 4, Table 7, the summary box and the conclusion say 27.4% or 27%.

increase(coverage(reviewer-recommendation))
  coverage(reviewer-recommendation, abtest, RevRecV2) = +9.00 % vs RevRecV1 @ table7 p13 l19-25 -- diffs with recommendations: 38,247 → 41,692; reported, not tested -- SPECFAIL:NO-MEASURE

explain(clicks(reviewer-recommendation))
  clicks(reviewer-recommendation, abtest, RevRecV2) decreasing-in latency @ §9.2 §10 p12 l29-30 p19 l11-13 p20 l41-43 -- lower latency shows the recommendation before the author has chosen; inferred from Expt 1, where model and latency changed together

preserve(timeinreview(diff))
  timeinreview(diff, abtest, RevRecV2) ≈ 0 % vs RevRecV1 @ abstract table4 p1 l26 p12 l41 p13 l38 -- guardrail "no increase" held: no statistically significant change, t-test p = 0.33, no effect size printed -- SPECFAIL:NO-MEASURE SPECFAIL:STATISTICS
  timeinreview(diff, abtest, RevRecWL) ≈ 0 % vs RevRecV2 @ table9 p15 l24 p15 l38-40 p19 l24-26 -- p = 0.75; the paper reads this as a failure to replicate WhoDo's 14-21% cycle-time reduction at Microsoft [3] -- SPECFAIL:NO-VERB SPECFAIL:STATISTICS
  timeinreview(diff, individual-assigned, abtest, BystanderRecRnd) ≈ 0 % @ §7 p16 l37-40 -- diffs that already had an individual assigned were not slowed by the rollout; "no statistically significant change", no number and no p reported -- SPECFAIL:STATISTICS

preserve(timespent(diff))
  timespent(diff, abtest, RevRecV2) ≈ 0 % vs RevRecV1 @ table4 p12 l42 p13 l38-40 -- guardrail "no decrease" held: reviewers are not rubber-stamping; t-test p = 0.58 -- SPECFAIL:NO-MEASURE SPECFAIL:STATISTICS
  timespent(diff, abtest, RevRecWL) ≈ 0 % vs RevRecV2 @ table9 p15 l25 p15 l38 -- p = 0.85 -- SPECFAIL:STATISTICS
  timespent(diff, team-only, abtest, BystanderRecRnd) ≈ 0 % vs TeamOnly @ table10 p16 l20-21 p16 l32 p16 l45-46 -- p = 0.37; "we did not find that reviewers rushed reviews" -- SPECFAIL:STATISTICS

# Expt 2 — RevRecWL vs RevRecV2, 28k diff authors, Winter 2023; backtest on 1.2M diffs first
reduce(workload(reviewer))
  reduce(workload(reviewer, top1))
    workload(reviewer, top1, abtest, n=28k-authors, RevRecWL) = -18.06 % vs RevRecV2 @ abstract table8 table9 p1 l29-30 p14 l40 p15 l8 p15 l18 p15 l31 -- Wilcoxon signed-rank, p ≪ 0.01; 14k authors per arm; Table 9 prints the unit as "pp.", Table 8 and the prose as a percentage -- SPECFAIL:NO-MEASURE SPECFAIL:STATISTICS SPECFAIL:POPULATION
    workload(reviewer, top1, backtest, n=1.2M-diffs, RevRecWL[timespent]) = -72.79 % vs RevRecV2 @ §6.1 table8 p14 l20-21 p14 l28-29 p14 l39 -- largest drop, so chosen for production -- SPECFAIL:POPULATION
    workload(reviewer, top1, backtest, RevRecWL[activity]) = -57.11 % vs RevRecV2 @ table8 p14 l28-29 p14 l38
    workload(reviewer, top1, backtest, RevRecWL[meetings]) = -1.46 % vs RevRecV2 @ table8 p14 l28 p14 l37 -- "upcoming meetings performing poorly"
  reduce(workload(reviewer, top3))
    ! workload(reviewer, top3, abtest, RevRecWL) = -2.84 % vs RevRecV2 @ table8 table9 p14 l40 p15 l19 p15 l32 -- not statistically significant, p = 0.19: the Top3 goal was not met -- SPECFAIL:STATISTICS
    workload(reviewer, top3, backtest, RevRecWL[timespent]) = -41.14 % vs RevRecV2 @ table8 p14 l29 p14 l39
    workload(reviewer, top3, backtest, RevRecWL[activity]) = -30.03 % vs RevRecV2 @ table8 p14 l38
    ! workload(reviewer, top3, backtest, RevRecWL[meetings]) = +1.55 % vs RevRecV2 @ table8 p14 l37 -- workload rose under the meetings weight

bound(accuracy(reviewer-recommendation))
  bound(accuracy(reviewer-recommendation, top1))
    accuracy(reviewer-recommendation, top1, abtest, RevRecWL) = -4.90 pp vs RevRecV2 @ table9 p15 l4-5 p15 l20 p15 l30-31 -- guardrail: the drop must stay above -21 pp; Fisher, p ≪ 0.01 -- SPECFAIL:STATISTICS
    ! accuracy(reviewer-recommendation, top1, abtest, RevRecWL) = -4.80 pp vs RevRecV2 @ table8 p14 l40 -- Table 8 prints -4.80 for the same experiment where Table 9 prints -4.90
    accuracy(reviewer-recommendation, top1, backtest, RevRecWL[timespent]) = -21.37 pp vs RevRecV2 @ table8 p14 l26-27 p14 l39
    accuracy(reviewer-recommendation, top1, backtest, RevRecWL[activity]) = -20.61 pp vs RevRecV2 @ table8 p14 l38
    accuracy(reviewer-recommendation, top1, backtest, RevRecWL[meetings]) = -21.66 pp vs RevRecV2 @ table8 p14 l37
  bound(accuracy(reviewer-recommendation, top3))
    accuracy(reviewer-recommendation, top3, abtest, RevRecWL) = -5.34 pp vs RevRecV2 @ table8 table9 p14 l40 p15 l21 -- guardrail: the drop must stay above -20 pp; p ≪ 0.01 -- SPECFAIL:STATISTICS
    accuracy(reviewer-recommendation, top3, backtest, RevRecWL[timespent]) = -20.89 pp vs RevRecV2 @ table8 p14 l39
    accuracy(reviewer-recommendation, top3, backtest, RevRecWL[activity]) = -13.40 pp vs RevRecV2 @ table8 p14 l38
    accuracy(reviewer-recommendation, top3, backtest, RevRecWL[meetings]) = -12.66 pp vs RevRecV2 @ table8 p14 l37
  preserve(accuracy(reviewer-recommendation, top5))
    accuracy(reviewer-recommendation, top5, RevRecWL) = 0 pp vs RevRecV2 @ §3.2 p8 l14-20 -- by construction: only RevRecV2's top five are re-ranked, so the same five reviewers are displayed in a different order

explain(accuracy(reviewer-recommendation))
  accuracy(reviewer-recommendation, top1, RevRecWL) depends-on mode @ abstract §6.2 §8.2 §10 p1 l40-41 p15 l29-32 p17 l21-25 p20 l32-36 -- backtest predicted -21 pp accuracy and -73 % workload, the A/B test gave -5 pp and -18 %: "a large discrepancy between backtesting and A/B test"; a validity finding about the evaluation method, not a property of the recommender -- SPECFAIL:NO-VERB

preserve(clicks(reviewer-recommendation))
  clicks(reviewer-recommendation, abtest, RevRecWL) ≈ 0 % vs RevRecV2 @ table9 p15 l23 p15 l34-35 -- "All Clicks" guardrail held: Fisher p = 0.09 -- SPECFAIL:STATISTICS
  ! clicks(reviewer-recommendation, top1, abtest, RevRecWL) = -10 pp vs RevRecV2 @ table9 p15 l14-15 p15 l22 p15 l33-34 -- unexpected guardrail regression: the Top1 candidate was selected on 30 % → 20 % of diffs, p ≪ 0.01 -- SPECFAIL:STATISTICS
    clicks(reviewer-recommendation, top1, abtest, RevRecWL) ? @ abstract p1 l30-32 p3 l6-8 p15 l35-37 p20 l19-22 -- headline finding: when a low-workload but inexpert candidate is ranked first, authors skip it and "move lower in the list"; the subject is author behaviour, inferred from the click shift and never measured directly -- SPECFAIL:HUMAN-SUBJECT

# Expt 3 — BystanderRecRnd vs TeamOnly, 12.5k authors, Spring 2023
reduce(timeinreview(diff))
  reduce(timeinreview(diff, team-only))
    timeinreview(diff, team-only, abtest, n=12.5k-authors, BystanderRecRnd) = -11.6 % vs TeamOnly @ abstract §7 table10 p1 l36-37 p3 l16-17 p16 l18-20 p16 l31 p16 l44-45 -- t-test, p ≪ 0.01; "extremely successful" -- SPECFAIL:STATISTICS SPECFAIL:POPULATION

find(bystander-effect(review))
  bystander-effect(review, team-only) ? @ table10 p16 l27 p16 l43 p21 l10-13 -- "the bystander effect is real" in code review: an existence claim about reviewers, evidenced by the TimeInReview drop above, not a quantity -- SPECFAIL:NO-NUMBER

# Model, deployment and methodological contributions
explain(importance(reviewer-recommendation))
  importance(reviewer-recommendation, RevRecV2) depends-on category @ §3.1 table1 §10 p7 l38-47 p20 l29-31 -- familiarity with the author (33.89 %) and participation rate (31.28 %) far outweigh code ownership (4.91 %): "reviewer relationships were the strongest predictor; expertise was less important"; a comparison between arguments of one system, which vs Name cannot express -- SPECFAIL:OTHER SPECFAIL:NO-MEASURE
    importance(reviewer-recommendation, feature=time-spent, RevRecV2) = 33.89 % @ table1 p7 l9-10 p7 l38-40 -- time the candidate spent on the author's diffs in the past 90 days; trained on 4.3M instances, evaluated on 1.1M candidates (p7 l35-37) -- SPECFAIL:POPULATION
    importance(reviewer-recommendation, feature=assigned-reviews, RevRecV2) = 31.28 % @ table1 p7 l14 p7 l40
    importance(reviewer-recommendation, feature=rejected-diffs, RevRecV2) = 11.56 % @ table1 p7 l20 p7 l42-43
    importance(reviewer-recommendation, feature=reviewer-comments, RevRecV2) = 10.10 % @ table1 p7 l22 p7 l42-43
    importance(reviewer-recommendation, feature=explicit-time-spent, RevRecV2) = 6.69 % @ table1 p7 l11 p7 l43-44
    importance(reviewer-recommendation, feature=authored-diffs, RevRecV2) = 4.91 % @ table1 p7 l26 p7 l41-42 -- code ownership "still useful but much less important"
    importance(reviewer-recommendation, feature=total-comments, RevRecV2) = 1.57 % @ table1 p7 l24 p7 l44-45
    importance(reviewer-recommendation, feature=resigned-diffs, RevRecV2) = 0.00 % @ table1 p7 l17 p7 l44-45 -- kept because a resignation is "a clear example of a wrong reviewer suggestion" (p7 l32-33)

provide(rollout(reviewer-recommendation))
  rollout(reviewer-recommendation, engineers, RevRecV2) = 100 % @ abstract p1 l26-27 p2 l41-42 p13 l40-41 p20 l18 -- early Summer 2022, after Expt 1; a deployment decision, not a guarantee -- SPECFAIL:NO-VERB SPECFAIL:NO-MEASURE
  rollout(reviewer-recommendation, diffs, RevRecWL) = 100 % @ abstract p1 l32-33 p3 l9-10 p15 l46-48 p20 l23 -- Winter 2023; replaced RevRecV2 as the production recommender -- SPECFAIL:NO-VERB
    note: The conclusion (p20 l23) says RevRecWL re-ranks the top three; §3.2 (p8 l15) and §6 (p14 l13-14) say the top five.
  rollout(reviewer-recommendation, team-only-diffs, BystanderRecRnd) = 100 % @ abstract p1 l38-39 p3 l17-18 p16 l21-22 p16 l46-47 -- Spring 2023; all diffs that had only a team assigned (the conclusion, p20 l26-27, says "100% of engineers") -- SPECFAIL:NO-VERB

provide(guardrail-metrics(reviewer-recommendation))
  guardrail-metrics(reviewer-recommendation) ? @ §4.1 table3 §10 p10 l34-44 p11 l23-51 p20 l37-40 -- a goal/guardrail metric set (TopN accuracy, TimeInReview, TimeSpent, Latency, Clicks, Workload) offered as a reusable instrument, TimeSpent as the rubber-stamping check -- SPECFAIL:INSTRUMENT

provide(feature-catalogue(reviewer-recommendation))
  feature-catalogue(reviewer-recommendation, RevRecV2) ? @ §3 table1 §10 p5 l13-15 p7 l3-27 p20 l29-31 -- Al-Zubaidi et al.'s [1] review updated; eight low-latency features in four categories, each shown deployable in production -- SPECFAIL:INSTRUMENT
