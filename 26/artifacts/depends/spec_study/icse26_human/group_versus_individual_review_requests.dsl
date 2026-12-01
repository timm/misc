# Claim lineage, SPEC v1.0 study. MSR quantitative paper (Mozilla review data). No software system, no artifact package.
paper: icse26-group-versus-individual-review-requests
title: Group versus Individual Review Requests: Tradeoffs in Speed and Quality at Mozilla Firefox
venue: ICSE-SEIP 2026 (arXiv:2601.01514v1, 4 Jan 2026)
note: the paper evaluates a review-assignment practice, not a program; GroupReview below is that practice (SPECFAIL:NO-SUBJECT on every line that names it)
note: loci are page/line of pdftotext -layout on the arXiv v1; two-column layout means one line number covers both columns (SPECFAIL:LOCUS)
name: system GroupReview — revision whose first review request(s) went to a reviewer group ("group-only"); a practice, not a program
name: baseline Individual — revision whose first review request(s) went to named reviewers ("individual-only")
name: config mixed — first review requests went to both a group and individuals ("mixed")
name: term firefox — Mozilla Firefox revisions on Phabricator, June 2018 to 8 March 2025
name: term herald — Phabricator Herald rules that assign reviewers automatically, mostly to groups
name: term staff — author affiliation, Mozilla staff versus external contributor
name: term expertise — author's prior revision success rate (percentage of accepted revisions)
name: term focus-group — 23 May 2025 session with senior Mozilla developers, plus a survey for those who left early
name: term regressions — revisions later identified as causing a regression; the paper's proxy for review quality
name: term association — an effect size between two variables (Cramér's V or Cliff's delta), not a measure of either
name: term importance — Grömping relative importance, the share of adjusted R² attributed to a feature

explain(performance)
  explain(latency(review))
    explain(latency(review, accept))
      latency(review, accept, GroupReview) ≈ 0 s vs Individual @ abstract p1 l32-34 -- "negligible association with review velocity"; a null result, restated p2 l28-29, p6 l70-71, p9 l32-33, p10 l4-5 -- SPECFAIL:DIRECTION
        latency(review, accept, firefox, GroupReview) = -12533 s vs Individual @ §4.1 table3 p6 l27 -- linear-regression coefficient, error 5345, p < 0.05; relative importance 0.04% (p6 l64-67) -- SPECFAIL:STATISTICS
        latency(review, accept, firefox, GroupReview[mixed]) = -4973 s vs Individual @ §4.1 table3 p6 l26 -- not significant, error 11447; relative importance 0.06% -- SPECFAIL:STATISTICS
      fit(review, accept, linear-regression) ∈ [0.09, 0.33] adjusted-r2 @ §4 p5 l60-61 -- adjusted R² across 36 preprocessing variants (3·3·2·2) -- SPECFAIL:STATISTICS
        fit(review, accept, linear-regression, best) = 0.33 adjusted-r2 @ §4 p5 l63-67 p6 l52 -- severity removed, deleted reviews excluded, time-to-accept under the 99th percentile; 66,318 revisions -- SPECFAIL:STATISTICS
        fit(review, accept, linear-regression, deleted-included) = 0.31 adjusted-r2 @ §4 p5 l67-69 -- 173,701 revisions; "similar results" -- SPECFAIL:POPULATION
      importance(review, accept, diffs-and-comments) = 79% @ §4.1 p6 l38-39 -- num_diffs plus author and non-author comments -- SPECFAIL:STATISTICS
      importance(review, accept, size) = 9% @ §4.1 p6 l40-41 -- LOC added plus stack size -- SPECFAIL:STATISTICS
      importance(review, accept, reviewer-count) = 4% @ §4.1 p6 l41-42 -- "similar to previous works" -- SPECFAIL:STATISTICS
      importance(review, accept, assignment) < 1.5% @ §4.1 p6 l42-44 -- every other factor, including the review assignment process -- SPECFAIL:STATISTICS
      latency(review, accept, perceived) ? @ §4.3.3 p9 l21-33 -- developers name LOC changed, discussion length, author experience, reviewer workload, author-reviewer relationship; "align with existing data" -- SPECFAIL:EVIDENCE-KIND

explain(correctness)
  explain(regressions(revision))
    regressions(revision, GroupReview) < 1× vs Individual @ abstract p1 l32-33 -- "improved review quality, characterized by fewer regressions"; an association, not a reduction; restated p2 l25-27, p8 l13-15, p9 l60-62, p10 l35-37 -- SPECFAIL:NO-VERB
      regressions(revision, odds, firefox, GroupReview) = 0.70× vs Individual @ §4.2 table4 p7 l10 p7 l47-50 -- odds ratio; logistic coefficient -0.36, error 0.02, p < 0.001 -- SPECFAIL:NO-MEASURE
      regressions(revision, odds, firefox, GroupReview[mixed]) = 0.94× vs Individual @ §4.2 table4 p7 l24 -- not significant; coefficient -0.06, error 0.05 -- SPECFAIL:NO-MEASURE
      regressions(revision, self-selection, GroupReview) ? vs Individual @ §5.1 p9 l70-75 p8 l4-9 -- hypothesis: reviewers self-select on interest, availability and expertise instead of being author-picked; "more research would be required"
    fit(revision, logistic-regression) = 0.10 mcfadden-r2 @ §4.2 p6 l56-57 p10 l19-21 -- "weak-to-modest" fit; no effect size computed -- SPECFAIL:STATISTICS
    regressions(revision, odds, stack-size) = 1.65× @ §4.2 table4 p7 l8 p7 l39-46 -- odds ratio per unit; with enhancement 1.49, deletions-only 0.77, LOC added 1.23 the strongest factors -- SPECFAIL:NO-MEASURE
    regressions(revision, odds, staff) = 1.21× @ §4.2 table4 p7 l14 p9 l48-55 -- is_staff odds ratio; developers: staff take complex tasks with tight deadlines, non-staff patches are reviewed more rigorously -- SPECFAIL:HUMAN-SUBJECT
    reviewers(revision, completed, GroupReview) ≈ 1× vs Individual @ §4.2.1 p7 l53-55 -- mean 1.16 completed reviews for both; Mann-Whitney p = 1; reviewer count does not explain the group effect -- SPECFAIL:STATISTICS
    association(revision, first-review-type, herald) = 0.513 cramers-v @ §4.2.1 p8 l12-14 -- Herald rules "favor group review requests heavily" -- SPECFAIL:DIRECTION
    association(revision, comments, herald) ∈ [0.079, 0.091] cliffs-delta @ §4.2.1 p8 l16-21 -- author 0.091, reviewer 0.079; negligible against first review type, so discussion does not explain -- SPECFAIL:NO-MEASURE
    association(revision, issue-type, herald) = 0.084 cramers-v @ §4.2.1 p8 l22-23 -- Herald used more for tasks than defects -- SPECFAIL:NO-MEASURE
    association(revision, issue-type, first-review-type) = 0.052 cramers-v @ §4.2.1 p8 l24-26 -- negligible; issue type does not explain fewer regressions -- SPECFAIL:NO-MEASURE
    association(revision, first-review-type, staff) = 0.076 cramers-v @ §4.2.1 p8 l33-34 -- staff more likely to request group reviews -- SPECFAIL:HUMAN-SUBJECT
    association(revision, issue-type, staff) = 0.092 cramers-v @ §4.2.1 p8 l35-36 -- contributors more likely to work on enhancements -- SPECFAIL:NO-MEASURE
    association(revision, regressions, staff) = 0.021 cramers-v @ §4.2.1 p8 l43-45 -- negligible; author affiliation does not explain fewer regressions -- SPECFAIL:NO-MEASURE
    association(revision, expertise, staff) = -0.019 cliffs-delta @ §4.2.1 p8 l51-55 -- negligible; affiliation is not expertise -- SPECFAIL:NO-MEASURE
    association(revision, first-review-type, expertise) = 0.102 cliffs-delta @ §4.2.1 p8 l59-63 -- experts make more individual-only requests -- SPECFAIL:HUMAN-SUBJECT
    association(revision, regressions, expertise) ? @ §4.2.1 p8 l63-65 -- "unrelated to either velocity or quality"; no statistic printed -- SPECFAIL:NO-MEASURE
    abandonment(revision, GroupReview) ≈ 1× vs Individual @ §4.2.1 p8 l65-69 -- ratio of accepted to abandoned revisions not different; p = 0.191 -- SPECFAIL:STATISTICS
    association(revision, regressions, mediators) ≈ 0 @ §4.2.1 p8 l71-75 §5.1 p9 l63-69 -- none of affiliation, expertise, task type, Herald, reviewer count or discussion length explains the group effect -- SPECFAIL:NO-VERB

improve(usability)
  effort(review, load-balancing, GroupReview) ? @ abstract p1 l35 §4.3.1 p8 l54-68 -- perceived benefit: group requests "spread the load", otherwise the same few experts are overloaded; focus-group theme -- SPECFAIL:NO-NUMBER
  effort(review, training, GroupReview) ? @ abstract p1 l35-36 §4.3.1 p8 l64-68 -- perceived benefit: new team members build reviewing knowledge -- SPECFAIL:NO-NUMBER
  effort(review, visibility, GroupReview) ? @ §4.3 p9 l34-37 -- perceived benefit: broader visibility -- SPECFAIL:NO-NUMBER
  effort(review, reviewer-choice, GroupReview) ? @ §4.3.1 p8 l41-52 -- used when the author is unsure whom to ask; Herald "helps new people get a review" (p9 l4-13) -- SPECFAIL:NO-NUMBER
  practice(review, deletion, GroupReview) ? @ §4.3.2 p9 l8-19 -- practices vary across teams; some delete the group request once a member picks it, to save the others' time -- SPECFAIL:EVIDENCE-KIND

explain(population)
  revisions(firefox, phabricator) = 240226 @ §3.1.1 p2 l18 p4 l24 -- all Firefox revisions June 2018 to 8 March 2025 -- SPECFAIL:POPULATION
    revisions(firefox, phabricator, filtered) = 175330 @ §3.1.1 p4 l47-49 -- 70% kept after inclusion and exclusion criteria -- SPECFAIL:POPULATION
      revisions(firefox, phabricator, filtered, bugbug) = 66318 @ abstract p1 l30 §3.1.2 p4 l11 -- final dataset behind the reported models; bugbug covers only two years -- SPECFAIL:POPULATION
  share(revisions, group-only) = 33.2% @ §3.2.2 p4 l55-58 -- classified by initial review request(s) -- SPECFAIL:POPULATION
  share(revisions, mixed) = 4.2% @ §3.2.2 p4 l55-58 -- SPECFAIL:POPULATION
  share(revisions, individual-only) = 62.7% @ §3.2.2 p4 l55-58 -- SPECFAIL:POPULATION
  share(revisions, regression) = 25.6% @ §3.2.3 p5 l23-26 -- later identified as causing a regression; recent ones may still be undiscovered -- SPECFAIL:POPULATION
  share(revisions, deleted-group-request) = 3% @ §3.1.2 p4 l4-5 §4.3.2 p9 l9-11 -- group request deleted by the accepting reviewer, masquerading as individual -- SPECFAIL:POPULATION
    share(revisions, deleted-group-request, team) ∈ [0.6, 13.9]% @ §4.3.2 p9 l10-11
  share(reviews, herald) = 18.6% @ §4.2.1 p8 l10-11 -- reviews requested by Herald rules -- SPECFAIL:POPULATION
  participants(focus-group) = 5 developers @ §4.3 p8 l26-30 -- nine senior (10+ years) Mozilla developers invited; five stayed 45 minutes, four answered a survey -- SPECFAIL:POPULATION
  agreement(focus-group, models) ? @ §4.3 p9 l20-23 -- developers "generally agree with the models" for velocity and quality -- SPECFAIL:NO-VERB
  novelty(mozilla, review, post-2018) ? @ §2.1 p3 l14-16 -- no study of Mozilla code review since the 2018 move to Phabricator -- SPECFAIL:NO-VERB

recommendation(group-review, industry) ? @ §5.2 p10 l11-13 -- "organizations consider using group review requests, in addition to individual requests"; prescriptive -- SPECFAIL:NO-VERB
