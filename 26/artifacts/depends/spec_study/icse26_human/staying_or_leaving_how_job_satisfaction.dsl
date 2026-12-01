paper: staying_or_leaving_how_job_satisfaction
title: Staying or Leaving? How Job Satisfaction, Embeddedness and Antecedents Predict Turnover Intentions of Software Professionals
venue: ICSE 2026
note: no system. The subject is a population (software professionals, N=224) and a PLS-SEM model estimated on it. Page numbers are the arXiv:2512.00869v2 PDF pages (ACM camera-ready layout, no printed page numbers); line numbers are pdftotext -layout lines of that page and interleave the two columns.
note: replication package [40] on Zenodo holds the dataset (consenting respondents only), the R/cSEM analysis scripts and the survey instrument (p11 l47-50). Not provided for this study; no artifact: lines.
name: term turnover — turnover intention: willingness to leave one's organization (Intent to Stay scale, 3 items); the main endogenous variable, modelled reflectively
name: term satisfaction — overall job satisfaction (Short Index of Job Satisfaction, 5 items), reflective
name: term embeddedness — job embeddedness (Short Job Embeddedness scale, 18 items), formative: organizational and community links, fit and sacrifice
name: term worklife — work-life balance (Haar 3-item scale), reflective
name: term quality — job quality (revised Job Diagnostic Survey, 15 items), formative: autonomy, task identity, task significance, skill variety, feedback
name: term justice — organizational justice (8 items), formative: procedural, distributive, interactional
name: term tech-attitude — attitude toward technical software infrastructure (SIAS), reflective
name: term socio-attitude — attitude toward sociotechnical software infrastructure (SIAS), reflective
name: term neuroticism — Mini-IPIP neuroticism (one indicator dropped), reflective
name: term extraversion — Mini-IPIP extraversion (two indicators dropped), reflective
name: term conscientiousness — Mini-IPIP conscientiousness; excluded from the model for low reliability
name: term path — standardized PLS-SEM path coefficient β (bootstrapped, 10,000 resamples; cSEM 0.6.1); args are outcome qualifier then predictor
name: term indirect — exploratory indirect effect on turnover intention via the mediators satisfaction and embeddedness (table7)
name: term weight — outer weight of a formative indicator on its construct (table4)
name: term r2 — coefficient of determination of an endogenous construct (table6)
name: term reliability — reflective measurement quality: Cronbach's alpha, composite reliability ρC, AVE, Dijkstra-Henseler ρA (table3)
name: term fit — overall model fit index (SRMR, RMSEA)
name: term sample — the analysable survey responses
name: term power — post hoc statistical power (G*Power 3.1.9.7)
name: term instrument — the 77-item questionnaire and the hypothesized model
name: term retention — keeping software professionals in their organization
name: baseline Sharma — Sharma & Stol [67], PLS-SEM of onboarding success and turnover intentions of software professionals (N=102); R² ≈ 0.19 (inferred from p10 l30-33)
name: baseline Trinkenreich — Trinkenreich, Santos & Stol [72], PLS-SEM of intent to stay of software professionals; R² = 0.335 (p3 l10)

explain(turnover) -- shared goal: what shapes voluntary turnover
  explain(turnover(intention)) @ p2 l33-35 abstract p1 l46-48 p11 l12-16 -- RQ: which psychological, organizational and job-related factors shape turnover intentions of software professionals; the subject is a surveyed population, not a system -- SPECFAIL:HUMAN-SUBJECT
    sample(survey) = 224 respondents @ §4.4 p5 l55-59 p2 l51 -- 239 responses Dec 12 2024 to Jul 7 2025; 14 removed for failed attention checks; 1 for random responding (z=3.64); the sample and its size have no slot -- SPECFAIL:POPULATION
      sample(survey, languages) = 14 @ p5 l45-47 -- English plus 13 localized versions (Bengali, Chinese, Farsi, Finnish, French, German, Japanese, Portuguese, Russian, Spanish, Swedish, Thai, Urdu)
      sample(survey, countries, top3) = {brazil, china, finland} @ table1 p5 l14-17 p5 l62-70 -- 27%, 14%, 11% of respondents; 70% men, 26% women; experience 0–40 years, mean 10.4; 41% bachelor's, 35% master's
    power(model) = 99 % @ §4.4 p5 l27-44 -- post hoc G*Power on the most complex regression (job satisfaction: six predictors, two controls), alpha 0.05, medium effect f² 0.15; 93.7% at f² 0.10; both above 0.80 -- SPECFAIL:STATISTICS
    turnover(intention) depends-on {satisfaction, worklife, embeddedness} @ fig1 p9 l6-7 §3.2 p3 l57-58 p4 l4-7 -- hypothesized direct predictors H1, H2, H3; figure 1 carries all estimates and R² but is figure-only and pages are arXiv's, not camera-ready -- SPECFAIL:LOCUS
      turnover(intention) decreasing-in satisfaction @ abstract p1 l46-48 §5.2 p8 l52-56 p11 l23-25 -- H1 supported
        path(intention, satisfaction) = -0.35 @ table5 p8 l10 -- β; SE 0.08; t -4.30; 95% CI [-0.48, -0.17]; p<0.001; f² 0.11 (small to medium); no slot for SE, t, CI, p, f² -- SPECFAIL:STATISTICS
        ! path(intention, satisfaction) = -0.33 @ §5.2 p8 l54-55 -- results text gives β -0.33, 95% CI [-0.49, -0.16]; table5 and §6 p10 l47-48 give -0.35, [-0.48, -0.17]
      turnover(intention) decreasing-in embeddedness @ abstract p1 l46-48 §5.2 p8 l56-59 p11 l23-25 -- H3 supported
        path(intention, embeddedness) = -0.39 @ table5 p8 l12 -- β; SE 0.09; t -4.28; 95% CI [-0.59, -0.25]; p<0.001; f² 0.29 (medium to large) -- SPECFAIL:STATISTICS
          path(intention, embeddedness) < -0.35 @ §6 p10 l47-50 -- |β| for embeddedness (0.39) exceeds job satisfaction's (0.35), so embeddedness explains at least as much of intent to leave; the comparator is a sibling predictor, not a capitalised baseline -- SPECFAIL:NO-SUBJECT
      turnover(intention) decreasing-in worklife @ abstract p1 l48-49 §5.2 p8 l59-61 §6 p10 l55-57 -- H2 not supported: no direct effect; influence runs through satisfaction and embeddedness (see indirect below)
        path(intention, worklife) = -0.02 @ table5 p8 l11 -- direct effect; SE 0.07; t -0.23; 95% CI [-0.14, 0.12]; p 0.81; f² 0.00; the claim is a null result and no relation says "no effect" -- SPECFAIL:NULL-RESULT
        ! path(intention, worklife) ∈ [-0.28, -0.01] @ §5.2 p8 l60 -- results text prints a 95% CI that excludes zero, contradicting both "not supported" and table5's [-0.14, 0.12]
    turnover(intention, indirect) depends-on {justice, quality, worklife, tech-attitude, neuroticism} @ abstract p1 l32-34 §5.5 p9 l26-27 p9 l10-12 table7 p8 l48-59 p11 l34-37 -- exploratory mediation: satisfaction and embeddedness mediate justice, quality, work-life balance, technical attitude and neuroticism; the mediator lineage (justice → embeddedness → intention) cannot be nested because a goal cannot sit under a quantified line and antecedent measures do not refine turnover -- SPECFAIL:CONDITION-RULE
      turnover(intention, indirect) decreasing-in justice @ §5.5 p9 l22-27 -- strongest indirect effect, via embeddedness
        path(intention, indirect, justice) = -0.20 @ table7 p8 l53 -- SE 0.06; t -3.21; 95% CI [-0.35, -0.11]; p 0.001 -- SPECFAIL:STATISTICS
      turnover(intention, indirect) decreasing-in quality @ §5.5 p9 l16-19 -- via satisfaction
        path(intention, indirect, quality) = -0.14 @ table7 p8 l54 -- SE 0.03; t -4.10; 95% CI [-0.21, -0.07]; p<0.001 -- SPECFAIL:STATISTICS
      turnover(intention, indirect) decreasing-in worklife @ §5.5 p9 l22-27 §6 p10 l55-57 -- via satisfaction and embeddedness; the only route by which work-life balance affects turnover
        path(intention, indirect, worklife) = -0.14 @ table7 p8 l55 -- SE 0.04; t -3.41; 95% CI [-0.22, -0.06]; p<0.001 -- SPECFAIL:STATISTICS
      turnover(intention, indirect) decreasing-in tech-attitude @ §5.5 p9 l11-15 -- via satisfaction
        path(intention, indirect, tech-attitude) = -0.06 @ table7 p8 l56 -- SE 0.03; t -2.27; 95% CI [-0.11, -0.01]; p 0.02 -- SPECFAIL:STATISTICS
      turnover(intention, indirect) increasing-in neuroticism @ §5.5 p9 l19-21 -- via satisfaction and embeddedness
        path(intention, indirect, neuroticism) = 0.09 @ table7 p8 l57 -- SE 0.04; t 2.33; 95% CI [0.01, 0.17]; p 0.02 -- SPECFAIL:STATISTICS
      path(intention, indirect, socio-attitude) = -0.00 @ table7 p8 l58 -- no indirect effect; p 0.84 -- SPECFAIL:NULL-RESULT
      path(intention, indirect, extraversion) = -0.01 @ table7 p8 l59 §5.5 p9 l22 -- no indirect effect; p 0.97 -- SPECFAIL:NULL-RESULT

explain(satisfaction) -- shared goal: what shapes job satisfaction
  explain(satisfaction(job)) @ §5.3 p8 l63-65 p11 l26-28 -- antecedents of job satisfaction
    note: §5.3 p8 l64 says the seven hypotheses here are "H4, H6-H9, H12, and H13", but by the list in §3.2 H9 and H13 concern embeddedness and the satisfaction hypotheses actually tested are H4, H6, H7, H8, H10, H14
    satisfaction(job) depends-on {worklife, socio-attitude, tech-attitude, quality, extraversion, conscientiousness, neuroticism} @ §3.2 p4 l12-13 p4 l37-41 p4 l61 p4 l4-5 p4 l8 fig1 p9 l6-7 -- hypothesized H4, H6, H7, H8, H10, H12, H14; controls age and gender
      satisfaction(job) increasing-in quality @ abstract p1 l49-50 §5.3 p8 l66-69 §6 p10 l51-52 -- H8 supported; strongest antecedent of job satisfaction
        path(job, quality) = 0.41 @ table5 p8 l20 -- β from job quality to job satisfaction; SE 0.06; t 6.60; 95% CI [0.30, 0.55]; p<0.001; f² 0.43 (large) -- SPECFAIL:STATISTICS
        weight(job, quality) ∈ [0.36, 0.48] @ table4 p7 l49-57 §5.6 p10 l9-15 -- significant formative indicators of job quality: autonomy 0.47 (p 0.002), task significance 0.48 (p 0.002), feedback 0.36 (p 0.01); task identity 0.13 not significant; VIF 1.46–1.83, all below 3.3 -- SPECFAIL:STATISTICS
        weight(job, quality, skill-variety) = -0.30 @ table4 p7 l55 §5.6 p10 l12-13 §6.1 p10 l23-29 -- negative but not significant (t -1.50; 95% CI [-0.73, 0.06]; p 0.13); read as software professionals preferring to focus on specific tasks; a null result has no relation -- SPECFAIL:NULL-RESULT
      satisfaction(job) increasing-in worklife @ abstract p1 l49-50 §5.3 p8 l65-68 §6 p10 l51-52 -- H4 supported
        path(job, worklife) = 0.17 @ table5 p8 l22 -- β from work-life balance to job satisfaction; SE 0.06; t 2.78; 95% CI [0.05, 0.29]; p 0.005; f² 0.03 -- SPECFAIL:STATISTICS
        note: §5.3 p8 l68 gives f² 0.04 for this path; table5 gives 0.03
      satisfaction(job) increasing-in tech-attitude @ §5.3 p8 l69 p8 l62-64 §6 p10 l4-5 p11 l26-28 -- H7 by the list in §3.2 (p4 l39-40); the results text calls it H6
        path(job, tech-attitude) = 0.17 @ table5 p8 l16 -- SE 0.07; t 2.59; 95% CI [0.03, 0.30]; p 0.01; f² 0.04 (small) -- SPECFAIL:STATISTICS
        note: §3.2 numbers H6 = sociotechnical and H7 = technical (p4 l37-40); §5.3 reports the technical result as supporting H6 and the sociotechnical null as rejecting H7 (p8 l62-65)
      path(job, socio-attitude) = 0.01 @ table5 p8 l18 §5.3 p8 l64-65 §6 p10 l5-7 -- H6 not supported: attitude toward sociotechnical infrastructure is not a significant predictor; SE 0.07; t 0.19; 95% CI [-0.11, 0.14]; p 0.85; f² 0.00 -- SPECFAIL:NULL-RESULT
      satisfaction(job) decreasing-in neuroticism @ §5.3 p8 l66-68 §6 p10 l51-52 p11 l28 -- H14 supported
        path(job, neuroticism) = -0.12 @ table5 p8 l24 -- SE 0.06; t -2.02; 95% CI [-0.24, -0.00]; p 0.04; f² 0.04 (small) -- SPECFAIL:STATISTICS
      path(job, extraversion) = 0.05 @ table5 p8 l26 §5.3 p8 l69-70 p9 l10 -- H10 not supported: no significant relationship; SE 0.06; t 0.77; 95% CI [-0.07, 0.16]; p 0.44; f² 0.01 -- SPECFAIL:NULL-RESULT
      path(job, conscientiousness) ? @ §5.3 p9 l10-11 -- H12 not tested: conscientiousness removed from the model for poor reliability
      satisfaction(job) increasing-in age @ §5.5 p9 l28-29 -- control variable: older respondents report higher job satisfaction
        path(job, age) = 0.12 @ table5 p8 l28 -- SE 0.05; t 2.41; 95% CI [0.01, 0.21]; p 0.02; f² 0.03 -- SPECFAIL:STATISTICS
        note: §5.5 p9 l29 gives p 0.03; table5 gives 0.02
      path(job, gender) = -0.02 @ table5 p8 l30 §5.5 p10 l4 -- control: gender has no effect on job satisfaction; p 0.67 -- SPECFAIL:NULL-RESULT

explain(embeddedness) -- shared goal: what shapes job embeddedness
  explain(embeddedness(job)) @ §5.4 p9 l14-15 p11 l28-33 -- antecedents and composition of job embeddedness
    embeddedness(job) depends-on {worklife, justice, extraversion, conscientiousness, neuroticism} @ §3.2 p4 l14-15 p4 l48-50 p4 l62 p4 l6-7 p4 l9 fig1 p9 l6-7 -- hypothesized H5, H9, H11, H13, H15; controls age and gender
      embeddedness(job) increasing-in justice @ abstract p1 l50-51 §5.4 p9 l15-17 §6 p10 l52-54 p11 l28-29 -- H9 supported; strongest predictor of embeddedness
        path(job, justice) = 0.51 @ table5 p8 l34 -- β from organizational justice to job embeddedness; SE 0.06; t 8.55; 95% CI [0.40, 0.63]; p<0.001; f² 0.59 (large) -- SPECFAIL:STATISTICS
        note: §5.4 p9 l17 gives f² 0.43 for this path; table5 gives 0.59
        weight(job, justice) ∈ [0.41, 0.46] @ table4 p7 l66-69 §5.6 p10 l22-25 -- all three formative indicators significant: procedural 0.45 (p 0.001), distributive 0.46 (p<0.001), interactional 0.41 (p 0.001); VIF 1.23–1.28 -- SPECFAIL:STATISTICS
      embeddedness(job) increasing-in worklife @ §5.4 p9 l17-19 §6 p10 l52-54 -- H5 supported
        path(job, worklife) = 0.20 @ table5 p8 l33 -- β from work-life balance to job embeddedness; SE 0.07; t 2.77; 95% CI [0.04, 0.33]; p 0.006; f² 0.04 -- SPECFAIL:STATISTICS
      embeddedness(job) decreasing-in neuroticism @ §5.4 p9 l19-21 §6 p10 l54 -- H15 reported as supported
        path(job, neuroticism) = -0.13 @ table5 p8 l35 -- SE 0.07; t -1.93; 95% CI [-0.25, 0.01]; p 0.05; f² 0.05 (small) -- SPECFAIL:STATISTICS
        note: the 95% CI includes zero and p = 0.05, yet §5.4 counts H15 as supported
      path(job, extraversion) = -0.04 @ table5 p8 l36 §5.4 p9 l21-22 -- H11 not supported: no relationship; SE 0.06; 95% CI [-0.16, 0.09]; p 0.56; f² 0.01 -- SPECFAIL:NULL-RESULT
      path(job, conscientiousness) ? @ §5.4 p9 l22-23 -- H13 not tested: conscientiousness removed from the model
      path(job, age) = 0.00 @ table5 p8 l37 §5.5 p10 l4-5 -- control: no effect; p 0.98 -- SPECFAIL:NULL-RESULT
      path(job, gender) = 0.03 @ table5 p8 l38 §5.5 p10 l4-5 -- control: no effect; p 0.49 -- SPECFAIL:NULL-RESULT
    weight(job, organizational) ∈ [0.50, 0.63] @ table4 p7 l59-62 §5.6 p10 l16-18 §6.1 p10 l30-36 -- formative composition: organizational fit 0.63 and organizational sacrifice 0.50 significant (p<0.001); organizational links -0.04 not significant (p 0.66); VIF 1.27–2.37 -- SPECFAIL:STATISTICS
    weight(job, community) = -0.13 @ table4 p7 l63-65 §5.6 p10 l18-21 §6.1 p10 l30-36 p11 l29-33 -- community links -0.13 (p 0.06), community fit 0.05 (p 0.62), community sacrifice -0.12 (p 0.13): none significant; software professionals are anchored by workplace factors, not local or community ties; a null result has no relation -- SPECFAIL:NULL-RESULT

increase(r2) -- explanatory power of the PLS-SEM model against prior turnover models of software professionals
  r2(turnover) = 0.646 @ table6 p8 l44 §5.1 p8 l37-39 p11 l20-22 -- turnover intentions, non-bootstrapped model; adjusted 0.642; R² is named by the study rubric as a measure the table cannot host -- SPECFAIL:NO-MEASURE
    ! r2(turnover) = 0.656 @ §5.1 p8 l32-33 -- text gives 0.656; table6, p8 l38 and p11 l21 give 0.646
    r2(turnover, bootstrapped) = 0.463 @ table6 p8 l44 §5.1 p8 l40-43 -- adjusted 0.456; bootstrapped and non-bootstrapped read as conservative and optimistic estimates; together 45–65% of variance (p10 l18-19)
  r2(turnover) ∈ [+32, +46] pp @ §6 p10 l28-36 abstract p1 l34-37 -- absolute improvement of the non-bootstrapped model over prior work [67, 72] (65% vs 19–33%); bootstrapped +13 to +27 pp; the paper compares against two baselines in one sentence and vs takes one -- SPECFAIL:MULTI-BASELINE
    r2(turnover) = +46 pp vs Sharma @ §6 p10 l30-36 -- 65% vs 19%; relative +247% (bootstrapped +27 pp, +142%)
    r2(turnover) = +32 pp vs Trinkenreich @ §6 p10 l30-36 -- 65% vs 33%; relative +97% (bootstrapped +13 pp, +39%)
    note: the paper attributes the gain to grounding in behavioral theories (theory of reasoned action, theory of planned behavior) rather than the job demands–resources and onboarding models of the prior work (p10 l36-44)
  r2(satisfaction) = 0.573 @ table6 p8 l45 §5.1 p8 l39 -- job satisfaction; adjusted 0.556; bootstrapped 0.457 (adjusted 0.437) -- SPECFAIL:NO-MEASURE
  r2(embeddedness) = 0.594 @ table6 p8 l46 §5.1 p8 l39-40 -- job embeddedness; adjusted 0.586; bootstrapped 0.453 (adjusted 0.438) -- SPECFAIL:NO-MEASURE
  fit(model, srmr) = 0.08 @ §5.1 p8 l15-21 -- standardized root mean square residual, exactly at the recommended 0.08 threshold; read as moderate fit, with the caveat that the threshold comes from covariance-based SEM -- SPECFAIL:STATISTICS
  fit(model, rmsea) = 0.059 @ §5.1 p8 l27-30 -- root mean square error of approximation, within the commonly accepted range

provide(reliability) @ §4.6.1 p6 l36-47 §6.2 p11 l8-19 -- measurement model: reflective constructs judged against Hair et al. thresholds (alpha, ρC, ρA at least 0.70; AVE at least 0.50); a validation of the instrument rather than a measured property of a system -- SPECFAIL:INSTRUMENT
  reliability(outcomes, alpha) ∈ [0.77, 0.89] @ §4.6.1 p6 l48-51 table3 p7 l8-12 -- turnover intentions 0.77, job satisfaction 0.88, work-life balance 0.89; ρC 0.87–0.94; AVE 0.69–0.83; ρA 0.79–0.90; Cronbach's alpha and AVE are psychometric indices with no family -- SPECFAIL:NO-MEASURE
  reliability(attitudes, alpha) ∈ [0.89, 0.91] @ p6 l51-53 table3 p7 l14-16 -- technical 0.91, sociotechnical 0.89; ρC 0.93, 0.91; AVE 0.69, 0.69
  reliability(conscientiousness, alpha) = 0.62 @ §4.6.1 p6 l54-57 §6.2 p11 l10-11 -- ρC 0.33; AVE 0.17; ρA 0.49; could not be improved by dropping indicators; construct excluded, so H12 and H13 were not tested -- SPECFAIL:NO-MEASURE
  reliability(neuroticism, alpha) = 0.69 @ p6 l57-59 table3 p7 l18 -- borderline; kept after removing one indicator; ρC 0.83; AVE 0.61; ρA 0.70
  reliability(extraversion, alpha) = 0.75 @ p6 l59-60 p7 l4-5 table3 p7 l20 -- two indicators removed for low loadings; ρC 0.85; AVE 0.75; ρA 0.80
  reliability(job-characteristics, ave) ∈ [0.62, 0.78] @ p7 l6-17 table3 p7 l22-26 -- autonomy, task identity, task significance, skill variety, feedback after dropping low-loading indicators; ρC 0.83–0.88; task identity alpha 0.68 borderline
  reliability(org-links, alpha) = 0.49 @ table3 p7 l30 p7 l24-29 -- weak internal consistency; retained on ρC 0.78, AVE 0.63–0.64, ρA 0.66 and the theoretical importance of all embeddedness dimensions -- SPECFAIL:NO-MEASURE
    ! reliability(org-links, alpha) = 0.47 @ p7 l24 -- text gives 0.47; table3 gives 0.49
  reliability(community-links, alpha) = 0.47 @ p7 l37-43 table3 p7 l36 -- very weak internal consistency, ρA 0.48; retained on ρC 0.79 and AVE 0.65 after dropping one indicator
  reliability(justice, alpha) ∈ [0.77, 0.92] @ p7 l44-46 table3 p7 l40-42 -- procedural 0.77, distributive 0.92, interactional 0.81; ρC 0.87–0.96; AVE 0.69–0.93; ρA 0.78–0.91

provide(instrument) @ §4.2 p4 l34-61 §3 p3 l16-18 p11 l47-50 -- the questionnaire assembled from validated short scales and the 15-hypothesis PLS-SEM model, shared in the replication package; an instrument is not a measured property -- SPECFAIL:INSTRUMENT
  instrument(survey, items) = 77 @ §4.2 p5 l9-11 p4 l41-61 -- consent, screening, Intent to Stay (3), Short Index of Job Satisfaction (5), Haar work-life balance (3), Short Job Embeddedness (18), revised Job Diagnostic Survey (15), Mini-IPIP (15), organizational justice (8), demographics, two attention checks; item order randomized; localized into 13 languages
  instrument(survey, duration) ∈ [10, 15] min @ §4.3 p5 l19-22 -- time to fill, depending on optional demographic and open-ended questions
  instrument(model, hypotheses) = 15 @ abstract p1 l44 p2 l45-46 §3.2 p3 l57 p4 l4-62 -- H1–H15; 13 tested; supported H1, H3, H4, H5, H7, H8, H9, H14, H15; not supported H2, H6, H10, H11; untested H12, H13
  note: evidence for every number above is the survey instrument and 224 self-report responses analysed by R scripts, none of which is an artifact class the SPEC lists (survey instrument, responses, coding decisions) -- SPECFAIL:EVIDENCE-KIND

improve(retention) -- implications for software companies
  retention(professionals) depends-on {satisfaction, embeddedness} @ abstract p1 l40-46 §6.1 p10 l16-19 p10 l44-53 p11 l37-39 -- recommendation: retention strategies are best focused on fairness (organizational justice), meaningful work (job quality: autonomy, task significance, feedback from the work itself) and work-life balance, and on a positive perception of technical tools; there is no verb for "recommend", only for what the paper itself achieves -- SPECFAIL:NO-VERB
