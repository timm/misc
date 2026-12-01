paper: the_software_infrastructure_attitude_sc
title: The Software Infrastructure Attitude Scale (SIAS): A Questionnaire Instrument for Measuring Professionals' Attitudes Toward Technical and Sociotechnical Infrastructure
venue: ICSE 2026 (read from arXiv:2512.00855v1 preprint, 13 pages; page numbers are the preprint's)
system: SIAS
name: system SIAS — Software Infrastructure Attitude Scale: 11-item two-factor Likert questionnaire (6 technical + 5 sociotechnical items); a psychometric instrument, not software
name: baseline Constrained — the same CFA model with the technical–sociotechnical latent correlation fixed to 1.0 (Rönkkö & Cho model comparison)
name: config two-factor — CFA model with only the technical and sociotechnical factors, fitted on the CFA split half (N=123)
name: config five-factor — CFA model adding autonomy, feedback and job satisfaction factors, fitted on the full sample (N=225)
name: term attitude — the measured construct: a professional's overall evaluation (cognitive, affective, behavioral) of their work infrastructure
name: term tech — technical-infrastructure subscale / factor (tools and systems individuals use alone)
name: term socio — sociotechnical-infrastructure subscale / factor (tools, practices and processes needing multiple actors)
name: term efa — exploratory factor analysis, maximum likelihood + oblimin, R psych 2.5.3, on the EFA split half (N=122)
name: term cfa — confirmatory factor analysis, R lavaan 0.6-18
name: term autonomy — autonomy subscale of the revised Job Diagnostic Survey
name: term feedback — feedback-from-the-job-itself subscale of the revised Job Diagnostic Survey
name: term satisfaction — 5-item Short Index of Job Satisfaction
name: term criterion — criterion-related (concurrent) validity via linear regression, full sample, R lm 4.3.3
name: term discriminant — discriminant validity via HTMT, Fornell–Larcker and constrained-model comparison
name: term favorability — expert panel rating (+5 to -5) of how favourable each item is toward its construct (Trochim)
note: no artifact package was provided; the paper's replication package (item pools with per-item drop reasons, favourability ratings, ChatGPT prompts, consenting participants' data, R scripts) is at Zenodo doi:10.5281/zenodo.15962431 [44] and is not represented by artifact: lines
note: pdftotext -layout interleaves the two columns, so an l-range names a layout line that may carry text from both columns; the token is still unique per page

enable(measurement(attitude, infrastructure)) @ abstract p1 l44-47 p2 l15-19 §1 p2 l17-19 -- RQ: can software professionals' attitudes toward technical and sociotechnical infrastructure be validly measured with a psychometric scale? Answer: yes, with SIAS; usable by researchers as a survey construct and by organisations for employee surveys -- SPECFAIL:INSTRUMENT
  provide(definition(infrastructure)) @ §3.1 p4 l30-35 §2.1 p3 l38-51 -- Trochim step 1, define the construct: two dimensions split by whether the system needs multiple actors (Ottens et al.) -- SPECFAIL:NO-VERB SPECFAIL:CONDITION-RULE
    definition(infrastructure, technical) ? @ §3.1 p4 l46-54 -- Definition 1: tools and technical systems individuals use to perform their work (hardware, languages, frameworks, VCS, testing tools, networks, security) -- SPECFAIL:NO-NUMBER
    definition(infrastructure, sociotechnical) ? @ §3.1 p4 l56-62 -- Definition 2: tools, practices and processes used to communicate and organise work (management processes, communication tools, documentation, coding standards, code review, sprints, meetings) -- SPECFAIL:NO-NUMBER
  items(attitude, infrastructure, SIAS) = 11 @ §4.2 p8 l21-26 fig1 -- final scale after iterative EFA: 6 technical + 5 sociotechnical items (Table 3)
    items(attitude, infrastructure, generated, SIAS) = 228 @ §3.2 p5 l18-37 fig1 -- summed: 57 tech + 71 socio by 8 domain experts, plus 50 + 50 by ChatGPT-4o (7 July 2024); per-stage counts are only in Figure 1; pipeline stage, not a refinement -- SPECFAIL:OTHER SPECFAIL:LOCUS
    items(attitude, infrastructure, pruned, SIAS) = 82 @ §3.3 p5 l7-9 -- 35 tech + 47 socio after the first two authors removed over-specific and duplicate items
    items(attitude, infrastructure, preliminary, SIAS) = 20 @ §3.4 p5 l44-48 -- 10 per dimension: item-total correlation ≥ 0.6, then the 10 highest Welch t between lowest and highest favourability quartiles; 5 regular + 5 reversed per dimension
    items(attitude, infrastructure, reversed, SIAS) = 1 @ §5.1 p11 l12-16 -- all but one reverse-worded item (tech10) dropped for low communality or loading; limitation for inattentive responding
    items(attitude, infrastructure, llm, SIAS) = 6 @ §5.1 p11 l20-26 -- 6 of the 11 final items originated from the LLM (2 tech, 4 socio); same validation as human-generated items
  raters(attitude, infrastructure, favorability, SIAS) = 23 experts @ §3.3 p5 l11-16 -- 14 professors, 2 postdocs, 7 graduate students in SE scored each item's favourability; item order randomised per rater -- SPECFAIL:EVIDENCE-KIND
    attention-check(attitude, infrastructure, favorability, SIAS) = 94.4% @ §3.3 p5 l22-29 -- 15 of the experts scored 94.4% of the 6 attention-check items correctly
    raters(attitude, infrastructure, favorability, excluded, SIAS) = 2 @ §3.4 p5 l35-42 -- two raters' technical totals (15, 29) far below the others (77–154); 21 raters kept for tech, 23 for socio
  sample(attitude, infrastructure, SIAS) = 225 professionals @ §4.1 p8 l4-6 abstract p1 l54-55 -- 239 complete responses minus failed attention checks; convenience + breadth sampling, 13 survey languages, 12 Dec 2024 – 7 Jun 2025; ages 18–65, freelancers excluded -- SPECFAIL:POPULATION
    sample(attitude, infrastructure, efa, SIAS) = 122 professionals @ §3.5 p6 l34-37 §4.2 p8 l32 -- random split with base R sample; item-to-response ratio 5.65, above Worthington & Whittaker's minimum of 100
    sample(attitude, infrastructure, cfa, SIAS) = 123 professionals @ §3.5 p6 l36-37 §4.3 p8 l9
    sample(attitude, infrastructure, demographics, SIAS) ? @ §4.1 table2 p7 l16-71 p8 l7-18 -- 70% men, 26% women; Brazil 27%, China 14%, Finland 11%, Thailand 9%; age mean 35.4 (19–61); experience 0–40 y, mean 10.4; 41% bachelor's, 36% master's; 31% in 1,000–9,999-employee firms -- SPECFAIL:HUMAN-SUBJECT
  mean(attitude, infrastructure, item, SIAS) ∈ [2.24, 3.80] @ §3.5 p6 l22-27 table1 p6 l6-29 -- per-item means on the 5-point scale; SD 0.84–1.20; skewness < |1.1|, kurtosis < |1.4|; item missingness mostly < 2.7% -- SPECFAIL:STATISTICS
    ! mean(attitude, infrastructure, item, tech9, SIAS) = 3.91 @ table1 p6 l16 -- Table 1 value lies outside the text's stated range 2.24–3.80
  provide(validity(attitude, infrastructure)) @ abstract p2 l15-17 §5 p10 l51-53 -- "strong psychometric validity, including construct, convergent, criterion-related, and discriminant validity"; verb wanted: validate -- SPECFAIL:NO-VERB
    provide(validity(attitude, infrastructure, construct)) @ §4.2 §4.3 §6 p11 l10-14 -- factorial validity: structure found by EFA on one half, confirmed by CFA on the other half -- SPECFAIL:NO-MEASURE
      factors(attitude, infrastructure, construct, efa, SIAS) = 2 @ §4.2 p8 l23-26 abstract p2 l5-6 -- two-factor structure matching the theoretical distinction: technical (6 items), sociotechnical (5 items)
        factors(attitude, infrastructure, construct, efa, initial, SIAS) = 3 @ §3.5 p6 l57-64 -- initial EFA before item removal (eigenvalues > 1 and parallel analysis); 56% cumulative variance; superseded after dropping cross-loading and low-communality items
        variance-explained(attitude, infrastructure, construct, efa, SIAS) = 65% @ §4.2 p8 l34-35 abstract p2 l6
        loadings(attitude, infrastructure, construct, efa, SIAS) ∈ [0.66, 0.88] @ §4.2 p8 l26-27 table3 p9 l6-17 -- primary loadings; minimal cross-loadings
        communality(attitude, infrastructure, construct, efa, SIAS) ≥ 0.55 @ §4.2 p8 l27-28 table3 p9 l6-17
        complexity(attitude, infrastructure, construct, efa, SIAS) ≈ 1.0 @ §4.2 p8 l35-36 table3 p9 l6-17 -- mean item complexity; per-item 1.0–1.1
        correlation(attitude, infrastructure, construct, efa, tech, socio, SIAS) = 0.63 @ §4.2 p8 l28-29 -- factor correlation, justifies the oblique (oblimin) rotation -- SPECFAIL:DIRECTION
        rmsea(attitude, infrastructure, construct, efa, SIAS) = 0.077 @ §4.2 p8 l30-34 table3 p9 l18 -- 90% CI [0.039, 0.112]; χ²(34) = 56.75, p = .009 (N = 122); RMSR = 0.03; TLI = 0.953 -- SPECFAIL:STATISTICS
        kmo(attitude, infrastructure, construct, efa, SIAS) = 0.90 @ §4.2 p8 l38-47 -- overall MSA, "marvelous"; item MSAs 0.86–0.93; Bartlett's sphericity χ²(45) = 825.59, p < .001 -- SPECFAIL:STATISTICS
      factors(attitude, infrastructure, construct, cfa, SIAS[two-factor]) = 2 @ §4.3 p8 l52-58 abstract p2 l7 -- 11 items on two correlated latent constructs; all loadings significant (p < .001); "excellent fit" on the held-out half
        cfi(attitude, infrastructure, construct, cfa, SIAS[two-factor]) = 0.993 @ §4.3 p8 l9-11 table5 p9 l45-47 -- N = 123: χ²(43) = 48.062, p = .275; TLI = 0.991 -- SPECFAIL:STATISTICS
        rmsea(attitude, infrastructure, construct, cfa, SIAS[two-factor]) = 0.032 @ §4.3 p8 l10-11 table5 p9 l48 -- 90% CI [0.000, 0.074]; p = .715 for RMSEA ≤ .05
        srmr(attitude, infrastructure, construct, cfa, SIAS[two-factor]) = 0.041 @ §4.3 p8 l11 table5 p9 l50
        loadings(attitude, infrastructure, construct, cfa, SIAS[two-factor]) ∈ [0.588, 0.866] @ §4.3 p8 l4-8 table4 p9 l23-37 -- standardized; tech 0.588–0.853, socio 0.685–0.866; tech10 (0.588) retained as the only negatively worded item
        correlation(attitude, infrastructure, construct, cfa, tech, socio, SIAS[two-factor]) = 0.601 @ §4.3 p8 l12-14 -- standardized latent correlation, p < .001: related yet distinct -- SPECFAIL:DIRECTION
      cfi(attitude, infrastructure, construct, cfa, SIAS[five-factor]) = 0.962 @ §3.5 p7 l9-21 table5 p9 l42-50 -- full sample: χ²(199) = 297.05, p < .001; TLI = 0.956; RMSEA = 0.047 [0.035, 0.058]; SRMR = 0.052; this model supplies the factor scores used in §4.5–4.7
    provide(validity(attitude, infrastructure, content)) @ §4.4 p8 l17-48 abstract p2 l7-9 -- face and content validity: the retained items cover the tripartite (cognitive, affective, behavioral) model of attitudes
      components(attitude, infrastructure, content, SIAS) = {cognitive, affective, behavioral} @ §4.4 p8 l22-38 -- tech4, tech7, socio2, socio5 cognitive; tech5, socio7 affective; tech8, tech9, tech10, socio6, socio9 behavioral; judged by the authors, not measured -- SPECFAIL:NO-NUMBER
        note: affective content is under-represented (2 of 11 items); accepted because the tripartite theory does not require equal shares (§5.1 p11 l33-43)
    provide(validity(attitude, infrastructure, convergent)) @ §4.5 p8 l40-59 abstract p2 l9-11 -- Pearson correlations of the two factor scores with theoretically related constructs, full sample
      correlation(attitude, infrastructure, convergent, tech, socio, SIAS) = 0.68 @ §4.5 p8 l47-48 table6 p9 l24 -- p < .001; "related but distinct aspects" -- SPECFAIL:DIRECTION
      correlation(attitude, infrastructure, convergent, tech, SIAS) ∈ [0.34, 0.47] @ §4.5 p8 l52-55 table6 p9 l24 -- with autonomy, feedback, satisfaction; all p < .001 -- SPECFAIL:STATISTICS
        correlation(attitude, infrastructure, convergent, tech, satisfaction, SIAS) = 0.47 @ §4.5 p8 l53 table6 p9 l24
        correlation(attitude, infrastructure, convergent, tech, feedback, SIAS) = 0.41 @ §4.5 p8 l53-54 table6 p9 l24
        correlation(attitude, infrastructure, convergent, tech, autonomy, SIAS) = 0.34 @ §4.5 p8 l54 table6 p9 l24
      correlation(attitude, infrastructure, convergent, socio, SIAS) ∈ [0.27, 0.48] @ §4.5 p8 l55-57 table6 p9 l25 -- with autonomy, feedback, satisfaction; text: satisfaction and feedback p < .001, autonomy p < .01
        correlation(attitude, infrastructure, convergent, socio, feedback, SIAS) = 0.48 @ §4.5 p8 l56 table6 p9 l25
        correlation(attitude, infrastructure, convergent, socio, satisfaction, SIAS) = 0.39 @ §4.5 p8 l56 table6 p9 l25
        correlation(attitude, infrastructure, convergent, socio, autonomy, SIAS) = 0.27 @ §4.5 p8 l57 table6 p9 l25
          note: Table 6 marks this .27 as *** (p < .0001 per its note) while the text gives p < .01 (p8 l57); the coefficient agrees, the significance label does not
    provide(validity(attitude, infrastructure, criterion)) @ §4.6 p9 l59-67 abstract p2 l11-12 -- concurrent validity: four linear regressions predicting autonomy, feedback and job satisfaction from the two attitude scores; verb wanted: predict -- SPECFAIL:NO-VERB
      beta(attitude, infrastructure, criterion, tech, autonomy, SIAS) = 0.310 @ §4.6 p9 l37-38 table7 p10 l11-12 -- text: β = .31, p = .001; Table 7: p < 0.0001; model R² = 0.110 -- SPECFAIL:STATISTICS
      beta(attitude, infrastructure, criterion, socio, autonomy, SIAS) = 0.099 @ §4.6 p9 l38-39 table7 p10 l13-14 -- p = .352: sociotechnical attitude does not predict autonomy
      beta(attitude, infrastructure, criterion, tech, feedback, SIAS) = 0.192 @ §4.6 p9 l39-41 table7 p10 l11-12 -- p = .045; model R² = 0.246
      beta(attitude, infrastructure, criterion, socio, feedback, SIAS) = 0.489 @ §4.6 p9 l39-41 table7 p10 l13-14 -- p < .0001; "notably stronger effect"; the only outcome socio predicts (§5 p10 l17-23)
      beta(attitude, infrastructure, criterion, tech, satisfaction, SIAS) = 0.573 @ §4.6 p9 l42-44 table7 p10 l11-12 -- direct model, p < .0001; model R² = 0.221
        beta(attitude, infrastructure, criterion, tech, satisfaction, mediated, SIAS) = 0.416 @ §4.6 p9 l44-45 table7 p10 l11-12 -- after adding autonomy and feedback, p = .0001; model R² = 0.460
      beta(attitude, infrastructure, criterion, socio, satisfaction, SIAS) = 0.208 @ table7 p10 l13-14 -- direct model, p = .129, not significant
        beta(attitude, infrastructure, criterion, socio, satisfaction, mediated, SIAS) = -0.095 @ §4.6 p9 l47-51 table7 p10 l13-14 -- p = .452; effect "dropped to non-significance, suggesting that its influence is mediated through feedback"
      beta(attitude, infrastructure, criterion, feedback, satisfaction, SIAS) = 0.593 @ §4.6 p9 l45-47 table7 p10 l17-18 -- strongest predictor in the mediated model, p < .0001 (text rounds to .60); a covariate, not the scale -- SPECFAIL:NO-SUBJECT
    provide(validity(attitude, infrastructure, discriminant)) @ §4.7 p9 l54-67 p10 l24-47 abstract p2 l12-14 -- HTMT, Fornell–Larcker and constrained-model comparison all support that the two constructs are empirically distinct
      htmt(attitude, infrastructure, discriminant, SIAS) < 0.85 @ §4.7 p10 l24-25 -- all HTMT ratios "well below" Henseler's 0.85 threshold -- SPECFAIL:STATISTICS
        htmt(attitude, infrastructure, discriminant, tech, socio, SIAS) = 0.596 @ §4.7 p9 l63-64
        htmt(attitude, infrastructure, discriminant, tech, SIAS) ∈ [0.242, 0.482] @ §4.7 p9 l64-66 -- against autonomy, feedback and job satisfaction -- SPECFAIL:MULTI-BASELINE
        htmt(attitude, infrastructure, discriminant, socio, SIAS) ∈ [0.152, 0.389] @ §4.7 p9 l66-67 -- against autonomy, feedback and job satisfaction
      ave-sqrt(attitude, infrastructure, discriminant, SIAS) > 0.631 @ §4.7 p10 l26-37 -- Fornell–Larcker: each construct's √AVE exceeds the model-implied tech–socio latent correlation (0.631); other latent correlations 0.293–0.431 -- SPECFAIL:STATISTICS
        ave-sqrt(attitude, infrastructure, discriminant, tech, SIAS) = 0.793 @ §4.7 p10 l27-28
        ave-sqrt(attitude, infrastructure, discriminant, socio, SIAS) = 0.787 @ §4.7 p10 l28
        correlation(attitude, infrastructure, discriminant, latent, tech, socio, SIAS) = 0.631 @ §4.7 p10 l32-33 -- CFA model-implied, corrected for measurement error, full sample (0.601 on the CFA half, §4.3)
      chi-square-diff(attitude, infrastructure, discriminant, cfa, SIAS[two-factor]) = 170.1 vs Constrained @ §4.7 p10 l38-43 -- χ²(1), p < .001: freely estimated correlation vs correlation fixed to 1.0 (Rönkkö & Cho) -- SPECFAIL:STATISTICS
        aic(attitude, infrastructure, discriminant, cfa, SIAS[two-factor]) = 2394.1 vs Constrained @ §4.7 p10 l43-44 -- constrained model 2562.1; lower is better
        bic(attitude, infrastructure, discriminant, cfa, SIAS[two-factor]) = 2478.6 vs Constrained @ §4.7 p10 l44 -- constrained model 2643.9; lower is better
  provide(reliability(attitude, infrastructure)) @ §6 p11 l27-28 -- "strong empirical support for the reliability of the scale"
    reliability(attitude, infrastructure, SIAS) ? @ §5.1 p11 l17-18 §6 p11 l27-28 -- "internal consistency" and "reliability" asserted; no Cronbach's alpha, omega or test-retest coefficient is reported anywhere in the paper
      note: measurement invariance (gender, region, job role) and test-retest reliability were explicitly not assessed (§5.1 p11 l44-48)

provide(exemplar(scale-construction)) @ §5 p10 l39-46 §1 p4 l11-14 -- methodological contribution: an exemplar of scale construction for SE; claimed novelty: prior SE scales stopped at expert review without psychometric evaluation -- SPECFAIL:NO-VERB
  exemplar(scale-construction, se, SIAS) ? @ §5 p10 l39-46 -- pairs with Graziotin et al.'s guidelines; not evaluated, a contribution claim -- SPECFAIL:NO-NUMBER
