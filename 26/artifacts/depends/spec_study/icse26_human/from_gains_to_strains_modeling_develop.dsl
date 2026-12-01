paper: from_gains_to_strains_modeling_develop
title: From Gains to Strains: Modeling Developer Burnout with GenAI Adoption
venue: ICSE-SEIS 2026
system: GenAI
name: system GenAI — adoption of generative-AI tools in software development work; the paper's "treatment", a practice experienced by 442 surveyed developers, not a software system with an artifact
name: term jdr — the Job Demands–Resources model, the analytic lens; demands and resources are formative higher-order constructs, burnout a reflective one
name: term job-demands — organizational pressure + workload (lower-order constructs Org1-Org4, Work1-Work4)
name: term job-resources — autonomy (Auto1-Auto3) + learning resources (single item Res)
name: term ai-perception — single-item control variable: agreement with "I feel positive about AI usage"
name: term burnout — four Likert items: workload manageability, exhaustion, cynicism, job insecurity (Burn1-Burn4)
name: term coder — role coded binary: frequent coder (software-development focus) = 1, non-frequent coder = 0
name: term size — organization size, ordinal S/M/L/XL = 1-4
name: term seniority — industry experience, ordinal <5 / 6-10 / 11-20 / >20 years = 1-4
name: benchmark survey — the 15-question JD–R questionnaire (5-point Likert, one open-ended item on training, one on experiences); 688 responses, 442 valid; 56 OSS communities; open two weeks
paper-file: /Users/timm/gits/timm/misc/26/artifacts/depends/pdfs/icse26_human/from_gains_to_strains_modeling_devel.pdf
note: no artifact package was provided; the paper's supplementary appendix is Zenodo 10.5281/zenodo.17232161 [3] (questionnaire, item mapping, EFA and PLS tables, codebook); no artifact: lines are written
note: pages are those of the arXiv v2 preprint (2510.07435v2, ICSE-SEIS camera-ready layout, 12 pages), not proceedings page numbers; lines are from pdftotext -layout per page
note: SPECFAIL:NO-SUBJECT at header level — the subject GenAI is a practice (GenAI adoption) experienced by people, not a system under evaluation; quantified instrument lines under provide(validity) carry no subject at all; logged in the fail.json
note: all quantified lines are associations from a cross-sectional survey (§7 p9 l57-59); PLS-SEM path coefficients are standardized and unitless; OLS coefficients are on 1-5 Likert composites

explain(burnout)
  explain(burnout(developers, genai))
    burnout(developers, genai, GenAI) increasing-in job-demands @ abstract p1 l28-30 §5.2 p7 l8-11 table3 p7 l40 fig2 -- H1 supported: PLS-SEM path β=0.398, SD 0.044, 95% CI [0.313, 0.483], p<.001, 5,000 bootstrap subsamples, N=442; the paper claims association, not causation -- SPECFAIL:STATISTICS
      burnout(developers, genai, GenAI) increasing-in workload @ fig2 p6 l49 p7 l13-15 p6 l14-16 -- Workload→Job Demands outer weight 0.972, p<.05: "Workload has a stronger contribution" than organizational pressure -- SPECFAIL:STATISTICS
      burnout(developers, genai, GenAI) increasing-in organizational-pressure @ fig2 p6 l44 p6 l14-17 p6 l19-24 -- outer weight 0.532, p=.064 (marginal); retained because its outer loading is > 0.5 -- SPECFAIL:STATISTICS
    burnout(developers, genai, GenAI) decreasing-in job-resources @ abstract p1 l29-30 §5.2 p7 l11-13 table3 p7 l41 fig2 -- H2 supported: β=−0.360, SD 0.042, 95% CI [−0.445, −0.278], p<.001 -- SPECFAIL:STATISTICS
      burnout(developers, genai, GenAI) decreasing-in autonomy @ fig2 p6 l65 p7 l14-15 p6 l17-18 -- Autonomy→Job Resources outer weight 0.901, p<.05: the stronger of the two resources -- SPECFAIL:STATISTICS
      burnout(developers, genai, GenAI) decreasing-in learning-resources @ fig2 p6 l70 p6 l17-18 -- Learning Resources→Job Resources outer weight 0.564, p<.05; single-item construct -- SPECFAIL:STATISTICS
    burnout(developers, genai, GenAI) decreasing-in ai-perception @ abstract p1 l29-30 §5.2 p7 l16-18 table3 p7 l42 -- H3 supported: β=−0.246, SD 0.048, 95% CI [−0.334, −0.148], p<.001; "more favorable AI perceptions correspond to lower burnout" -- SPECFAIL:STATISTICS
    burnout(developers, genai, GenAI) depends-on none @ §6.2 table4 p8 l45 p8 l57-60 -- H4a unsupported: OLS β coder −0.06, size 0.08, seniority −0.12, none significant after Benjamini–Hochberg; "burnout is a broadly experienced phenomenon regardless of developers' characteristics" -- SPECFAIL:OTHER
    variance-explained(burnout, developers, genai, GenAI) = 39.8% @ §5.2 fig2 p6 l55 p7 l19-23 -- R²=0.398 for Burnout in the PLS-SEM structural model; "moderate explanatory power" by organizational-research convention (.30-.40) -- SPECFAIL:STATISTICS
    predictive-relevance(burnout, developers, genai, GenAI) = 0.373 @ §5.2 p7 l24-30 -- Stone–Geisser Q² via blindfolding in SmartPLS 4; values above 0 indicate predictive relevance -- SPECFAIL:STATISTICS
    fit(burnout, developers, genai, GenAI) < 0.10 SRMR @ §5.2 p7 l31-34 -- "our models' SRMR meets the threshold" (0.08 conservative, 0.10 lenient); the SRMR value itself is not printed -- SPECFAIL:STATISTICS
    variance-explained(developers, genai, ols, GenAI) ∈ [0.10, 0.30] @ §6.1 p8 l21-25 -- R² and adjusted R² of the five OLS models (burnout, organizational pressure, workload, autonomy, learning resources) "fall within this range"; values not printed -- SPECFAIL:STATISTICS
    participants(developers, genai, survey, GenAI) = 442 developers @ abstract p1 l22 §4 p4 l66-69 table1 p4 l3 -- 688 responses received, invalid ones excluded; recruited from 56 OSS communities and professional groups; survey took 5-8 minutes -- SPECFAIL:POPULATION
      participants(developers, genai, survey, men, GenAI) = 90.05% @ table1 p4 l7-8 p4 l71-72 -- 398 men, 44 gender minorities (9.95%)
      participants(developers, genai, survey, senior, GenAI) = 360 developers @ p4 l37-38 table1 p4 l29-33 -- six or more years of industry experience; 1-5 years: 82 (18.55%)
      participants(developers, genai, survey, large-org, GenAI) = 56.79% @ p4 l36-37 table1 p4 l24-28 -- L (250-4999) or XL (5000+) employees
    themes(developers, genai, jdr, GenAI) = 5 codes @ §5.1 p5 l46-58 §5.2 p7 l44-50 -- concurrent embedded design: N=221 open-ended responses coded to Organizational Pressure, Workload, Autonomy, Learning Resources, AI-Perception; two coders, Jaccard inter-rater agreement 90% on 20%; quotes contextualize each path -- SPECFAIL:EVIDENCE-KIND

explain(job-demands)
  explain(job-demands(developers, genai))
    organizational-pressure(developers, genai, GenAI) increasing-in coder @ §6.2 table4 p8 l47 p8 l61-63 -- H4b: OLS β=0.51, BH-adjusted p<.05; frequent coders report more AI-adoption pressure -- SPECFAIL:HUMAN-SUBJECT
    organizational-pressure(developers, genai, GenAI) increasing-in size @ §6.2 table4 p8 l47 p8 l62-63 p8 l4-6 -- H4b: β=0.41, p<.001; industry seniority not significant (−0.06), so H4b holds only for role and organization size -- SPECFAIL:HUMAN-SUBJECT
    workload(developers, genai, GenAI) depends-on none @ §6.2 table4 p8 l48 p8 l7-10 -- H4c unsupported: β coder −0.02, size 0.01, seniority −0.02, none significant -- SPECFAIL:OTHER

explain(job-resources)
  explain(job-resources(developers, genai))
    autonomy(developers, genai, GenAI) decreasing-in size @ §6.2 table4 p8 l49 p8 l11-14 -- H4d: β=−0.13, p<.001; developers in larger organizations perceive less discretion -- SPECFAIL:HUMAN-SUBJECT
    autonomy(developers, genai, GenAI) increasing-in seniority @ §6.2 table4 p8 l49 p8 l17-20 -- H4d: β=0.18, p<.001; coder −0.06 not significant -- SPECFAIL:HUMAN-SUBJECT
    learning-resources(developers, genai, GenAI) increasing-in size @ §6.2 table4 p8 l50 p8 l26-33 -- H4e: β=0.28, p<.001 -- SPECFAIL:HUMAN-SUBJECT
    learning-resources(developers, genai, GenAI) increasing-in seniority @ §6.2 table4 p8 l50 p8 l30-33 -- H4e: β=0.14, p<.05; coder 0.33 not significant -- SPECFAIL:HUMAN-SUBJECT
    learning-resources(developers, genai, GenAI) ∈ {internal-training, training-artifacts, self-study, tool-support, peer-mentoring, budget, formal-courses} @ §6.2 table5 p9 l4-30 p8 l53-60 -- taxonomy of organizational support from 361 open-ended responses; open coding, negotiated codebook, Jaccard inter-rater agreement 92% on 20%; percentages are shares of the 361 responses -- SPECFAIL:EVIDENCE-KIND
      note: the text (p8 l59-60, table 5 caption p9 l4) says "six categories"; Table 5 lists seven codes; the shares below sum to 85.54% plus 22.4% "no meaningful support", so responses were multi-coded or the categories are not exhaustive
      learning-resources(developers, genai, no-support, GenAI) = 22.4% @ §6.2 p8 l62-63 -- "organizations provided no meaningful support for learning resources"
      learning-resources(developers, genai, internal-training, GenAI) = 30.2% @ table5 p9 l9-11 p8 l64-65 -- workshops, bootcamps, scheduled live or recorded sessions; the most frequent form
      learning-resources(developers, genai, training-artifacts, GenAI) = 19.04% @ table5 p9 l12-14 p8 l65 -- videos, docs, tutorials, wikis, tip sheets, online courses
      learning-resources(developers, genai, self-study, GenAI) = 15.23% @ table5 p9 l15-17 p9 l36-37 -- learning on the participant's own time and money
        learning-resources(developers, genai, self-study, GenAI) decreasing-in size @ §6.2 p9 l36-39 table5 -- "self-study is more common in small organizations", read off the size-distribution glyphs in Table 5; no numbers printed -- SPECFAIL:LOCUS
        learning-resources(developers, genai, self-study, GenAI) increasing-in seniority @ §6.2 p9 l39-43 table5 -- "more senior developers tend to rely on self-study"; glyphs only -- SPECFAIL:LOCUS
      learning-resources(developers, genai, tool-support, GenAI) = 7.87% @ table5 p9 l19 -- paid subscriptions
      learning-resources(developers, genai, peer-mentoring, GenAI) = 6.6% @ table5 p9 l20-22
      learning-resources(developers, genai, budget, GenAI) = 4.57% @ table5 p9 l23-25 -- course fees, conference and workshop registration
      learning-resources(developers, genai, formal-courses, GenAI) = 2.03% @ table5 p9 l26-30 -- external or credentialed courses and certifications

provide(validity)
  provide(validity(survey, jdr))
    reliability(survey, jdr, burnout) ∈ [0.718, 0.825] @ §5.2 table2 p6 l48 p6 l33-37 -- Cronbach α 0.718, CR ρa 0.724, ρc 0.825, all within the 0.70-0.90 acceptable range; AVE 0.542 > 0.50 -- SPECFAIL:INSTRUMENT
    reliability(survey, jdr, organizational-pressure) ∈ [0.827, 0.879] @ table2 p6 l50 -- α 0.827, ρa 0.879, ρc 0.875; AVE 0.642 -- SPECFAIL:INSTRUMENT
    reliability(survey, jdr, workload) ∈ [0.801, 0.866] @ table2 p6 l54 -- α 0.801, ρa 0.845, ρc 0.866; AVE 0.621 -- SPECFAIL:INSTRUMENT
    reliability(survey, jdr, autonomy) ∈ [0.856, 0.911] @ table2 p6 l56 -- α 0.856, ρa 0.893, ρc 0.911; AVE 0.775; learning resources is single-item, reliability and AVE not applicable -- SPECFAIL:INSTRUMENT
    loadings(survey, jdr) ≥ 0.70 @ §5.2 p6 l18-27 fig2 -- reflective outer loadings; indicators between 0.40 and 0.70 retained because removal did not improve construct reliability -- SPECFAIL:STATISTICS
      ! loadings(survey, jdr, work2) = 0.61 @ p6 l24 fig2 p6 l51
      ! loadings(survey, jdr, org4) = 0.574 @ p6 l24 fig2 p6 l45
      ! loadings(survey, jdr, burn4) = 0.66 @ p6 l24-25 fig2 p6 l59
    validity(survey, jdr, discriminant) = met @ §5.2 p6 l72-83 -- HTMT < .90, indicator cross-loadings, Fornell–Larcker criterion all satisfied; numbers only in supplementary Tables 7-9 -- SPECFAIL:STATISTICS
    collinearity(survey, jdr) < 3 VIF @ §5.2 p6 l4-6 p6 l25-28 p6 l34-38 -- reflective indicators, lower-order constructs within each higher-order construct, and structural predictors all below the VIF cutoff of 3; supplementary Tables 10, 13, 14 -- SPECFAIL:STATISTICS
    factors(survey, jdr) = 4 factors @ §5.1 p5 l11-18 p5 l31-39 -- EFA in JASP (KMO ≥ .60, Bartlett significant, loadings ≥ .50, cross-loadings < .30, parallel analysis, scree): two demand factors, one autonomy factor, one burnout factor; Work1, Work2, Burn2, Burn4 uniqueness > .60 but retained on loadings; supplementary Tables 2-4 -- SPECFAIL:STATISTICS
    sample(survey, jdr) ≥ 119 participants @ §5.1 p5 l4-10 -- G*Power: three predictors, f²=.15, α=.05, power .95 give a minimum of 119; N=442 "far exceeds this requirement" -- SPECFAIL:STATISTICS

provide(model)
  provide(model(burnout, jdr, genai))
    model(burnout, jdr, genai, GenAI) ? @ §1 p2 l18-23 abstract p1 l17-30 -- contribution 2: "the first explanatory model of when GenAI acts as a demand amplifier versus a resource enabler", extending JD–R to AI adoption; the fit of the model is quantified above, its novelty and its extension of the theory are asserted -- SPECFAIL:NO-VERB

provide(implications)
  provide(implications(developers, genai))
    implications(developers, genai, GenAI) ? @ §1 p2 l23-27 §8.2 p10 l18-42 -- contribution 3: recommendations for workload design (KPIs that count verification cost), workforce development (continuous, equitable upskilling; curriculum AI literacy) and team workflow (declare provenance, curate outputs, segment changes, rotate reviewers); none evaluated -- SPECFAIL:NO-VERB

find(themes)
  find(themes(developers, genai))
    themes(developers, genai, workflow-shifts, GenAI) = 3 shifts @ §8.1 p9 l45-72 p10 l4-15 -- from euphoria to stress; from apprenticeship to private copy-paste; from productivity gains to hidden collaboration costs; evidenced by participant quotes [P191, P291, P202, P134, P25, P374] -- SPECFAIL:NO-NUMBER
    themes(developers, genai, beyond-jdr, GenAI) = 0 themes @ §7 p9 l52-56 -- the open-ended responses "revealed no additional themes beyond those covered by our survey items"; a coding result, not a count of anything in an artifact -- SPECFAIL:EVIDENCE-KIND
