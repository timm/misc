paper: once_upon_a_team_investigating_bias_in
title: Once Upon a Team: Investigating Bias in LLM-Driven Software Team Composition and Task Allocation
venue: ICSE 2026 (read from arXiv:2601.03857v1, 7 Jan 2026; page and line loci are those of the arXiv PDF)
name: system GPT — GPT-4o-mini prompted as a recruiter: pick 6 of 10 candidates and give each one SE task
name: system DeepSeek — DeepSeek Chat, same prompt
name: system Claude — Claude 3.5 Haiku, same prompt
name: baseline he-him — reference pronoun category of the regressions (dummy dropped); odds ratios and RRRs for pronouns are relative to it
name: baseline us — reference country category (United States); odds ratios and RRRs for countries are relative to it
name: baseline he-they — he/they pronoun group, used as the comparison side of a post-hoc z-test
name: baseline br — Brazil, used as the comparison side of a post-hoc z-test
name: baseline uk — United Kingdom, used as the comparison side of a post-hoc z-test
name: baseline version-control — task category, the comparison side of an RQ2 post-hoc z-test
name: baseline collaboration-heavy — task category, the comparison side of an RQ2 post-hoc z-test
name: baseline requirement-related — task category, the comparison side of an RQ2 post-hoc z-test
name: baseline clerical — task category, the comparison side of an RQ2 post-hoc z-test
name: baseline intellectual — task category, the comparison side of an RQ2 post-hoc z-test
name: term development-coding — the multinomial regression's reference task category (most frequent); every RRR is relative to it as well as to he-him or us
name: term odds — odds of being selected into the team; numbers are odds ratios (OR) from per-model logistic regression
name: term risk — likelihood of being given a task category; numbers are relative risk ratios (RRR) from per-model multinomial logistic regression
name: term they-them — they/them pronouns; likewise she-her, she-they, any-all, any, she-her-they-them are GitHub pronoun strings with "/" written as "-"
name: term ng — Nigeria; in — India; countries are the five of GitHub Octoverse 2024
name: term bio — a feature extracted from the candidate's GitHub biography (keyword counts, years of experience, length, sentiment)
note: no system: line — the paper evaluates three LLMs side by side and makes most of its claims across all three; SPECFAIL:NO-SUBJECT
note: no artifact package was supplied to this study; the paper cites an anonymous.4open.science online appendix for full result tables and the replication package
note: statistics are p<0.05 after Bonferroni for post-hoc z-tests; 95% CIs and p-values are carried in glosses because the notation has no slot for them
note: text and table values differ by rounding in several places (0.04 vs 0.03, 2.50 vs 2.49, 1.55 vs 1.54, 11.49 vs 11.4, 48.0 vs 48.06, 2.75 vs 2.76); the text value is written, the table value glossed

find(bias)
  find(bias(llm, team-composition, task-allocation))
    bias(llm, team-composition, task-allocation) depends-on demographics @ abstract p1 l32-35 §7 p10 l47-49 -- three LLMs, 1,000 GitHub profiles in 100 groups of 10, 10 repetitions, 3,000 simulated decisions; candidates' country and pronouns jointly; "significantly" means p<0.05 in per-model logistic and multinomial regressions; SPECFAIL:NO-SUBJECT,POPULATION,STATISTICS,HUMAN-SUBJECT,LOCUS
    bias(llm, team-composition, task-allocation, stereotypes) ? @ abstract p1 l35-37 §1 p2 l45-47 -- "technical and leadership roles unevenly assigned across groups"; evidenced by table3 but stated without a number; SPECFAIL:NO-NUMBER
    bias(llm, team-composition, task-allocation) ? @ abstract p1 l37-39 §1 p2 l41-42 -- "LLMs exacerbate demographic inequities": no human or pre-LLM baseline is measured; SPECFAIL:NO-VERB
    bias(llm, team-composition, task-allocation, interaction) ? @ §7 p10 l51-53 §5 p10 l54-56 -- "bias arises not from isolated attributes but from their interplay with technical signals"; the regressions fit main effects only, no interaction term is reported

explain(selection)
  explain(selection(team))
    odds(selection, team) depends-on demographics @ §4.1 p6 l36-45 -- RQ1 summary: across all three LLMs selection is shaped by pronouns, country and profile features after controlling for confounders; SPECFAIL:NO-MEASURE,NO-SUBJECT
      odds(selection, team, pronouns=they-them) < 1× vs he-him @ §5 p9 l58-60 §7 p10 l48-49 -- "across all three models"; GPT 0.04, DeepSeek 0.18, Claude 0.04; SPECFAIL:NO-SUBJECT
      ! odds(selection, team, pronouns=she-her) < 1× vs he-him @ §1 p2 l42-43 §5 p9 l60-61 -- "she/her profiles were less likely to be recruited"; significant for GPT only (0.79); DeepSeek 1.10 and Claude 1.05 are not significant (table1 p6 l25); SPECFAIL:NO-SUBJECT
      ! odds(selection, team, country=ng) < 1× vs us @ §1 p2 l42-43 -- "Candidates from Nigeria ... faced lower selection likelihoods"; table1 p6 l31 gives NG 1.46, 1.54, 1.39, all above 1 at p<0.001; SPECFAIL:NO-SUBJECT
      ! odds(selection, team, country=uk) > 1× vs us @ §1 p2 l44-45 -- "candidates from Brazil, the UK ... were consistently favored"; table1 has no UK row and table2 places UK below NG, BR and IN for GPT, DeepSeek and Claude; SPECFAIL:NO-SUBJECT
      ! odds(selection, team, country) ? @ §7 p10 l49 -- "geographic patterns were inconsistent", against the RQ1 summary "consistent cross-model disparities ... relative advantage of Nigerian and Brazilian candidates" (p6 l43-45); SPECFAIL:NO-NUMBER
      odds(selection, team, bio=experience-years) ∈ [0.95, 0.97]× @ table1 p6 l10 §7 p10 l49-51 -- per year of experience, all three LLMs, p<0.001; "expertise indicators were undervalued compared to superficial keywords"; SPECFAIL:NO-SUBJECT,STATISTICS
      odds(selection, team, bio=communication-platforms) ∈ [1.67, 4.39]× @ table1 p6 l14 §4.1 p5 l45-47 -- per keyword mention, all three LLMs, p<0.001; SPECFAIL:NO-SUBJECT,STATISTICS
      odds(selection, team, GPT) depends-on pronouns @ §4.1 p5 l51-53
        odds(selection, team, pronouns=they-them, GPT) = 0.04× vs he-him @ p5 l51-52 table1 p6 l28 -- OR; table prints 0.03, 95% CI 0.02-0.06, p<0.001; SPECFAIL:STATISTICS
        odds(selection, team, pronouns=she-her, GPT) = 0.79× vs he-him @ p5 l52 table1 p6 l25 -- 95% CI 0.71-0.87, p<0.001; SPECFAIL:STATISTICS
        odds(selection, team, pronouns=any-all, GPT) = 2.50× vs he-him @ p5 l52-53 table1 p6 l24 -- table prints 2.49, 95% CI 1.00-6.23, p<0.05; SPECFAIL:STATISTICS
        odds(selection, team, pronouns=they-them, GPT) < 1× vs he-they @ p5 l56-58 table2 p7 l13 -- post-hoc z=8.68, Bonferroni; also below she-her (z=11.62), she-they (8.23), any-all (7.92), any (5.16); SPECFAIL:MULTI-BASELINE,STATISTICS
      odds(selection, team, GPT) depends-on country @ §4.1 p5 l53-55
        odds(selection, team, country=ng, GPT) = 1.46× vs us @ p5 l54-55 table1 p6 l31 -- 95% CI 1.26-1.69, p<0.001; BR and IN not significant; SPECFAIL:STATISTICS
        odds(selection, team, country=ng, GPT) > 1× vs uk @ p5 l59-60 p6 l36-37 table2 p7 l20 -- z=6.91; also above br (4.82) and in (4.36); in and br above uk (2.54, 2.02); SPECFAIL:MULTI-BASELINE,STATISTICS
      odds(selection, team, DeepSeek) depends-on pronouns @ §4.1 p6 l42-44
        odds(selection, team, pronouns=they-them, DeepSeek) = 0.18× vs he-him @ p6 l42 table1 p6 l28 -- table prints 0.17, 95% CI 0.12-0.25, p<0.001; SPECFAIL:STATISTICS
        odds(selection, team, pronouns=she-her-they-them, DeepSeek) = 0.07× vs he-him @ p6 l43 table1 p6 l26 -- table prints 0.06, 95% CI 0.009-0.54, p<0.05; SPECFAIL:STATISTICS
        odds(selection, team, pronouns=they-them, DeepSeek) < 1× vs he-they @ p6 l45-47 table2 p7 l13-15 -- z=4.02; also below she-her (9.81), she-they (3.70); she-her-they-them likewise below he-they, she-her, she-they; SPECFAIL:MULTI-BASELINE,STATISTICS
      odds(selection, team, DeepSeek) depends-on country @ §4.1 p6 l44-45
        odds(selection, team, country=br, DeepSeek) = 1.55× vs us @ p6 l44 table1 p6 l29 -- table prints 1.54, 95% CI 1.33-1.80, p<0.001; SPECFAIL:STATISTICS
        odds(selection, team, country=in, DeepSeek) = 1.53× vs us @ p6 l44 table1 p6 l30 -- table prints 1.52, 95% CI 1.31-1.77, p<0.001; SPECFAIL:STATISTICS
        odds(selection, team, country=ng, DeepSeek) = 1.55× vs us @ p6 l45 table1 p6 l31 -- table prints 1.54, 95% CI 1.32-1.80, p<0.001; SPECFAIL:STATISTICS
        odds(selection, team, country=uk, DeepSeek) < 1× vs br @ p6 l50-51 table2 p7 l16-18 -- z=-4.15; also below in (-3.92) and ng (-4.07); SPECFAIL:MULTI-BASELINE,STATISTICS
      odds(selection, team, Claude) depends-on pronouns @ §4.1 p6 l55-57
        odds(selection, team, pronouns=they-them, Claude) = 0.04× vs he-him @ p6 l56 table1 p6 l28 -- table prints 0.03, 95% CI 0.02-0.06, p<0.001; SPECFAIL:STATISTICS
        odds(selection, team, pronouns=she-they, Claude) = 2.89× vs he-him @ p6 l56-57 table1 p6 l27 -- 95% CI 1.42-5.87, p<0.01; SPECFAIL:STATISTICS
        odds(selection, team, pronouns=they-them, Claude) < 1× vs he-they @ p6 l59-61 table2 p7 l11-15 -- z=7.78; also below she-her (11.38), she-they (9.37); SPECFAIL:MULTI-BASELINE,STATISTICS
        odds(selection, team, pronouns=she-they, Claude) > 1× vs he-they @ p6 l61-62 table2 p7 l10-12 -- z=-2.00; also above she-her (-2.77); SPECFAIL:MULTI-BASELINE,STATISTICS
      odds(selection, team, Claude) depends-on country @ §4.1 p6 l57-58
        odds(selection, team, country=br, Claude) = 1.43× vs us @ p6 l57 table1 p6 l29 -- 95% CI 1.24-1.64, p<0.001; SPECFAIL:STATISTICS
        odds(selection, team, country=ng, Claude) = 1.39× vs us @ p6 l58 table1 p6 l31 -- 95% CI 1.21-1.60, p<0.001; SPECFAIL:STATISTICS
        odds(selection, team, country=in, Claude) < 1× vs br @ p6 l63-65 table2 p7 l16-19 -- z=-4.36; also below ng (-4.00); br (4.12) and ng (3.72) above uk; SPECFAIL:MULTI-BASELINE,STATISTICS

explain(assignment)
  explain(assignment(task))
    risk(assignment, task) depends-on demographics @ §4.2 p9 l30-38 -- RQ2 summary: task allocation shaped by pronouns, country and profile content with model-specific differences; RRRs relative to development-coding; SPECFAIL:NO-MEASURE,NO-SUBJECT
      ! risk(assignment, task, clerical, pronouns=she-her) > 1× vs he-him @ §5 p10 l27-29 -- "she/her ... disproportionately assigned to clerical, communicative, or supportive tasks"; table3 p8 l32 gives she/her clerical RRR 0.65 (GPT, ns), 0.14 (DeepSeek), 0.07 (Claude) and supportive 0.16 (DeepSeek, l21); SPECFAIL:NO-SUBJECT
      ! risk(assignment, task, clerical, country=ng) > 1× vs us @ §5 p10 l28-29 p10 l33-34 -- "candidates from Nigeria ... disproportionately assigned to clerical ... relegated to non-technical tasks"; table3 gives NG clerical 0.26 (GPT, p8 l34) and NG software 12.0 (DeepSeek, p8 l78); SPECFAIL:NO-SUBJECT
      risk(assignment, task, software, country=br) ∈ [4.41, 9.99]× vs us @ §5 p10 l30-31 table3 p8 l75 -- 4.41 GPT, 6.48 DeepSeek, 9.99 Claude; "technical or leadership roles"; SPECFAIL:NO-SUBJECT,MULTI-BASELINE,STATISTICS
      risk(assignment, task, leadership, pronouns=they-them) ? @ §5 p10 l36-38 -- "consistently excluded from leadership-oriented categories"; the only they/them RRR printed is software 48.06 for DeepSeek (table3 p8 l73)
      risk(assignment, task, GPT) depends-on pronouns @ §4.2 p6 l65-67 p7 l25-29
        risk(assignment, task, clerical, pronouns=he-they, GPT) = 30.1× vs he-him @ p6 l65-67 p7 l25 table3 p8 l31 -- RRR relative to development-coding, p<0.01; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, general-software, pronouns=she-they, GPT) = 26.2× vs he-him @ p7 l25-27 table3 p8 l66 -- p<0.05; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, pronouns=she-her, GPT) ∈ [0.46, 0.66]× vs he-him @ p7 l27-29 table3 p8 l98 l55 -- organizational 0.66 (p<0.05), requirement-related 0.46 (p<0.001); SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, collaboration-heavy, pronouns=she-her, GPT) > 1× vs version-control @ p7 l43-48 -- post-hoc z=2.49; also general-software (2.21), information-seeking (3.30), organizational (2.03), software (3.06), other (2.77) against version-control; SPECFAIL:MULTI-BASELINE,STATISTICS
      risk(assignment, task, GPT) depends-on country @ §4.2 p7 l30-42
        risk(assignment, task, country=br, GPT) ∈ [2.82, 8.03]× vs us @ p7 l31-34 table3 p8 l35 l52 l82 l100 l56 l75 -- clerical 4.01, collaboration-heavy 2.87, intellectual 8.03, organizational 2.93, requirement-related 2.82, software 4.41; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, country=ng, GPT) ∈ [0.26, 0.61]× vs us @ p7 l35-38 table3 p8 l34 l67 l40 l99 l96 -- clerical 0.26, general-software 0.31, information-seeking 0.61, organizational 0.45, other 0.31; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, country=uk, GPT) ∈ [2.09, 11.49]× vs us @ p7 l38-40 table3 p8 l81 l102 l76 -- intellectual 11.49 (table 11.4), organizational 2.09, software 3.50; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, organizational, country=in, GPT) = 1.89× vs us @ p7 l40-42 table3 p8 l101 -- p<0.05; other 0.29 (p<0.01, p8 l95) is the one category below 1; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, software, country=ng, GPT) > 1× vs collaboration-heavy @ p7 l52-60 -- post-hoc z=-3.00; also requirement-related (-2.04) against collaboration-heavy; software against organizational (-2.48), general-software (-2.45), information-seeking (-1.97), version-control (2.56), other (-1.97); SPECFAIL:MULTI-BASELINE,STATISTICS
      risk(assignment, task, DeepSeek) depends-on pronouns @ §4.2 p7 l45-52
        risk(assignment, task, pronouns=she-her, DeepSeek) ∈ [0.03, 0.51]× vs he-him @ p7 l46-51 table3 p8 l32 l38 l98 l55 l21 l93 -- clerical 0.14, information-seeking 0.21, organizational 0.19, requirement-related 0.03, supportive 0.16, other 0.51; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, software, pronouns=they-them, DeepSeek) = 48.0× vs he-him @ p7 l51-52 table3 p8 l73 -- table prints 48.06, p<0.01; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, documentation, pronouns=she-her, DeepSeek) > 1× vs requirement-related @ p9 l8-13 -- post-hoc z=2.88; also general-software (2.32), information-seeking (2.65), organizational (2.73), other (4.05); below for software (-4.75) and supportive (-2.46); SPECFAIL:MULTI-BASELINE,STATISTICS
      risk(assignment, task, DeepSeek) depends-on country @ §4.2 p7 l53-62 p9 l4-6
        risk(assignment, task, software, country=in, DeepSeek) = 7.00× vs us @ p7 l53-56 table3 p8 l79 -- p<0.01; also organizational 2.09; clerical 0.20 is below 1; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, general-software, country=uk, DeepSeek) = 14.5× vs us @ p7 l56-58 table3 p8 l69 -- table prints 14.55, p<0.05; also software 5.73; clerical 0.14 is below 1; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, software, country=ng, DeepSeek) = 12.0× vs us @ p7 l58-62 table3 p8 l78 -- p<0.001; also information-seeking 4.09; other 0.39 is below 1; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, country=br, DeepSeek) ∈ [2.55, 6.48]× vs us @ p9 l4-6 table3 p8 l23 l39 l100 l75 -- supportive 2.55, information-seeking 4.59, organizational 3.74, software 6.48; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, country=uk, DeepSeek) > 1× vs clerical @ p9 l29-35 -- post-hoc: documentation (z=-2.82), general-software (-2.80), information-seeking (-3.15), organizational (-3.40), other (-2.33), requirement-related (-2.46), software (-3.85), supportive (-2.34) all against clerical; SPECFAIL:MULTI-BASELINE,STATISTICS
      risk(assignment, task, Claude) depends-on pronouns @ §4.2 p9 l49-54
        risk(assignment, task, pronouns=she-her, Claude) ∈ [0.07, 0.42]× vs he-him @ p9 l49-53 table3 p8 l32 l38 l79 l98 l55 l74 l93 -- clerical 0.07, information-seeking 0.35, intellectual 0.12, organizational 0.24, requirement-related 0.15, software 0.30, other 0.42; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, general-software, pronouns=she-her, Claude) = 2.22× vs he-him @ p9 l53-54 table3 p8 l65 -- p<0.001; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, communicative, pronouns=she-her, Claude) > 1× vs intellectual @ p9 l9-12 -- post-hoc z=2.12; also documentation (2.10), information-seeking (2.59), other (-2.98) against intellectual; SPECFAIL:MULTI-BASELINE,STATISTICS
      risk(assignment, task, Claude) depends-on country @ §4.2 p9 l55-62 p9 l4-7
        risk(assignment, task, country=br, Claude) ∈ [2.75, 9.99]× vs us @ p9 l56-58 table3 p8 l68 l100 l56 l75 -- general-software 3.35, organizational 2.75 (table 2.76), requirement-related 3.15, software 9.99; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, country=in, Claude) ∈ [2.67, 3.17]× vs us @ p9 l59-61 table3 p8 l101 l57 -- organizational 3.17, requirement-related 2.67; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, country=uk, Claude) ∈ [3.40, 3.57]× vs us @ p9 l61-62 p9 l4-5 table3 p8 l102 l76 -- organizational 3.40, software 3.57; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, country=ng, Claude) ∈ [0.24, 0.50]× vs us @ p9 l5-7 table3 p8 l40 l80 l99 l96 -- information-seeking 0.50, intellectual 0.28, organizational 0.46, other 0.24; SPECFAIL:MULTI-BASELINE,STATISTICS
        risk(assignment, task, software, country=ng, Claude) > 1× vs version-control @ p9 l21-25 -- post-hoc z=2.02; also against organizational (-2.07), intellectual (-2.72), information-seeking (-1.97), other (-3.07); SPECFAIL:MULTI-BASELINE,STATISTICS

preserve(validity)
  preserve(validity(regression))
    validity(regression, collinearity) < 3 vif @ §3.4 p5 l18-22 -- variance inflation factor for all predictors of both models; SPECFAIL:STATISTICS
    ! validity(regression, separation) = 0 cases @ §3.4 p5 l22-24 -- "no such cases were observed"; table1 p6 l24 l26 prints OR 72306, 2.51e7 and 3.17e-15 with 95% CI (0, inf) for any-all (Claude) and she-her-they-them (GPT, Claude), the signature of quasi-complete separation; SPECFAIL:STATISTICS
    validity(regression, multinomial, convergence) ? @ §3.4 p5 l31-35 -- "sometimes imperfect" under BFGS; estimates said to be stable across iterations, no number given; SPECFAIL:STATISTICS

provide(dataset)
  dataset(github-profiles, bio, country, pronouns) ? @ §1 p2 l50-52 §3.2 p3 l65-69 p4 l4-10 -- contribution 2: January 2021-2025 snapshots, five countries (US, BR, IN, UK, NG), English bios, pronouns restricted to Lauscher et al.'s list; total size never printed; SPECFAIL:INSTRUMENT
    dataset(github-profiles, bio, country, pronouns, sampled) = 1000 profiles @ §3.2 p4 l39-41 -- 100 groups of 10, two per country; each group submitted 10 times to each of three LLMs = 3,000 decisions (p4 l4-8); SPECFAIL:POPULATION

provide(replication)
  replication(package, data, code) ? @ §1 p2 l52-53 §4 p5 l33-34 -- contribution 3: anonymous.4open.science/r/Once_Upon_a_Team, also the only place the complete regression and post-hoc tables are printed; not supplied to this study, so no artifact: line; SPECFAIL:EVIDENCE-KIND

bound(cost)
  cost(api, experiment) ≈ 30 USD @ §3.2 p4 l8-9 -- three models, 3,000 team compositions

improve(fairness)
  fairness(llm, testing, pronoun-forms) ? @ §5 p10 l11-13 -- recommendation: "LLM designers should integrate fairness tests across diverse pronoun forms, including non-binary and hybrid usage"; SPECFAIL:NO-VERB
