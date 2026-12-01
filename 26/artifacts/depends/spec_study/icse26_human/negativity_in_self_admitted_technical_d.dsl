paper: negativity_in_self_admitted_technical_d
title: Negativity in Self-Admitted Technical Debt: How Sentiment Influences Prioritization
venue: arXiv 2501.01068v1 (2 Jan 2025), journal-style manuscript; ICSE 2026 human-factors reading set
name: term satd — self-admitted technical debt: a source-code comment admitting technical debt in the code it annotates
name: term negativity — negative sentiment expressed in the SATD comment; the binary exposure of the experiment
name: term priority — operationalised as three 5-point Likert constructs per vignette: urgency, importance, effort (Table 1, Q1-Q3)
name: term perception — the respondent's answer to Q9 (agree / no-opinion / disagree that negativity is a proxy for priority); the models are stratified by it
name: term prior — the model sampled from its priors alone (prior predictive check), before seeing any response
name: baseline Neutral — the same vignette with a neutral (non-negative) comment; the odds ratios contrast the negative variant against it
name: baseline Cassee2022 — the developer survey of Cassee et al. (2022) whose perception questions Q4-Q9 are reused verbatim
name: baseline StackOverflow — the 2023 Stack Overflow developer survey (about 90,000 respondents) used to judge demographic representativeness
name: benchmark vignettes — four SATD instances of the Poor Implementation Choices category, each with a negative and a neutral comment variant (Table 2)
note: no artifact package examined; the paper points to a figshare replication package (data + analysis notebook, doi 10.6084/m9.figshare.26863435)
note: the PDF is the arXiv v1 preprint in journal-manuscript layout; page and line numbers refer to it, not to a camera-ready
note: the paper evaluates no system; there is no capitalised subject anywhere in the tree and no system: header

explain(priority)
  explain(priority(satd))
    priority(satd) increasing-in negativity @ abstract p1 l35-37 §1 p3 l34-36 §3.2 p20 l23-32 -- RQ1: negativity raises the prioritisation score for one-third to one-half of developers; the effect is conditional on the respondent's perception -- SPECFAIL:NO-SUBJECT
      note: Model 1 (p14 l6-16): one ordered-logit per construct, phi = alpha_effects[Sentiment, Perception] + alpha_manipulated[Manipulated] + alpha_experience * Experience; priors Normal(0, 0.5), cutpoints Normal(0, 2); for the contrast simulation Manipulated is fixed to false and Experience to its mean (p15 l24-29) -- SPECFAIL:STATISTICS
      note: the posteriors (Fig. 5, p18) are wide and overlap zero for every group; the authors attribute this to the small sample (p19 l6-10) -- SPECFAIL:NO-NUMBER
      fraction(satd, negativity, developers, influenced) ∈ [33, 50] % @ abstract p1 l35-37 p2 l8 §7 p27 l15-17 -- "between one-third and half"; §1 p3 l34-35 says 30% to 50% -- SPECFAIL:POPULATION
        ! fraction(satd, negativity, developers, influenced) = 57 % @ §3.2 p20 l36-37 -- findings box: "up to 57%" = 37% agree + 20% no-opinion (Fig. 7), above the abstract's upper bound
      priority(satd, negativity, perception=agree) ∈ [1.40, 1.95] odds-ratio vs Neutral @ table7 p20 l9-10 §3.2 p20 l23-26 -- odds of raising vs lowering the score when the comment turns negative, simulated from the posterior; 37% of respondents; Table 6: moderate-to-strong evidence for -- SPECFAIL:STATISTICS
        priority(satd, negativity, perception=agree, urgency) = 1.95 odds-ratio vs Neutral @ table7 p20 l10 p20 l28-29 abstract p1 l37-38 -- "twice as likely"; the largest of the three constructs; evidence ratio: strong for -- SPECFAIL:MULTI-BASELINE
        priority(satd, negativity, perception=agree, importance) = 1.50 odds-ratio vs Neutral @ table7 p20 l10 p20 l30 abstract p1 l38-39 -- evidence ratio: strong for
        priority(satd, negativity, perception=agree, effort) = 1.40 odds-ratio vs Neutral @ table7 p20 l10 p20 l30 -- abstract rounds this to "1.5 times"; evidence ratio (Table 6, p19 l15-16): moderate for -- SPECFAIL:STATISTICS
        ! priority(satd, negativity, perception=agree) ∈ [1.5, 2] odds-ratio vs Neutral @ §7 p27 l17-19 -- the conclusion restates the range as 1.5 to 2; Table 7's lower bound is 1.40 (effort) and the findings box (p20 l38) says 1.4 to 2.0
      priority(satd, negativity, perception=no-opinion) ∈ [0.98, 1.56] odds-ratio vs Neutral @ table7 p20 l11 -- 20% of respondents -- SPECFAIL:HUMAN-SUBJECT
        priority(satd, negativity, perception=no-opinion, effort) = 1.56 odds-ratio vs Neutral @ table7 p20 l11 p20 l30-32 §1 p3 l36-38 -- the group that does not self-report being influenced still raises its effort estimate; evidence ratio: moderate for
        priority(satd, negativity, perception=no-opinion, urgency) = 1.07 odds-ratio vs Neutral @ table7 p20 l11 -- evidence ratio: anecdotal for
        priority(satd, negativity, perception=no-opinion, importance) = 0.98 odds-ratio vs Neutral @ table7 p20 l11 -- evidence ratio: anecdotal against
      priority(satd, negativity, perception=disagree) ≈ 1 odds-ratio vs Neutral @ table7 p20 l12 §3.2 p19 l32-34 -- 0.95 / 1.10 / 0.94 for effort / urgency / importance; posterior means centred on zero: no effect for this group -- SPECFAIL:DIRECTION
    priority(satd, negativity, prior) ∈ [0.98, 1.02] odds-ratio vs Neutral @ table4 p15 l31-38 §2.3 p16 l31-35 -- prior predictive check: the uninformative priors favour neither direction -- SPECFAIL:STATISTICS
      note: p16 l34 says the prior odds ratios should be "close to zero"; Table 4 shows about 1.00, which is the null value of an odds ratio
    priority(satd, negativity, communicates-priority) ? @ §4 p22 l25-32 §7 p27 l25-27 -- interpretation of RQ1: developers use negativity as an additional dimension to communicate priority; evidenced by the experiment, so ? understates it -- SPECFAIL:NO-NUMBER
  explain(priority(technical-debt))
    priority(technical-debt, issue-tracker) ? @ §4 p23 l22-29 -- the authors expect the effect of negativity to carry over to technical debt described in issue trackers; not measured, and ? cannot say which way -- SPECFAIL:CONDITION-RULE

explain(perception)
  explain(perception(satd, negativity))
    perception(satd, negativity, proxy, unacceptable) = 67 % @ abstract p2 l8-9 fig7 p21 l33-35 §3.3 p22 l10-11 §7 p27 l19-22 -- Q8: 35% strongly disagree + 32% disagree that writing negative SATD to signal priority is acceptable; "two-thirds" -- SPECFAIL:NO-MEASURE
    perception(satd, negativity, proxy, agree) = 37 % @ fig7 p21 l38-40 §3.2 p20 l23-24 -- Q9: 27% agree + 10% strongly agree that they read negativity as higher priority
    perception(satd, negativity, proxy, no-opinion) = 20 % @ fig7 p21 l40 §3.2 p20 l30-32 -- Q9: neutral answers
    perception(satd, negativity, proxy) ? vs Cassee2022 @ §3.3 p21 l58-64 -- "we generally confirm the findings of Cassee et al. (2022)": fewer strongly-disagree answers on Q9, the other two statements similar -- SPECFAIL:NO-VERB
    note: the authors would nevertheless not recommend negativity as a proxy for priority (p2 l9-10, p22 l35-50): it lays claim to scarce debt-repayment capacity, is read unevenly across a team, and may demoralise -- SPECFAIL:NO-VERB

explain(practice)
  explain(practice(satd, negativity))
    practice(satd, negativity, encounter, monthly-or-more) ≈ 50 % @ fig6 p21 l15-17 §3.3 p20 l46-49 -- Q6: 38% monthly + 12% weekly and an unlabelled daily sliver; "almost half" -- SPECFAIL:LOCUS
      practice(satd, negativity, encounter, monthly-or-more) < ? vs Cassee2022 @ §3.3 p21 l52-57 -- respondents come across negative SATD less often than Cassee et al.'s; attributed to convenience sampling of industrial developers
    practice(satd, negativity, write, monthly-or-more) = 27 % @ fig6 p21 l10-12 §3.3 p21 l49-50 -- Q5: 22% monthly + 5% weekly; "almost 75% never, or rarely, write" negative SATD
    practice(satd, negativity, encounter-or-write) ∈ [25, 50] % @ §3.3 p22 l9-10 -- findings box: "between 25% to 50% of developers draft and/or encounter" negative SATD -- SPECFAIL:POPULATION

explain(respondents)
  respondents(experiment) = 59 @ abstract p1 l29 §3 p16 l49-51 §3.2 p18 l20-23 -- 75 full and partial responses; one removed for unrealistic age/experience; 59 answered every model input (Q13, experience) -- SPECFAIL:POPULATION
    respondents(experiment, employed-full-time) = 76.27 % @ table5 p17 l47-50 §3.1 p18 l13-15 -- "a large majority ... professional developers"
    respondents(experiment, student-full-time) = 13.56 % @ table5 p17 l51
    ! respondents(experiment, industrial-experienced) = 59 @ §7 p27 l15 -- the conclusion calls all 59 "experienced industrial software engineers"; the abstract (p1 l31-32) and Table 5 describe a mix of professionals and students
    respondents(experiment, age, experience) ≈ ? vs StackOverflow @ §3.1 p17 l30-42 fig4 -- "a good representation of the general developer population": age a bit older than the 2023 survey, experience similar, "no large differences" -- SPECFAIL:NO-VERB
  respondents(pilot) = 4 @ §2.2 p11 l6-10 -- four active software engineers piloted the survey; minor wording changes followed -- SPECFAIL:EVIDENCE-KIND

provide(instrument)
  instrument(vignettes, satd, poor-implementation) = 4 vignettes @ §2.2 p6 l42-46 table2 p9-10 -- two originally negative, two originally neutral; the opposite-polarity counterpart of each generated by ChatGPT 3.5 (p8 l24-41) and validated by the authors -- SPECFAIL:INSTRUMENT
    instrument(vignettes, satd, poor-implementation, counterpart, unanimous) = 3 vignettes @ §2.2 p9 l4-6 -- three of three author votes chose the same alternative for three vignettes; two of three for the fourth -- SPECFAIL:EVIDENCE-KIND
    instrument(vignettes, satd, poor-implementation, negativity) ≈ 30 % @ §2.2 p6 l36-40 -- the source category is the most common one in the Cassee et al. (2022) dataset, and about 30% of its instances express negativity
    note: each respondent sees two negative and two neutral vignettes, two original and two manipulated (Table 3, p10 l3-14); manipulation is a blocking factor and a model term
  instrument(questionnaire, satd) = 13 questions @ table1 p7 l6-56 §2.2 p6 l6-30 -- Q1-Q3 urgency/importance/effort per vignette (5-point Likert), Q4-Q9 perception reused from Cassee et al. (2022), Q10-Q13 demographics -- SPECFAIL:INSTRUMENT
