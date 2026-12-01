paper: mapping_the_trust_terrain_llms_in_so
title: Mapping the Trust Terrain: LLMs in Software Engineering — Insights and Perspectives
venue: ICSE 2026 (AI for SE, as catalogued); the PDF read is the arXiv journal-manuscript layout, 38 pages
paper-version: arXiv 2503.13793v2 (4 Oct 2025); page and line numbers are those of pdftotext -layout per page of that PDF
name: term llm4se — LLMs for software engineering, the paper's scope
name: term codegen — code generation, one of the three SE tasks the survey asks about
name: term testgen — test case generation
name: term repair — program repair
name: term model — the survey's model-attribute antecedents: accuracy, robustness, ethicality, interpretability, controllability (§6.2)
name: term hci — the survey's human-model interaction antecedents: source reputation, workflow integration, endorsement, community engagement (§6.2)
name: term community — the three community-associated antecedents: community engagement, endorsement, source reputation
name: term llm-experience — a respondent's years of experience using LLMs for SE (Fig. 4 heat map: under 1 year, 1-2, 3-5)
name: term se-experience — a respondent's years of SE experience (Fig. 5 heat map: novice, intermediate, expert)
name: term novice — respondents with less than a year of LLM experience (Fig. 4)
name: term experienced — respondents with the most LLM experience in Fig. 4; the paper gives no cut-off
name: term lee-see — Lee & See 2004: trust as "an attitude that an agent will achieve an individual's goal in a situation characterized by uncertainty and vulnerability" [59]
name: term madsen-gregor — Madsen & Gregor 2000: confidence and willingness to act on an AI decision aid [76]
name: instrument Survey — Qualtrics questionnaire, four sections: LLM-familiarity filter; per-task blocks (testgen, codegen, repair, random order) on definitions, antecedents and metrics; general perception; demographics (§4.2.1 p9 l33-44)
name: instrument Match — the MATCH model [64] (model trustworthiness attributes, trust affordance, trust processing) used as the frame for the RQ2 and RQ3 taxonomies (§4.1.6 p8 l35-40)
pop: Corpus — the 18 SE-focused articles of the systematic review: 12 survivors of the PRISMA screening plus 6 from backward snowballing, Jan 2002 to Nov 2024 n=18
pop: Broader — the 70 trust articles from HCI, DL and automation re-selected from the SLR's exclusions for the complementary analysis n=70
pop: Practitioners — the 25 valid survey respondents (96 contacted, 48 answered, 23 discarded) recruited through the authors' academic and industrial networks and forwarding n=25 sampling=purposive
family: trust — definition, antecedents, metrics, corpus, review, taxonomy
family: definition — share, count, themes, trust, distrust, definition, gap, perspectives
family: antecedents — share, count, selection, top, runner-up, antecedents, trust, distrust
family: runner-up — selection
family: metrics — share, count, preference, mentions, metrics, scrutiny, credibility, acceptance, trust, index, calibration
family: corpus — count, share, kappa
family: review — count
family: taxonomy — antecedents
note: no artifact package was provided; the paper cites an anonymous online appendix [6] with the search script, extraction data, taxonomy and survey responses (contribution 4, p3 l44-45), not inspected here
note: several survey percentages imply denominators other than 25: 52.9% and 94% and 58.8% are 9, 16 and 10 of 17 (codegen block), 54.5% and 72.7% are 6 and 8 of 11 (repair block), 26.32% is 5 of 19, 38% and 23.8% are 8 and 5 of 21, and 80.6%, 16.6%, 2.8% are 29, 6, 1 of 36; per-task blocks were answered only by respondents with experience in that task and the block sizes are not stated
note: Figs. 3, 4 and 5 are bar charts and heat maps; only the numbers quoted in the text (94%, 100%, 58.8%, 75%, 72.7%, 0%, 6%, 56%) are used, every other cell is figure-only

novel(review)
  count(reviews, trust, llm4se, prior) = 0 reviews @ §1 p2 l33-35 p3 l29-30 -- "to the best of our knowledge, no comprehensive review has yet been conducted"; "the first study to systematically examine trust in LLM4SE through a literature review and a practitioner survey"; earlier AI-context reviews [4, 41, 73] lack SE focus (p2 l37-39) -- SPECFAIL:OTHER novel's "vs what came before" has no slot: the goal takes no vs and the prior work is three cited reviews, not named systems

characterize(corpus) -- what was reviewed and who was surveyed
  count(articles, reviewed) = 88 articles @ abstract p1 l20-21
    count(articles, reviewed, pop=Corpus) = 18 articles @ abstract p1 l20-21 §4.1.5 p8 l25-26 fig2 p6 l50
    count(articles, reviewed, pop=Broader) = 70 articles @ abstract p1 l21 §4.3.1 p11 l50-51 -- re-assessed from the studies the SLR excluded; inclusion: conceptual definitions, mechanisms of trust formation, measurement methods, influencing factors
  count(articles, screened, stage=identified, pop=Corpus) = 4472 records @ fig2 p6 l20 §4.1.1 p7 l18-20 -- ACM 2000, IEEE 1000, Google Scholar 460, Springer 1000, DBLP 12; five databases; one search string (p7 l6-11) chosen from seven tried (§8 p30 l29-40)
  count(articles, screened, stage=deduplicated, pop=Corpus) = 4240 records @ fig2 p6 l25 §4.1.1 p7 l23-24 -- 232 duplicates removed
  count(articles, screened, stage=title, pop=Corpus) = 3186 records @ fig2 p6 l30 §4.1.2 p7 l34-35
  count(articles, screened, stage=abstract, pop=Corpus) = 23 records @ fig2 p6 l37 §4.1.2 p7 l44 -- 3163 excluded by two authors reading abstracts
    because: novelty(research, trust, llm4se) = high @ §4.1.2 p7 l45-47 → count(articles, intersecting, trust, llm, se) = low → count(articles, screened, stage=abstract) = 23
  count(articles, screened, stage=fulltext, pop=Corpus) = 12 records @ fig2 p6 l43 §4.1.3 p7 l48-49 -- 11 excluded: 3 reviews or meta-analyses, 2 not LLM-focused, 4 not SE-focused, 2 not trust-focused (fig2 p6 l36-43)
  count(articles, screened, stage=snowballing, pop=Corpus) = 6 records @ fig2 p6 l49 §4.1.4 p8 l14-15 -- backward snowballing through the same title and abstract filters
  kappa(extraction, pop=Corpus) = 0.824 @ §4.1.6 p8 l32-34 -- two authors extracted independently (authors, year, RQs, method, population, definition, consequences, importance, antecedents, metric), third author settled discrepancies
    coded: raters=2 n=18 agreement=0.824 Cohen's kappa on the data-extraction sheet; the Broader corpus was coded by two authors with discrepancies resolved by a third, no statistic (§4.3.2 p12 l19-20)
  count(participants, survey) = 25 participants @ abstract p1 l21-22 §4.2.4 p10 l18-22 §4.2.5 p10 l23-24 -- students 40%, researchers 20%, engineers 16%, professors 12%, the rest freelancers, managers and other titles; IRB-approved, voluntary, no incentive
    count(participants, survey, contacted) = 96 participants @ §4.2.4 p10 l18-19
    count(participants, survey, responded) = 48 participants @ §4.2.4 p10 l20
    count(participants, survey, discarded) = 23 participants @ §4.2.4 p10 l20-21 -- incomplete or poor-quality responses
    count(participants, survey, pilot) = 7 participants @ §4.2.6 p10 l36-37 -- two pilots of 5 and 2, not invited to the main survey; leading questions removed and the antecedent list revised
    count(participants, survey, antecedents-offered) = 9 antecedents @ §4.2.3 p10 l12-17 -- the nine most popular antecedents from SE, HCI and ML literature, categorised by two authors; respondents could add their own
    share(participants, survey, se-experience=over5y) = 44% @ §4.2.5 p10 l26-29 -- 3-5 years 24%, 1-2 years 28%, under a year 4% (one respondent)
    share(participants, survey, education=graduate) = 60% @ §4.2.5 p10 l29-30 -- bachelor's 36%, high school 4%
    share(participants, survey, llm-experience=1-2y) = 36% @ §4.2.5 p10 l30-32 -- under a year 36%, 3-5 years 16%; 12% unaccounted for
      because: adoption(llm, se) = early @ §4.2.5 p10 l33-34 → share(participants, survey, llm-experience=1-2y) = 36%
    ! share(participants, survey, usage=weekly) = 99.8% @ §5.2 p14 l4-5 -- "99.8% of participants using them at least weekly"; not a possible share of 25 respondents (24/25 = 96%, 25/25 = 100%)

characterize(trust) -- "trust remains a loosely defined and inconsistently measured construct" (p3 l21-23); definitions borrowed without adaptation, antecedents inconsistently considered, no standardised multidimensional metric
  characterize(definition) -- RQ1: how trust, distrust and trustworthiness are defined in LLM4SE (§3 p5 l..., CH1)
    share(defines, trust, pop=Corpus) = 5/18 @ §5.1 p12 l33-35 §5 p16 l33-35 -- 27.8%; "all definitions borrowed from established concepts rather than introducing new ones" [14, 20, 107, 110, 111]
      count(defines, trust, definition=lee-see, pop=Corpus) = 4/5 @ §5.1 p12 l36-38 -- [14, 20, 107, 111]
      count(defines, trust, definition=madsen-gregor, pop=Corpus) = 1/5 @ §5.1 p12 l39-41 -- [110]
      count(defines, trust, security, pop=Corpus) = 0/18 @ §5.4 p15 l34-35 -- "none of the reviewed SLR papers explicitly incorporated security into trust definitions"
    share(distinguishes, trust, trustworthiness, pop=Corpus) ? @ §5.3 p14 l25-26 -- "the SE literature rarely distinguishes between trust and trustworthiness, leading to conceptual ambiguity"; no count given -- SPECFAIL:NO-NUMBER
    share(defines, trustworthiness, pop=Corpus) ? @ §5.4 p15 l16-17 -- "trustworthiness in SE is rarely explicitly defined"; no count given -- SPECFAIL:NO-NUMBER
    share(addresses, distrust, pop=Corpus) ? @ §5.3 p14 l26-27 §5.5 p16 l13-15 -- "distrust is often overlooked, despite being a critical component of trust dynamics"; no count given -- SPECFAIL:NO-NUMBER
    perspectives(trust, ai, pop=Broader) ∈ {attitude, property} @ §5.3 p14 l12-14 -- two dominant perspectives: trust as a subjective human attitude (HCI) and trustworthiness as an intrinsic system property (DL)
    themes(definition, trust, pop=Practitioners) ∈ {functional-correctness, understandability, security, usability, reliability} @ §5.2 p13 l15-49 §5 p16 l35-37 -- inductive coding of open-ended definitions of trust for codegen, testgen and repair
      coded: raters=1 n=25 one author coded iteratively; the other authors verified and refined the final coding; no agreement statistic
      assume: themes(definition, trust) independent-of coder
      share(definition, trust, theme=functional-correctness, pop=Practitioners) > ? vs theme=understandability, theme=security, theme=usability, theme=reliability @ §5.2 p13 l19-20 -- "the most frequently mentioned theme across all downstream tasks"
        share(definition, trust, theme=functional-correctness, task=testgen, pop=Practitioners) = 75% @ §5.2 p13 l24-26
      share(definition, trust, theme=understandability, task=codegen, pop=Practitioners) = 26.32% @ §5.2 p13 l27-30 -- 5 of 19 code-generation responses; "especially emphasized for code generation"
      share(definition, trust, theme=security, task=testgen, pop=Practitioners) = 0% @ §5.2 p13 l38-39 -- "no participants mentioned security and system integrity ... when defining trust in LLMs for test case generation"
      share(definition, trust, theme=reliability, pop=Practitioners) < ? vs theme=functional-correctness, theme=understandability, theme=security, theme=usability @ §5.2 p13 l46-48 -- "the least used theme in all the definitions"
      themes(definition, trust, theme=usability, pop=Practitioners) = shown @ §5.2 p13 l40-45 -- "I can use the LLMS code directly in my study or work occasion", from a novice in SE and LLMs; read as a need to educate practitioners toward calibrated trust
      themes(definition, trust, theme=security, pop=Practitioners) > ? vs pop=Corpus @ §6.4 p24 l8-13 §5.4 p15 l34-37 -- security "paramount" for practitioners defining trust, "largely overlooked in traditional SLR definitions"
    gap(definition, trust, literature, practice) = shown @ §5.4 p14 l30-32 §5 p16 l35-38 abstract p1 l22-23 -- the literature defines trust abstractly as an attitude toward uncertainty and risk; practitioners define it by functional correctness, security, understandability and usability
      because: share(defines, trust, pop=Corpus) = 5/18 @ p12 l33-35 → source(definition, trust) = social-science @ p12 l42-43 p3 l23-24 → adaptation(definition, se) = absent → gap(definition, trust, literature, practice) = shown
    trust(llm, pop=Practitioners) depends-on task @ §5.4 p15 l20-22 §5 p16 l40-42 §9 p31 l22-23 -- "trust in LLM4SE is highly task-dependent"; higher for test case generation than for code generation and program repair
      because: risk(task, perceived) depends-on task @ §5.4 p15 l22-23 → trust(llm) depends-on task
      assume: count(respondents, per-task) independent-of task
      trust(llm, pop=Practitioners) ∈ [52.9, 75] % @ §5.2 p14 l5-6 -- "only a moderate proportion trust the models"
        trust(llm, task=testgen, pop=Practitioners) = 75% @ §5.2 p14 l5-6 §5.4 p15 l20-21
        trust(llm, task=codegen, pop=Practitioners) = 52.9% @ §5.2 p14 l5-6 §5.4 p15 l21-22 -- 9 of 17
        trust(llm, task=repair, pop=Practitioners) = 54.5% @ §5.2 p14 l6 §5.4 p15 l22 -- 6 of 11
    trust(llm, pop=Practitioners) increasing-in consistent-correctness @ §5.4 p15 l26-28 -- "practitioners often equate trust with reliability"; trust "builds over time through consistent correctness of outputs, rather than as an abstract attitude"
    distrust(llm, pop=Practitioners) increasing-in inaccuracies @ §5.4 p15 l4-6 -- "professionals actively distrust LLMs when they exhibit frequent inaccuracies or security vulnerabilities, particularly in safety-critical SE tasks"
    share(believes, conceptualization, essential, pop=Practitioners) = 84% @ §5.2 p14 l6-7 -- conceptualising trust in LLM4SE is essential
    share(confuses, trust, trustworthiness, pop=Practitioners) = 60% @ §5.2 p14 l7-8 §5.5 p16 l23-25 §5 p16 l38-40 -- "struggle to differentiate between trust and trustworthiness or fail to recognize the distinction"
  characterize(antecedents) -- RQ2: factors that lead to trust in LLM4SE (CH2)
    share(focus=model-specific, pop=Corpus) = 11/18 @ §6.1 p17 l36-37 -- 61%: antecedents inherent to the model, studied at design time
    share(focus=interaction, pop=Corpus) = 4/18 @ §6.1 p17 l37-39 -- 22%: interface attributes that deliver model trustworthiness to stakeholders
    share(focus=both, pop=Corpus) = 3/18 @ §6.1 p17 l39 -- 17%
    count(ranks, antecedents, pop=Corpus) = 0 articles @ §6.4 p23 l4-8 -- "there has been no systematic investigation of their relative importance to trust"
    selection(antecedent=accuracy, pop=Practitioners) ∈ [94, 100] % @ §6.2 p20 l18-19 §6 p25 l7-9 fig3 p20 l14 -- "the most selected trust antecedent in all tasks"; respondents picked one or more of nine antecedents per task
      selection(antecedent=accuracy, task=codegen, pop=Practitioners) = 94% @ §6.2 p20 l19 -- 16 of 17
      selection(antecedent=accuracy, task=testgen, pop=Practitioners) = 100% @ §6.2 p20 l19
      selection(antecedent=accuracy, task=repair, pop=Practitioners) = 100% @ §6.2 p20 l19
      selection(antecedent=accuracy, pop=Practitioners) > ? vs antecedent=robustness, antecedent=controllability, antecedent=interpretability, antecedent=ethicality, antecedent=source-reputation, antecedent=workflow-integration, antecedent=endorsement, antecedent=community-engagement @ §6.2 p20 l18-19 -- first in all three tasks (Fig. 3)
      unless: expression(uncertainty, model) = absent @ §6.4 p22 l48-50 §6.3 p22 l8-12 → trust(llm) = misplaced
    top(antecedent, pop=Practitioners) = accuracy @ §6.2 p20 l18-19
      top(antecedent, pop=Practitioners) independent-of task @ §6.2 p20 l18-19 -- accuracy first for codegen, testgen and repair
      top(antecedent, pop=Practitioners) independent-of llm-experience @ §6.2 p20 l30-31 fig4 p21 l6 -- "accuracy and robustness are highly valued across all experience levels"
    selection(antecedent, class=model, pop=Practitioners) > ? vs class=hci @ §6.2 p20 l17-18 -- "model trustworthiness attributes are valued more than human-model interaction attributes"
      selection(antecedent, class=model, pop=Practitioners) independent-of task @ §6.2 p20 l18 -- "regardless of SE tasks"
    runner-up(antecedent, pop=Practitioners) depends-on task @ §6.2 p20 l19-22 -- "preferences for the second most important antecedents vary by task"
      runner-up(antecedent, task=codegen, pop=Practitioners) = {controllability, robustness} @ §6.2 p20 l20-21 -- "equally valued"
        selection(antecedent=controllability, task=codegen, pop=Practitioners) = 58.8% @ §6.2 p20 l20-21 -- 10 of 17 -- SPECFAIL:CONDITION-RULE the parent's bare argument antecedent is not satisfied by the child's antecedent=controllability
        selection(antecedent=robustness, task=codegen, pop=Practitioners) = 58.8% @ §6.2 p20 l21 -- SPECFAIL:CONDITION-RULE
      runner-up(antecedent, task=testgen, pop=Practitioners) = controllability @ §6.2 p20 l21-22
        selection(antecedent=controllability, task=testgen, pop=Practitioners) = 75% @ §6.2 p20 l21 -- SPECFAIL:CONDITION-RULE
      runner-up(antecedent, task=repair, pop=Practitioners) = interpretability @ §6.2 p20 l22
        selection(antecedent=interpretability, task=repair, pop=Practitioners) = 72.7% @ §6.2 p20 l22 -- 8 of 11 -- SPECFAIL:CONDITION-RULE
    count(added, antecedent=skill-degradation, task=repair, pop=Practitioners) = 1 respondent @ §6.2 p20 l23-26 §6 p25 l13-15 -- concern that programming skills degrade with heavy reliance; read as a demand for benevolence (long-term goal alignment, §6.1.1 p18 l4-12)
    selection(antecedent, class=community, pop=Practitioners) increasing-in llm-experience @ §6.2 p20 l31-32 p21 l9-10 fig4 p21 l6 -- community engagement, endorsement and source reputation "gain attention with increased experience, though still less than model-related attributes"
      selection(antecedent, class=community, llm-experience=novice, pop=Practitioners) = 0% @ §6.2 p20 l31-32 -- community engagement 0%, endorsement 0%, source reputation 0% for users with less than a year of LLM experience
      selection(antecedent, class=community, pop=Practitioners) < ? vs class=model @ §6.2 p21 l9-10 §6 p25 l15-17 -- at every experience level; "users are more dependent on direct model interaction than on external validation"
      selection(antecedent, class=community, pop=Practitioners) independent-of se-experience @ §6.2 p21 l23-25 fig5 p21 l21 -- "no significant relationship between higher levels of knowledge in SE and their selection of community-related factors"; no test reported
    selection(antecedent=controllability, pop=Practitioners) decreasing-in llm-experience @ §6.2 p21 l11-12 §6 p25 l9-11 -- "experienced users place less emphasis on the model's controllability (6%) and ethical compliance"; novices "focus more on controllability and ethicality"
      selection(antecedent=controllability, llm-experience=experienced, pop=Practitioners) = 6% @ §6.2 p21 l11-12
      because: familiarity(tool) increasing-in llm-experience @ §6.2 p21 l12-14 → trust(llm) increasing-in llm-experience → concern(usage, benevolence) decreasing-in llm-experience → selection(antecedent=controllability) decreasing-in llm-experience
      assume: trust(llm) = calibrated
      note: the paper hedges the mechanism ("this could imply"); Fig. 4 percentages are weighted averages of the three task blocks (p20 l28-29)
    selection(antecedent=ethicality, pop=Practitioners) decreasing-in llm-experience @ §6.2 p21 l11-12 §6.4 p23 l30-31 -- no number in the text; Fig. 4 only
    selection(antecedent=interpretability, pop=Practitioners) increasing-in llm-experience @ §6.2 p21 l14-15 §6 p25 l9-10 §6.4 p23 l6-8
      selection(antecedent=interpretability, llm-experience=experienced, pop=Practitioners) = 56% @ §6.2 p21 l14-15
    selection(antecedent=workflow-integration, pop=Practitioners) increasing-in llm-experience @ §6.2 p21 l15-16 §6 p25 l9-10 -- "prefer models that integrate seamlessly into their established procedure"; Fig. 4 only
    selection(antecedent=robustness, se-experience=intermediate, pop=Practitioners) < ? vs se-experience=novice, se-experience=expert @ §6.2 p21 l25-27 fig5 p21 l21 -- "intermediates pay significantly less emphasis on robustness compared to novices and experts"; no test, no number in the text
    trust(llm, pop=Broader) increasing-in transparency @ §6.3 p22 l25-27 §6.4 p23 l6-11 §6 p25 l11-13 -- "users develop greater trust when they perceive AI as competent, benevolent, and transparent" [12, 32, 43, 116]; uncertainty expressions improve trust [50]
      unless: opacity(llm, black-box) = high @ §6.3 p22 l27-28 §6.4 p23 l8-9 → transparency(llm) = hindered
    trust(llm, pop=Corpus) increasing-in community-signals @ §6.1.2 p19 l36-47 §6 p25 l15-17 -- socialisation: positive examples, shared strategies and troubleshooting tips from user communities build trust [20]
      unless: feedback(community) = misleading @ §6.1.2 p19 l48-51 → trust(llm) = misplaced
    distrust(llm, community) increasing-in dependence @ §6.4 p23 l42-46 -- argued in the discussion, not measured: over-dependence erodes critical thinking and foundational competencies, which "can foster resistance and distrust within the software engineering community"
      because: dependence(llm, developer) = high @ p23 l43-44 → competence(developer, foundational) decreasing-in dependence @ p23 l44 → distrust(llm, community) increasing-in dependence
  characterize(metrics) -- RQ3: how trust in LLMs is measured in SE (CH3)
    acceptance(suggestion, multiline, pop=Corpus) increasing-in change-size @ §7.1 p25 l32-35 -- reported from Brown et al. [15]: developers were less likely to accept multiline suggestions for smaller code changes; no number in this paper -- SPECFAIL:EVIDENCE-KIND
      because: clarity(intent, developer) decreasing-in change-size @ §7.1 p25 l35-37 → need(assistance, perceived) increasing-in change-size → acceptance(suggestion, multiline) increasing-in change-size
    acceptance(suggestion, file=test, pop=Corpus) < ? vs file=non-test @ §7.1 p25 l37-38 -- from [15]: "significantly less likely to accept suggestions when editing test files" -- SPECFAIL:EVIDENCE-KIND
      because: goals(test-code) = specific @ §7.1 p25 l38-40 → alignment(suggestion, local-practice) = low → acceptance(suggestion, file=test) < ?
    trust(suggestion, language, pop=Corpus) increasing-in recent-experience @ §7.1 p25 l42-43 -- from [15]: developers with recent experience in the generated language trust suggestions in it more -- SPECFAIL:EVIDENCE-KIND
    trust(security, code, author=machine, pop=Corpus) > ? vs author=human @ §7.1 p25 l43-45 -- from [89]: novice programmers trust the security of machine-generated code more than human-generated code -- SPECFAIL:EVIDENCE-KIND
    trust(model, provenance, pop=Corpus) increasing-in user-population @ §7.1 p26 l5-7 -- from [111]: a larger user base assures users the model is under many levels of supervision -- SPECFAIL:EVIDENCE-KIND
      because: count(users, model) = large @ §7.1 p26 l5-6 → supervision(model, perceived) increasing-in user-population → trust(model, provenance) increasing-in user-population
    trust(model, pop=Corpus) depends-on developer-reputation @ §7.1 p25 l49-50 p26 l4-5 §7 p30 l18-20 -- from [20, 46, 82, 111]: reputation of the developing company or institution and its investment signal trustworthiness; the RQ3 summary's "sociological factors" -- SPECFAIL:EVIDENCE-KIND
    trust(model, pop=Corpus) decreasing-in unpredictability @ §7.1 p26 l18-21 -- from [111]: users tolerate occasional errors but lose trust in models that produce unpredictable or surprising results -- SPECFAIL:EVIDENCE-KIND
    preference(metric=multi-item, pop=Practitioners) = 96% @ §7.2 p26 l24-25 §7.4 p28 l23-25 §7 p30 l12-14 p3 l41-43 -- "an overwhelming number of participants believe that multi-item metrics are a more effective indicator of trust than single-item metrics"
    mentions(metric=accuracy, pop=Practitioners) = 38% @ §7.2 p26 l27-29 §7 p30 l15-17 -- "of the people who answered the question"; the metric most frequently mentioned across the three tasks; "if the generated output is flawed, there would be no point in using the model"
      mentions(metric=accuracy, pop=Practitioners) > ? vs metric=usability @ §7.2 p26 l28-29 p26 l34
    mentions(metric=usability, pop=Practitioners) = 23.8% @ §7.2 p26 l34-37 -- second most mentioned; the volume of correctly functioning code produced over time with minimal modification
      because: time(debugging, rework) decreasing-in usability @ §7.2 p26 l38-41 → productivity(developer) increasing-in usability → mentions(metric=usability) = 23.8%
    scrutiny(output, pop=Practitioners) decreasing-in trust @ §7.2 p26 l42-47 -- respondents judge their trust by how likely they are to accept output without fully understanding or scrutinising it; "mostly echoed by novice developers"
      because: motivation(review, output) decreasing-in trust @ §7.2 p26 l44-45 → processing(systematic, trustworthiness) decreasing-in trust @ §7.2 p26 l45-47 → scrutiny(output) decreasing-in trust
      assume: report(motivation, review) = behavior
    metrics(trust, task=codegen, pop=Practitioners) ∈ {comprehensibility, understandability, benevolence} @ §7.2 p26 l48-50 p27 l4-5 -- "is largely tied to measures of my understanding of the generated code"; "not maliciously trying to cause harm"
    metrics(trust, task=repair, pop=Practitioners) ∈ {ethical-compliance, usage-frequency} @ §7.2 p27 l6-8 -- one respondent
    metrics(trust, task=testgen, pop=Practitioners) ∈ {comprehensiveness, doubt-verification} @ §7.2 p27 l9-12 -- "I would trust the test cases more if they prove that my doubts about correct syntax and calling conventions do not apply"
    share(reviews, generated-code, frequency=often, pop=Practitioners) = 80.6% @ §7.2 p27 l13-15 -- rarely 16.6%, never 2.8%; manual review and running tests are the common trust-measurement procedures -- SPECFAIL:OTHER 80.6/16.6/2.8 are 29/36, 6/36, 1/36: a denominator larger than the 25 respondents, which no marker can flag against the pop: header
    share(distinguishes, review, llm-code, pop=Practitioners) depends-on task @ §7.2 p27 l18-33 -- whether respondents review LLM-generated code differently from human-written code
      share(distinguishes, review, llm-code, task=codegen, pop=Practitioners) = 40% @ §7.2 p27 l18-23 -- LLM code has "unconventional syntax, style, and functionality"; occasionally "meaningless code"; smaller chunks are faster to read
        because: style(code, llm) = unconventional @ §7.2 p27 l19-20 → time(comprehend, integrate) increasing-in unconventionality → share(distinguishes, review, llm-code, task=codegen) = 40%
      share(distinguishes, review, llm-code, task=testgen, pop=Practitioners) = 25% @ §7.2 p27 l24-26 -- LLM-generated tests require stricter scrutiny
      share(distinguishes, review, llm-code, task=repair, pop=Practitioners) = 25% @ §7.2 p27 l27-31 -- repairs "can often give wildly incorrect approaches (both in function and style)"
        because: output(repair, false-positive) = plausible @ §7.2 p27 l29-30 → review(repair, llm) = thorough @ p27 l30-31 → share(distinguishes, review, llm-code, task=repair) = 25%
    credibility(code, author=human, pop=Practitioners) > ? vs author=llm @ §7.2 p27 l31-33 §7.2 p27 l15-17 -- "users tend to automatically attribute more credibility to humans, assuming fewer significant flaws"; models acting like human experts are deemed more trustworthy
      unless: reputation(author, errors) = known @ §7.2 p27 l32-33 → credibility(code, author=human) = reduced
    share(integrates, user-metrics, technical-metrics, pop=Broader) ? @ §7.3 p28 l6-7 -- "existing frameworks rarely integrate user-centered and technical trust metrics" [8]; SE/ML metrics are benchmark-driven (p27 l38-47), HCI metrics are Likert scales and trust-recovery studies (p27 l48-49)
    share(captures, temporal-dynamics, pop=Broader) ? @ §7.3 p28 l8-10 §7.4 p28 l29-30 -- "trust measurement frameworks often overlook the temporal dynamics of trust" [59, 61]
    trust(llm, pop=Practitioners) depends-on time @ §7.4 p28 l29-31 -- "fluctuates over time, shaped by output quality and the extent to which developers feel they can rely on generated suggestions"
    trust(llm, pop=Practitioners) depends-on {usability, comprehensibility, ethics} @ §7.4 p28 l17-22 §7 p30 l11-12 -- "not solely determined by correctness, but also by how seamlessly LLMs integrate into their workflows"

propose(definition) -- contribution 3: definitions of trust, distrust and trustworthiness for LLM4SE, from the SLR, the survey and the broader literature (p3 l38-39, §5.4 p14 l33-35)
  definition(trust, llm4se) = shown @ §5.4 p14 l36-45 table2 p12 l6-16 §5 p16 l42-43 -- willingness of a practitioner to rely on an LLM's outputs under uncertainty, believing the system capable, reliable and aligned; shaped by perceived and demonstrated correctness, security and usability -- SPECFAIL:INSTRUMENT
  definition(distrust, llm4se) = shown @ §5.4 p14 l46-50 p15 l4-8 table2 p12 l7-9 -- "not merely the absence of trust" but an active expectation of risk, failure or harm in the output -- SPECFAIL:INSTRUMENT
  definition(trustworthiness, llm4se) = shown @ §5.4 p15 l9-19 table2 p12 l7-9 -- the intrinsic, objective quality of the system (robustness, fairness, security, reliability) that justifies a user's trust -- SPECFAIL:INSTRUMENT

propose(taxonomy) -- contribution 3: antecedents grouped into model-specific and user-centric factors, framed by the MATCH model; every attribute reviewed by four authors (§8 p31 l9-12)
  antecedents(trust, llm4se, pop=Corpus) ∈ {ability, benevolence, integrity, ai-generated-content, transparency, interaction} @ table3 p17 l6-26 §6.1 p17 l32-36 -- model-specific constructs (ability, benevolence, process integrity) and user-centric constructs (AI-generated content, transparency, interaction)
    antecedents(trust, llm4se, construct=ability, pop=Corpus) ∈ {accuracy, efficiency, reliability} @ §6.1.1 p17 l45-50 table3 p17 l8-10 -- "the three most popular performance-related antecedents in our literature"
    antecedents(trust, llm4se, construct=benevolence, pop=Corpus) ∈ {intended-use, long-term-growth} @ table3 p17 l11-13 §6.1.1 p17 l55-57 p18 l4-12 -- short-term and long-term goal alignment; skill degradation as the long-term concern [107]
    antecedents(trust, llm4se, construct=integrity, pop=Corpus) ∈ {decision-process, ethical-compliance} @ table3 p17 l14-16 §6.1.1 p18 l13-18 -- safe, secure and ethical training; training-data quality propagates into output [106]
    antecedents(trust, llm4se, construct=ai-generated-content, pop=Corpus) ∈ {code, test-case, program-repair} @ table3 p17 l18-20 §6.1.2 p18 l27-34
    antecedents(trust, llm4se, construct=transparency, pop=Corpus) ∈ {normative-metrics, xai-features} @ table3 p17 l21-23 §6.1.2 p18 l35-39 -- "the most emphasized factors for achieving transparency"
    antecedents(trust, llm4se, construct=interaction, pop=Corpus) ∈ {customization, socialization} @ table3 p17 l24-26 §6.1.2 p19 l26-38

recommend(definition) -- RQ1 opportunities (§5.5)
  definition(trust, llm4se, validated) ? @ §5.5 p15 l45-50 p16 l4-6 -- the proposed definitions need empirical assessment: longitudinal studies of how trust evolves, task-specific experiments
  distrust(llm4se, studied) ? @ §5.5 p16 l13-22 -- how distrust develops and whether it leads to rejection or selective verification; interventions such as transparency, failure explanations, confidence estimates

recommend(antecedents) -- RQ2 opportunities (§6.5)
  antecedents(trust, llm4se, prioritized) ? @ §6.5 p24 l16-20 §6.4 p23 l8-13 -- causal analysis, surveys, controlled experiments and A/B tests to quantify the relative importance of antecedents
  antecedents(trust, llm4se, adaptive) ? @ §6.5 p24 l21-25 p24 l42-46 -- models that evolve with users' skills and tasks; customised trust models for novices and experts
  antecedents(trust, llm4se, moderated-community) ? @ §6.5 p24 l38-41 -- methods for moderating and validating community-driven feedback

recommend(metrics) -- RQ3 roadmap (§7.4, §7.5, §9): multidimensional, longitudinal, task-specific, calibrated trust measurement
  index(trustworthiness, llm4se) ? @ §7.5 p28 l43-47 p29 l4-14 -- a proposed multi-item "LLM4SE Trustworthiness Index" over functional correctness, security and system integrity, understandability and usability, with operational examples (test pass rates, vulnerability rates, clarity ratings, debugging effort); sketched, not built
  metrics(trust, llm4se, multi-item) ? @ §7.4 p28 l23-28 p3 l41-43 -- single-item measures oversimplify; "advocate for comprehensive evaluation frameworks"
  metrics(trust, llm4se, temporal) ? @ §7.4 p28 l33-35 §7.5 p29 l21-24 -- longitudinal tracking of how trust builds or erodes
  metrics(trust, llm4se, task-specific) ? @ §7.5 p29 l30-36 -- different weightings per task, e.g. security weighted higher for program repair than for boilerplate generation
  calibration(trust, llm4se) ? @ §7.5 p29 l37-44 §9 p31 l22-23 p31 l31-32 -- feedback mechanisms, model explanations and uncertainty indicators to align users' trust with the model's actual reliability; heuristics for when to scrutinise and when to rely (p29 l49-52 p30 l4-7)
