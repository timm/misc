paper: online_and_interactive_bayesian_infe
title: Online and Interactive Bayesian Inference Debugging
venue: ICSE 2026 (PDF read: arXiv:2510.26579v1, 30 Oct 2025, ACM camera-ready layout, 12 pages)
paper-version: arXiv 2510.26579v1
system: Holmes
name: system Holmes — InferLog Holmes: VSCode extension that debugs MCMC inference in PyMC online (during inference) and interactively; open source (github.com/ipa-lab/InferlogHolmes-Appendix)
name: baseline Baseline — each participant's first task, solved without InferLog Holmes using any existing tool or resource (ArviZ, PyMC docs, search engines, ChatGPT); tasks 2 and 3 are the tool condition (p6 l32-39)
name: treatment Tool — the tool condition: tasks 2 and 3, InferLog Holmes available in addition to existing tools (p6 l37-39)
pop: Participants — PPL users with prior Bayesian-inference knowledge: 8 students of a probabilistic-programming course, 7 PP/Bayesian researchers, 3 practitioners (p7 l33-47); within-subject, task order randomised n=18 sampling=snowball
name: benchmark taskA — linear regression + HMC; fault: bad HMC step size; 3 latent variables (p7 l13-15, p8 l24-25)
name: benchmark taskB — signal detection theory model + HMC; faults: unused random variables, step size, short burn-in, small sample size; 20 latent variables (p7 l17-21, p8 l25-26)
name: benchmark taskC — eight schools + HMC; faults: centered parameterisation (funnel), short burn-in, auto-tune; 10 latent variables (p7 l23-26, p8 l25)
name: benchmark pooled — all three tasks pooled (Table 4 last row)
name: term pymc — PyMC probabilistic programming system, the only PPL integrated
name: term mcmc — Markov chain Monte Carlo inference; every task uses HMC
name: term online — analysis before, during and after inference rather than only after it (REQ3)
name: term interactive — GUI navigation by mouse clicks instead of boilerplate diagnostic code (REQ4)
name: term issues — the faults planted in a task program (Table 3 reports the share of them a participant resolved)
name: term pp — percentage points of probability (Bayesian logistic regression, Fig. 5/6)
name: term hazard — Cox proportional-hazards ratio exp(coef) for the event "first issue detected"; higher = detected sooner
name: term likert — post-study questionnaire items answered on an agree/disagree scale; counts are printed only as bars in Fig. 8 and Fig. 9
family: debugging — solved, hazard, detected, cancellations, runs, changes, share, effort, debugging
family: design — requirements, insights, warnings, support, overhead, tools
family: perception — count, themes
family: population — count, share, tools
note: every task is compared Tool (12 participants, tasks 2-3) against Baseline (6 participants, task 1); the paper never prints the per-arm n, it is read off the means in Table 5 (0.17 = 1/6, 4.33 = 52/12)
note: significance level 5% (p7 l50-51); Shapiro-Wilk rejected normality so Mann-Whitney U with Cliff's delta for uncensored ordinal data (p7 l53-59); Cox proportional hazards and log-rank for right-censored time-to-first-issue (p7 l60-66, p7 right l4-7)
note: no artifact package was provided; the online appendix (github.com/ipa-lab/InferlogHolmes-Appendix, p8 l21-23) was not inspected, so there are no artifact: lines
note: loci are pdftotext -layout page/line of the arXiv PDF; two-column layout, so a line number can cover both columns

improve(debugging)
  debugging(inference, mcmc, Holmes) ? vs Baseline @ abstract p1 l20-29 §1 p1 l46-49 §9 p11 l16-19 -- headline: "significantly reduces time and difficulty on inference debugging tasks"; "reduces time and required knowledge"; knowledge/difficulty is never measured, the four hypotheses below are the evidence
    because: space(exploration, debugging) = large @ §2 p2 l66-67 → warnings(heuristic, background) = guide-to-subsets @ §3.5 p4 l32-38 → visibility(inference-state) = online @ §3.3 p3 l33-37 → debugging(inference, mcmc) = faster
    unless: bugs(real-world) = subtle @ §5.5.2 p7 l55-58 → effect(tool) = overstated -- "effects measured in this study are somewhat larger than they would be in real world scenarios with more subtle bugs"
    assume: representativeness(participants, ppl-users) = adequate @ §5.5.1 p7 l24-37 -- voluntary snowball sample; mitigated by recruiting students, researchers and professionals, not tested
  debugging(online, inference, Holmes) ? @ §9 p11 l10-12 §8 p11 l20-22 p11 l32-34 -- novelty: "to the best of our knowledge, we are the first to realize online analysis of the Bayesian inference process"; DEPP and ShinyStan are named as lacking online analysis -- SPECFAIL:NO-VERB
  increase(solved(issues))
    solved(issues, taskB, Holmes) = 69.45% vs Baseline @ §6.1 table3 p8 l14 p8 l20-21 -- mean ± sd 69.45 ± 26.43 vs 5.55 ± 13.61 for Baseline; H1 rejected for B
      stat: test=mann-whitney-u p=0.001 effect=cliffs=0.958 n=18
    solved(issues, taskC, Holmes) = 75.00% vs Baseline @ §6.1 table3 p8 l16 p8 l20-21 -- 75.00 ± 32.18 vs 5.55 ± 13.61
      stat: test=mann-whitney-u p=0.002 effect=cliffs=0.889 n=18
    solved(issues, taskA, Holmes) = ns vs Baseline @ §6.1 table3 p8 l12 p8 l21-22 -- 91.67 ± 28.87 vs 66.67 ± 51.64; "for the simplest task A, we could not find a significant difference"
      stat: test=mann-whitney-u p=0.218 effect=cliffs=0.250 n=18
    solved(issues, probability, taskA, Holmes) = +39 pp vs Baseline @ §6.1 p8 l52-54 fig5 p8 l49-50 fig6 -- Bayesian logistic regression: posterior mean increase in the probability of solving an issue
      stat: model=bayesian-logistic-regression n=18
    solved(issues, probability, taskB, Holmes) = +47 pp vs Baseline @ §6.1 p8 l52-54 fig5 fig6
      stat: model=bayesian-logistic-regression n=18
    solved(issues, probability, taskC, Holmes) = +49 pp vs Baseline @ §6.1 p8 l52-56 p8 l18-19 fig5 fig6 -- 20% chance of solving a given issue without the tool, 69% with it
      stat: model=bayesian-logistic-regression n=18
      solved(issues, probability, taskC, Baseline) = 20% @ §6.1 p8 l54-56
      solved(issues, probability, taskC, Holmes) = 69% @ §6.1 p8 l56 p8 l18
  increase(hazard(issue, detected))
    hazard(issue, detected, pooled, Holmes) = 30.35× vs Baseline @ §6.2 table4 p9 l9 p8 l37-41 -- "a user has a 30x higher chance of discovering an issue at any given point in time with our tool than without"; H2 rejected; ci is on coef (3.4129), not on exp(coef)
      stat: test=coxph p<0.0001 effect=hazard-ratio=30.3523 ci=[1.9264,4.8993] fit=concordance=0.72 n=18
      stat: test=log-rank p<0.0001 n=18
      note: "due to the small number of occurred events during the task time, in some groups the results should be taken with care" (p8 l32-34)
    hazard(issue, detected, taskA, Holmes) = 7.13× vs Baseline @ §6.2 table4 p9 l6
      stat: test=coxph p=0.0071 ci=[0.5353,3.3927] fit=concordance=0.70 n=18
      stat: test=log-rank p=0.0016 n=18
    hazard(issue, detected, taskB, Holmes) = 9.11× vs Baseline @ §6.2 table4 p9 l7
      stat: test=coxph p=0.0022 ci=[0.7922,3.6273] fit=concordance=0.74 n=18
      stat: test=log-rank p=0.0003 n=18
    hazard(issue, detected, taskC, Holmes) = 10.92× vs Baseline @ §6.2 table4 p9 l8
      stat: test=coxph p=0.0061 ci=[0.6806,4.0998] fit=concordance=0.74 n=18
      stat: test=log-rank p=0.0007 n=18
  increase(detected(issue))
    detected(issue, minutes=5, pooled, Holmes) = 83.3% vs Baseline @ §6.2 fig7 p8 l47-48 p8 l51-55 -- Kaplan-Meier cumulative density: chance of having detected an issue within the first 5 minutes; 5.6% without the tool
      stat: model=kaplan-meier n=18
      because: diagnostics(inference, online) = available-during-inference @ §3.3 p3 l19-24 → detected(issue, during-inference) = early @ §3.3 p3 l33-37 → detected(issue, minutes=5) > baseline
      detected(issue, minutes=5, pooled, Baseline) = 5.6% @ §6.2 fig7 p8 l53-55
  increase(runs(inference))
    runs(inference, taskA, Holmes) = 4.33 vs Baseline @ §6.3 table5 p9 l27 -- "# Inference Started" 4.33 ± 1.72 vs 2.50 ± 0.84
      stat: test=mann-whitney-u p=0.024 effect=cliffs=0.667 n=18
      because: visibility(inference-state) = live @ §3.3 p3 l32-35 → detected(issue, during-inference) = early @ §3.3 p3 l35-37 → cancellations(inference) increasing-in early-detection @ §6.3 p9 l45-50 → runs(inference) increasing-in cancellations -- "accelerates the probabilistic programming workflow by facilitating more and faster iterations"
    runs(inference, taskB, Holmes) = 4.25 vs Baseline @ §6.3 table5 p9 l30 -- 4.25 ± 1.06 vs 2.33 ± 1.03
      stat: test=mann-whitney-u p=0.007 effect=cliffs=0.792 n=18
    runs(inference, taskC, Holmes) = 5.75 vs Baseline @ §6.3 table5 p9 l34 -- 5.75 ± 2.42 vs 2.33 ± 1.37
      stat: test=mann-whitney-u p=0.003 effect=cliffs=0.875 n=18
  increase(cancellations(inference))
    cancellations(inference, taskA, Holmes) = 1.33 vs Baseline @ §6.3 table5 p9 l26 -- "# Inference Canceled": ran inference but actively cancelled before it finished; 1.33 ± 1.44 vs 0.17 ± 0.41
      stat: test=mann-whitney-u p=0.026 effect=cliffs=0.625 n=18
    cancellations(inference, taskB, Holmes) = 1.08 vs Baseline @ §6.3 table5 p9 l29 -- 1.08 ± 1.00 vs 0.17 ± 0.41
      stat: test=mann-whitney-u p=0.048 effect=cliffs=0.556 n=18
    cancellations(inference, taskC, Holmes) = 2.42 vs Baseline @ §6.3 table5 p9 l33 -- 2.42 ± 2.39 vs 0.17 ± 0.41
      stat: test=mann-whitney-u p=0.010 effect=cliffs=0.736 n=18
  increase(changes(model))
    changes(model, taskB, Holmes) = 3.92 vs Baseline @ §6.3 table5 p9 l31 p9 l50-51 -- "# Changes Made" to model or inference algorithm; 3.92 ± 1.31 vs 1.50 ± 1.38
      stat: test=mann-whitney-u p=0.009 effect=cliffs=0.778 n=18
    changes(model, taskC, Holmes) = 4.75 vs Baseline @ §6.3 table5 p9 l35 p9 l50-51 -- 4.75 ± 2.09 vs 1.67 ± 1.21
      stat: test=mann-whitney-u p=0.004 effect=cliffs=0.847 n=18
    changes(model, taskA, Holmes) = ns vs Baseline @ §6.3 table5 p9 l28 p9 l45-46 -- 3.08 ± 1.88 vs 2.17 ± 1.94; the one non-significant row of Table 5
      stat: test=mann-whitney-u p=0.341 effect=cliffs=0.292 n=18
      because: changes(solution, taskA) = 1 @ §6.3 p9 l51-55 → changes(model, taskA) = ns -- "one possible explanation": task A is solvable in at least three ways with a single change; B and C need multiple changes
  increase(share(time, inference))
    share(time, inference, taskA, Holmes) = 54% vs Baseline @ §6.4 table6 p9 l19 -- share of task time spent while inference was running; 0.54 ± 0.11 vs 0.23 ± 0.10; high = debugging while inference runs instead of waiting
      stat: test=mann-whitney-u p<0.001 effect=cliffs=0.944 n=18
      because: analysis(debugging, during-inference) = possible @ §6.4 p9 l32-35 → waiting(inference) decreasing-in online-analysis @ §6.4 p9 l28-30 → share(time, inference) > baseline -- "tasks they would otherwise do after inference completed can now be done at inference time"
    share(time, inference, taskB, Holmes) = 56% vs Baseline @ §6.4 table6 p9 l20 -- 0.56 ± 0.11 vs 0.23 ± 0.09
      stat: test=mann-whitney-u p<0.001 effect=cliffs=1.000 n=18
    share(time, inference, taskC, Holmes) = 61% vs Baseline @ §6.4 table6 p9 l21 -- 0.61 ± 0.13 vs 0.27 ± 0.15
      stat: test=mann-whitney-u p=0.001 effect=cliffs=0.917 n=18

explain(effect)
  cliffs(solved, issues, Holmes) increasing-in latent-variables vs Baseline @ §6.1 p8 l20-30 -- δ 0.250 (task A, 3 latents), 0.889 (C, 10), 0.958 (B, 20): "our framework provides greater help as tasks grow in complexity and potentially involve multiple issues"; DI3 tackled
    because: variables(latent, task) increasing-in complexity @ §6.1 p8 l24-26 → space(exploration, debugging) increasing-in variables @ §2 p2 l58-67 → warnings(heuristic) = reduce-exploration-space @ §6.1 p8 l26-27 → cliffs(solved, issues) increasing-in latent-variables

propose(design)
  insights(debugging, ppl) = {interplay-knowledge, post-hoc-analysis-only, large-exploration-space} @ §2 p1 l64-69 p2 l68-69 p2 l47-50 p2 l66-67 -- DI1-DI3 distilled from the literature [5-10] and PPL tooling [11-14]; the SAT-coaching example illustrates them
  requirements(debugger, ppl, Holmes) = {multi-view-ide, contextualized-workflows, online-diagnostics, interactive-diagnostics, heuristic-guidance, easy-integration} @ §3 p3 l8-17 §3.1 p3 l19 §3.2 p3 l44 §3.3 p3 l14 §3.4 p3 l38 §3.5 p4 l4 §3.6 p5 l12 -- REQ1-REQ6, each derived from DI1-DI3 and realised in InferLog Holmes; contribution 1 (p1 l51-52)
  warnings(mcmc, Holmes) = 8 warnings @ §3.5 table1 p4 l7-51 p4 l56-67 -- high r-hat, burn-in, funnel & low/high acceptance, low ESS & high acceptance, low ESS & low acceptance, stuck chain, low ESS isolated, low/high acceptance isolated; static checks via LASAPP

bound(overhead)
  overhead(inference, communication, Holmes) ? @ §3.3 p3 l28-32 -- "through batching on both the language and tool sides, we keep the performance overhead from communication and analysis negligible"; real-time updates on consumer-grade hardware; no number

improve(generality)
  support(inference-class, vi, Holmes) ? @ §3.2 p3 l5-13 -- modular design "enables InferLog Holmes to generalize to other classes of inference algorithms like variational inference, e.g. by adding plots of the ELBO loss"; asserted
  support(ppl, Holmes) ? @ §3.6 p5 l12-28 -- integration needs only HTTP requests with the inference state as JSON; PyMC's callback API made it "particularly easy"; other PPLs need the ConcretePPL interface for contextualised warnings

characterize(perception)
  satisfaction(visualizations, selection, Holmes) ? @ §7.1.1 fig8 p9 l51-55 -- "participants considered the selection of visualizations overwhelmingly positive and only a few participants were missing certain visualizations"; Likert counts exist only as bars in Fig. 8 -- SPECFAIL:NO-NUMBER
    themes(visualizations, selection, missing, Holmes) = {posterior-summary-table, graph-formulas-and-shapes, per-plot-explanations} @ §7.1.1 p9 l55-63 p10 l4-8 -- one participant each; "valid feedback", to be incorporated
  satisfaction(visualizations, online, Holmes) ? @ §7.1.2 fig8 p10 l20-23 -- "almost all participants found the visualizations during inference helpful for issue detection"
    count(visualizations, online, response=somewhat-disagree, Holmes) = 1 participant @ §7.1.2 p10 l22-23
    count(visualizations, online, response=neutral, Holmes) = 2 participants @ §7.1.2 p10 l23
    count(visualizations, online, response=agree, Holmes) = 15 participants @ §7.1.2 p10 l20-23 -- derived: 18 − 1 − 2; the split between agree and strongly agree is only in Fig. 8
  enjoyment(visualizations, online, Holmes) ? @ §7.1.2 p10 l23-33 -- quotes: "It is nice to see how the chain develops", "It's actually really nice to see it happening", "very comfortable" (vs tensorboard), "really like not having to wait for the model to be finished", learned "new debugging visualizations [they] wouldnt use otherwise" -- SPECFAIL:NO-NUMBER
  trust(warnings, general, Holmes) ? @ §7.2.1 fig9 p10 l41-47 -- "a clear majority of participants strongly agreed that warnings helped them detect issues"; "the warnings helped me solve issues" drew less strong agrees but the tendency is helpful -- SPECFAIL:NO-NUMBER
    count(warnings, general, detect, response=strongly-agree, Holmes) = 15 participants @ §7.2.1 p10 l42-45 -- derived: 18 − 2 agree − 1 somewhat agree
    count(warnings, general, detect, response=agree, Holmes) = 2 participants @ §7.2.1 p10 l44
    count(warnings, general, detect, response=somewhat-agree, Holmes) = 1 participant @ §7.2.1 p10 l44-45
    share(warnings, general, understand, response=agree-or-strongly-agree, Holmes) > 50% @ §7.2.1 fig9 p10 l48-51 -- "the majority of participants either agreed or strongly agreed"; same for "warnings made issues clearer"
  enjoyment(warnings, Holmes) ? @ §7.2.1 p10 l51-61 -- quotes: "quite informative", "very helpful with nice explanations!", "very helpfull, as it is hard to find from the docs which parameters might influence the behaviour", "oh that's cool. Well let's try it out, when the tool says that" (funnel warning, task C) -- SPECFAIL:NO-NUMBER
  trust(warnings, during-inference, Holmes) ? vs Holmes[after-inference] @ §7.2.2 fig9 p10 l15-19 p10 l27-29 -- lower: "participants agreed less strongly to it than to the general helpfulness of the warnings"; "their usefulness during inference is less clear than after inference"; direction known, no magnitude -- SPECFAIL:OTHER
    count(warnings, during-inference, early, response=disagree, Holmes) = 1 participant @ §7.2.2 p10 l18-20 -- that participant "only really look[ed] at the warnings after inference"
    count(warnings, during-inference, early, response=somewhat-disagree, Holmes) = 1 participant @ §7.2.2 p10 l19-20
    count(warnings, during-inference, early, response=neutral, Holmes) = 3 participants @ §7.2.2 p10 l20-21
    count(warnings, during-inference, early, response=somewhat-agree, Holmes) = 4 participants @ §7.2.2 p10 l21
    count(warnings, during-inference, early, response=agree-or-strongly-agree, Holmes) = 9 participants @ §7.2.2 fig9 p10 l15-21 -- derived: 18 − 1 − 1 − 3 − 4; split only in Fig. 9
  trust(warnings, misguided, Holmes) ? @ §7.2.3 fig9 p10 l33-36 -- "most participants disagreed with the statement that they felt misguided by some warnings and only one participant somewhat agreed"
    count(warnings, misguided, response=somewhat-agree, Holmes) = 1 participant @ §7.2.3 p10 l35-36
    count(warnings, misguided, phase=during-inference, Holmes) = 4 participants @ §7.2.3 p10 l36-41 -- multiple-choice follow-up
    count(warnings, misguided, phase=after-inference, Holmes) = 1 participant @ §7.2.3 p10 l40
    count(warnings, misguided, phase=never, Holmes) = 14 participants @ §7.2.3 p10 l40-41 -- "this suggests that the warnings system might need adjustments in some areas"
    themes(warnings, misguided, feedback, Holmes) = {suggestion-without-consequence, duplicate-warning-per-dimension} @ §7.2.3 p10 l42-51 -- two participants: "told [them] to reformulate but it was missing what this would change"; "the same warning appears 8 times, if the variable is of dim=8"

characterize(population)
  count(participants, pool=students) = 8 participants @ §5.3 p7 l42-43 -- took a university course on probabilistic programming
  count(participants, pool=researchers) = 7 participants @ §5.3 p7 l44-45
  count(participants, pool=practitioners) = 3 participants @ §5.3 p7 l46-47 -- other scientists, data analysts
  tools(debugging, Baseline) = {predictive-checks, arviz, search-engines, pymc-docs, chatgpt} @ §5.1 p6 l40-48 -- what participants used in the baseline task; "relied heavily on ArviZ and search engines"
  count(participants, tool=llm, Baseline) = 1 participant @ §5.1 p6 l47-48 -- "only one participant asked a large language model for help"
  share(participants, primary-tool, tasks=2-3, Holmes) = 100% @ §5.1 p6 l48-54 -- "across all participants, InferLog Holmes became the primary tool during Tasks 2 and 3, with many relying on it so extensively that they stopped using other tools"
