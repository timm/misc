paper: toxicity_ahead_forecasting_conversation
title: Toxicity Ahead: Forecasting Conversational Derailment on GitHub
venue: ICSE 2026 (read from arXiv:2512.15031v1, 17 Dec 2025; running header still says Conference'17, so pages are preprint pages)
system: LtM
name: system LtM — the paper's two-step pipeline: Least-to-Most prompt writes a Summary of Conversation Dynamics, a second prompt turns it into a derailment probability
name: baseline CRAFT — neural derailment forecaster of Chang & Danescu-Niculescu-Mizil 2019 [9]
name: baseline Hua — Hua et al. 2024 [26] few-shot SCD prompt, run on the same LLM as LtM
name: baseline Regular — non-toxic, non-derailment-point comments of the curated dataset (n=1,371); a population, not a system
name: config qwen — Qwen2.5:32B-Instruct as the LLM (temperature 0, 32k context)
name: config llama — Llama-3.3:70B as the LLM
name: config noII — LtM prompt with step 3 (Individual Intentions) removed
name: config noCF — LtM prompt with step 4 (Conversation Strategies/Features) removed
name: config noSTF — LtM prompt with step 5 (Sentiment and Tonal Features) removed
name: config noTT — LtM prompt with step 6 (Tension Triggers) removed
name: benchmark derailed — the paper's curated set: 159 derailed toxic threads + 207 non-toxic threads = 367 GitHub issue/PR threads; model sees comments before the first toxic one
name: benchmark raman — Raman et al. 2020 [51] external set after filtering: 308 GitHub issue threads, 65 toxic, 243 non-toxic
name: term derailment — the point where a thread stops being productive and turns toward negativity, before any toxic comment
name: term scd — Summary of Conversation Dynamics: a technical-detail-free summary of how a thread's tone and interaction evolve
name: term tbdf — Tone Bearing Discussion Feature: Ehsani et al.'s incivility tone categories (bitter frustration, impatience, mocking, insulting, ...)
name: term theta — decision threshold on the LLM's 0-1 derailment probability; θ ∈ {0.1, 0.3, 0.5, 0.7}
note: replication package is cited as [2] doi:10.5281/zenodo.15723482 (p2 l57-58, p12 l14) but no artifact was provided for this study, so no artifact: lines
note: SPECFAIL:LOCUS — every p/l locus below is an arXiv-preprint page and a pdftotext -layout line of a two-column page; the ICSE camera-ready will renumber both, and column interleaving makes l-ranges approximate
note: the paper writes "significantly outperforming" baselines (p1 l50, p2 l53, p11 l53-55) but reports no significance test for LtM vs CRAFT or vs Hua; McNemar is used only in the ablation (Table 5)

improve(prediction) -- forecast that a GitHub thread will derail into toxicity, from pre-toxicity comments only; no family for classifier quality (precision/recall/F1); SPECFAIL:NO-MEASURE
  increase(f1(derailment))
    f1(derailment, derailed, LtM) ∈ [0.491, 0.901] @ §5.4 table4 p8 l24-44 -- envelope over qwen/llama and θ ∈ {0.1,0.3,0.5,0.7}
      f1(derailment, derailed, theta=0.3, LtM[qwen]) = 0.901 @ abstract p1 l46-50 §5.4 table4 p8 l26 l50-53
        f1(derailment, derailed, theta=0.3, LtM[qwen]) = +0.154 vs Hua @ §5.4 table4 p8 l18 l26 l58-63 -- 0.901 vs Hua's 0.747; paper gives two absolutes, difference computed here; SPECFAIL:OTHER
        f1(derailment, derailed, theta=0.3, LtM[qwen]) = +0.321 vs CRAFT @ §5.4 table4 p8 l12 l56-58 -- 0.901 vs CRAFT's best F1 0.580 at any θ; second baseline for the same claim; SPECFAIL:MULTI-BASELINE
      f1(derailment, derailed, theta=0.3, LtM[llama]) = 0.852 @ abstract p1 l46-50 §5.4 table4 p8 l40 l50-53
        f1(derailment, derailed, theta=0.3, LtM[llama]) = +0.045 vs Hua @ §5.4 table4 p8 l34 l40 -- 0.852 vs 0.807
        f1(derailment, derailed, theta=0.3, LtM[llama]) = +0.272 vs CRAFT @ §5.4 table4 p8 l12 l40 -- 0.852 vs 0.580; SPECFAIL:MULTI-BASELINE
      ! f1(derailment, derailed, theta=0.1, LtM[llama]) = -0.038 vs Hua @ §5.4 table4 p8 l31 l38 l63-68 -- 0.812 vs Hua's 0.850: the one threshold where the baseline wins (Hua recall 156/159 at low precision)
      f1(derailment, derailed, LtM[qwen]) > ? vs Hua @ §5.4 p8 l62-63 -- "LtM achieved the highest F1 across all threshold values" for Qwen; direction only, two absolutes per threshold; SPECFAIL:OTHER
    f1(derailment, raman, LtM) ∈ [0.382, 0.797] @ §6.2 table6 p10 l16-38 -- external validation (RQ3); envelope over qwen/llama and θ
      f1(derailment, raman, theta=0.3, LtM[qwen]) = 0.797 @ abstract p1 l52-54 §6.2 table6 p10 l18 l58-59
        f1(derailment, raman, theta=0.3, LtM[qwen]) = +0.043 vs Hua @ §6.2 table6 p10 l10 l18 l61-63 -- 0.797 vs 0.754
      f1(derailment, raman, theta=0.5, LtM[llama]) = 0.776 @ §6.2 table6 p10 l36 l59-60 -- best Llama threshold is 0.5, not 0.3
        f1(derailment, raman, theta=0.5, LtM[llama]) = +0.069 vs Hua @ §6.2 table6 p10 l28 l36 l61-63 -- 0.776 vs 0.707 at θ=0.5; vs Hua's best (0.734 at θ=0.3) it is +0.042
      f1(derailment, raman, LtM[qwen]) > ? vs LtM[llama] @ §6.2 p10 l55-57 -- "Qwen outperformed Llama"; comparison between two configs of the same system; SPECFAIL:OTHER
  increase(precision(derailment))
    precision(derailment, derailed, theta=0.3, LtM[qwen]) = 0.945 @ §5.4 table4 p8 l26 l54-56
    precision(derailment, derailed, theta=0.3, LtM[llama]) = 0.890 @ §5.4 table4 p8 l40 l54-56
  increase(recall(derailment))
    recall(derailment, derailed, theta=0.3, LtM[qwen]) = 0.862 @ §5.4 table4 p8 l26 l55-56 -- Table 5 prints 0.861 for the same configuration (p9 l13)
    recall(derailment, derailed, theta=0.3, LtM[llama]) = 0.818 @ §5.4 table4 p8 l40 l55-56
  explain(f1(derailment)) -- what the F1 depends on: prompt components (ablation) and threshold
    f1(derailment, derailed, theta=0.3, LtM[qwen]) depends-on components @ §5.6 table5 p9 l7-13 p10 l4-6 -- STF and TT are the components that matter; McNemar with BH correction
      f1(derailment, derailed, theta=0.3, LtM[qwen,noSTF]) = -7.8% vs LtM @ §5.6.2 table5 p9 l11 l49-53 -- F1 0.831; recall -10.2%, precision -5.0%; McNemar p=0.0032 (significant); SPECFAIL:STATISTICS
      f1(derailment, derailed, theta=0.3, LtM[qwen,noTT]) = -6.5% vs LtM @ §5.6.2 table5 p9 l12 l54-57 -- F1 0.842; recall -8.8%, precision -4.1%; p=0.0190 (significant); SPECFAIL:STATISTICS
      f1(derailment, derailed, theta=0.3, LtM[qwen,noII]) = -3.6% vs LtM @ §5.6.2 table5 p9 l9 l58-61 -- F1 0.869; precision +1.8%, recall -8.1%; p=0.2153 not significant; SPECFAIL:STATISTICS
      f1(derailment, derailed, theta=0.3, LtM[qwen,noCF]) = -3.7% vs LtM @ §5.6.2 table5 p9 l10 l61-63 -- F1 0.868; precision -0.4%, recall -6.6%; p=0.1628 not significant; SPECFAIL:STATISTICS
    f1(derailment, derailed, LtM[llama]) depends-on theta @ §6.2 p10 l64-65 -- "Llama exhibited more stable performance across thresholds" than Qwen; stability has no measure; SPECFAIL:NO-MEASURE
  explain(recall(derailment))
    recall(derailment, raman, LtM) decreasing-in theta @ §6.2 table6 p10 l16-38 l65-66 -- lower thresholds raise recall at the expense of precision
  explain(precision(derailment))
    precision(derailment, raman, LtM) increasing-in theta @ §6.2 table6 p10 l16-38 l65-66

find(errors)
  errors(derailment, derailed, theta=0.3, LtM[qwen]) = 30 cases @ §5.5 p9 l21-38 -- 8 false positives, 22 false negatives; open + axial coding by two authors; FN mostly missed subtle signals such as frustration (10), sarcasm (3), late toxicity (3); categories are qualitative; SPECFAIL:NO-NUMBER

explain(derailment) -- RQ1: characterise how GitHub conversations derail; no system under test, the subject is a corpus of threads; SPECFAIL:NO-VERB
  distance(derailment, toxic, derailed) = 3 comments @ §4.1 p4 l35-37 p2 l22-25 -- median comments from first derailment point to first toxic comment; mean 6.10; SPECFAIL:NO-SUBJECT
  position(toxic, first, derailed) = 8 @ §4.1 p4 l29-31 -- median position of the first toxic comment; mean 12.03; thread length median 11, mean 17.6
  position(derailment, first, derailed) = 4 @ §4.1 p4 l31-33 -- median position of the first derailment point; mean 5.92
  fraction(toxic, after-derailment, within=8h, derailed) = 46% @ §4.1 p4 l45-47 -- 73/159 threads; SPECFAIL:POPULATION
  fraction(toxic, after-derailment, within=24h, derailed) = 64% @ §4.1 p4 l47-48 p2 l25 p10 l57-58 -- 102/159; motivates hourly moderation runs; SPECFAIL:POPULATION
  fraction(toxic, after-derailment, after=7d, derailed) > 25% @ §4.1 p4 l49-51 -- 40/159; toxicity can also follow derailment after a long gap; SPECFAIL:POPULATION
  rate(second-person, derailment, derailed) = +16.8% vs Regular @ §4.2 table2 p5 l10 l44-46 -- 60.7% of 382 derailment-point comments vs 43.9% of 1,371 regular comments (percentage points); χ² p<0.0001 after BH, Cramer's V 0.127; SPECFAIL:STATISTICS
  rate(negation, derailment, derailed) = +14.9% vs Regular @ §4.2 table2 p5 l12 l44-46 -- 70.2% vs 55.3%; p<0.0001, V 0.132; SPECFAIL:STATISTICS
  rate(wh-question, derailment, derailed) = +13.2% vs Regular @ §4.2 table2 p5 l11 l44-46 -- 57.1% vs 43.9%; p<0.0001, V 0.104; SPECFAIL:STATISTICS
  rate(reasoning, derailment, derailed) = 70.4% @ §4.2 table2 p5 l13 l41-43 l48-50 -- same as in first toxic comments (70.4%); regular 61.4%; V 0.055
  effect(lexical, derailment, derailed) ∈ [0.05, 0.13] @ §4.2 table2 p5 l8-15 l35-40 -- Cramer's V over six lexical cues, "small to moderate"; all six differ from regular comments at p<0.0001 (χ², BH-corrected); SPECFAIL:STATISTICS
  rate(tbdf=bitter-frustration, derailment, derailed) = 42.82% @ §4.3 table3 p5 l23 l32-33 -- most common uncivil tone at derailment points; 24.65% in first toxic comments; SPECFAIL:POPULATION
    count(tbdf=bitter-frustration, derailment, derailed) = 155 comments @ §4.3 table3 p5 l23 -- of 362 annotated derailment-point comments (Table 3); a count refining a percentage of the same population; SPECFAIL:POPULATION
    ! count(tbdf=bitter-frustration, derailment, derailed) = 162 comments @ §4.3 p5 l32 -- text says 162/362, which would be 44.75%; Table 3's 155/362 matches the printed 42.82%
  rate(tbdf=impatience, derailment, derailed) = 22.65% @ §4.3 table3 p5 l24 l33 -- 82/362 in Table 3, 84/362 in text; 9.15% in toxic comments
  rate(tbdf=mocking, derailment, derailed) = 9.94% @ §4.3 table3 p5 l25 l33 -- 36/362 in Table 3, 39/362 in text; 11.97% in toxic comments
  rate(tbdf=insulting, derailment, derailed) = 5.80% @ §4.3 table3 p5 l26 l36-38 -- vs 25.35% in toxic comments: insulting and vulgarity (2.49% vs 9.86%) mark toxicity, not derailment
  triggers(derailment, derailed) = {tool-failure, technical-disagreement, communication-breakdown} @ §4.4 p6 l6-21 -- top three open-coded derailment triggers; a taxonomy, not a measurement; SPECFAIL:NO-NUMBER
    rate(trigger=tool-failure, derailment, derailed) = 23.27% @ §4.4 p6 l6-8 -- 37/159 'Failed Use of Tool/Code or Error Messages'
    rate(trigger=technical-disagreement, derailment, derailed) = 20.12% @ §4.4 p6 l12-14 -- 32/159
    rate(trigger=communication-breakdown, derailment, derailed) = 16.98% @ §4.4 p6 l19-21 -- 27/159
  count(threads, sudden-toxicity, derailed) = 34 threads @ §3.3 p4 l20-24 -- of 198 toxic threads reviewed, 34 turn toxic with no derailment point; excluded, and named as a construct-validity limit (p11 l74-75, p11 l4-5); SPECFAIL:POPULATION

provide(dataset) -- annotated GitHub conversations with derailment points and toxicity labels; a research instrument, not a measured property; SPECFAIL:INSTRUMENT
  size(dataset, toxic, derailed) = 159 threads @ abstract p1 l28-30 §3.3 p4 l36-40 -- 142 from Ehsani et al. [16] + 17 newly found; SPECFAIL:POPULATION
  size(dataset, nontoxic, derailed) = 207 threads @ abstract p1 l28-30 §3.2 p3 l67-69 -- sampled 15 threads before and after each toxic thread in the same repository
  count(derailment-points, derailed) = 382 @ §3.3 p4 l36-40 -- 88 threads have several derailment points, 71 exactly one
  kappa(annotation, toxicity, derailed) = 0.78 @ §3.1 p3 l21-27 -- GPT-4o flagged 832 comments in 273 threads; two authors validated; Cohen's κ; SPECFAIL:EVIDENCE-KIND
  kappa(annotation, derailment, derailed) = 0.914 @ §3.3 p4 l15-19 -- two authors over 198 toxic threads; SPECFAIL:EVIDENCE-KIND
  kappa(annotation, triggers, derailed) = 0.84 @ §4.4 p6 l4-5 -- two authors; SPECFAIL:EVIDENCE-KIND

enable(moderation) -- proactive, explainable moderation of OSS discussions; the paper recommends, it does not measure; SPECFAIL:NO-VERB
  explainability(scd, LtM) ? @ abstract p1 l56-60 p2 l55 p11 l65-67 -- SCDs are "interpretable summaries" moderators can read; asserted, never evaluated with moderators
  threshold(moderation, alert, LtM) > 0.7 @ §5.4 p8 l84-86 p9 l4-5 p10 l45-47 -- recommended: high θ alerts human moderators; SPECFAIL:NO-VERB
  threshold(moderation, bots, LtM) ∈ [0.3, 0.7] @ §5.4 p9 l4-6 p10 l47-49 -- recommended: mid θ triggers automated civility reminders; SPECFAIL:NO-VERB
