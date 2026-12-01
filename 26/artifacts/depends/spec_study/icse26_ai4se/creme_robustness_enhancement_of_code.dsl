paper: creme_robustness_enhancement_of_code
title: CREME: Robustness Enhancement of Code LLMs via Layer-Aware Model Editing
venue: ICSE 2026, Rio de Janeiro (icse26_ai4se set; model editing, code-LLM robustness)
paper-version: arXiv 2507.16407v3, 10 Dec 2025 (13 pp., two-column, ACM camera-ready layout; loci are pdftotext -layout lines of this PDF)
system: CREME
family: robustness — pass1, pass10, grir, restoration, correctness
family: cost — time, data, size
family: localization — layer, frequency, share
family: contribution — metric, robustness
family: tuning — lambda
family: correctness — pass1, pass10
pop: HumanEval — HumanEval [8], 164 hand-written Python problems; evaluated on the NLPerturbator-perturbed HumanEval-R subset with robustness drop ≥ 0.3 n=164
pop: MBPP — MBPP [4], the manually verified subset of 427 problems; evaluated on the perturbed MBPP-R subset with robustness drop ≥ 0.3 n=427
pop: Tasks — editing tasks sampled for the clean-input case study: 40 per model×dataset configuration, two per perturbation type n=40 sampling=random
name: system CREME — CodeLLM Robustness Enhancement via Model Editing: causal-tracing layer localization, then gradient editing of the key layer's MLP output projection W_V with alignment + λ·preservation MSE loss; one (original, perturbed) prompt pair per edit
name: system CodeLlama — CodeLlama-7b, one of the two edited LLMs (32 layers); lower-case model=codellama when a condition
name: system QwenCoder — Qwen2.5-Coder-7B, the other edited LLM (28 layers); model=qwencoder when a condition
name: baseline Base — the unedited LLM (CodeLlama-7b or Qwen2.5-Coder-7B); "Base LLM" rows of Table 2
name: baseline SelfDenoising — Self-Denoising [3], iterative variant SDi: the model rewrites the perturbed prompt before generation; input-level, no parameter change
name: baseline LoRA — LoRA fine-tuning [3]: LoRA modules trained to align mean-pooled middle-layer representations of perturbed and original prompts ("LoRa" in the tables)
name: baseline ROME — ROME [45], rank-one MLP edit at a causally traced layer; adapted with the perturbed prompt and the reference answer
name: baseline DINM — DINM [61], detoxification editor: most-toxic layer by hidden-state distance, fine-tuned with one safe reference
name: config nolocalization — ablation w/o Layer Localization: a middle layer chosen at random instead of causal tracing
name: config noearlystop — ablation w/o Early Stopping: all 20 editing steps run regardless of the loss
name: config nopreserve — ablation w/o Preserve Loss: the λ·MSE(h_ori-new, h_ori) term removed
name: config lite — proposed lightweight variant: localization restricted to the frequently selected layers (28/30 CodeLlama, 17/26 QwenCoder); not evaluated
name: term grir — Generalized Relative Improvement Ratio: mean over the N unseen prompts of a perturbation type of (pass@1 after − before) / (pass@1 original − perturbed before + ε); Eq. 12
name: term c3 — perturbation type C3 = char deletion + keyboard typo (D1 + E1), "multiple dispersed changes"
name: term d2 — perturbation type D2 = preposition deletion, "a single localized modification"
name: term p1 — perturbation type P1 = rephrasing sentence
name: term leave-one-in — within one perturbation type each task is used in turn to edit; the edited model is scored on the remaining tasks of that type
name: term key-layer — the transformer layer whose patched hidden states give the highest restoration improvement (Eq. 5); ties broken by largest L2 distance
note: No statistical test, confidence interval or effect size appears anywhere in the paper; "significantly" (p7 l59, p10 l31) is informal. Every number is a single leave-one-in run at temperature 0.2.
note: The size of the evaluated population is never reported: only prompts whose robustness drop Δ = Acc_ori − Acc_pert is ≥ 0.3 are kept (p5 l30-40), and the number surviving per type is not given; N in Eq. 12 is unknown.
note: Table 2 percentages are relative to the "Base LLM (perturbation)" row; Table 7 Δ are absolute percentage points. The DSL writes the former as signed % vs Base and the latter as a signed % range vs Base with the gloss saying "points".

# ---- Premise: code LLMs are brittle to natural prompt perturbations (§2.1, Table 2 base rows)
characterize(robustness)
  characterize(pass1(input=perturbed))
    pass1(input=perturbed, Base) ∈ [0.150, 0.375] vs input=clean @ §4.2 table2 p7 l9-10 -- clean 0.583–0.780 on the same prompts; the Δ ≥ 0.3 filter makes this drop a property of the retained subset, not of the benchmark
      note: the retained-subset sizes are not reported (p5 l30-40)
  correctness(humaneval49, input=perturbed, CodeLlama) = shown @ §2.1 fig1 p2 l36-43 p2 l60-109 -- "mmodulo"/"numerixs" typos turn pow(2, n, p) into (n * 2) % p, which fails the tests

# ---- Contribution 1: first use of local knowledge editing for robustness (novel)
novel(robustness(editing))
  robustness(editing, prompt-perturbation, CREME) ? vs ROME, DINM @ §1 §7.2 p2 l6-9 p11 l24-27 -- "the novel application of local knowledge editing to improve robustness against prompt perturbations"; prior local editors targeted factual updates (ROME) and detoxification (DINM)

# ---- Contribution 2: the G-RIR metric (propose)
propose(contribution)
  propose(metric(generalization))
    metric(generalization, grir) ? @ §1 §4.3 p2 l11-13 p5 l65-70 p6 l27-57 -- G-RIR, Eq. 12: restoration of the robustness gap on the N prompts of a type not used for the edit; ε avoids division by zero

# ---- RQ1 effectiveness: Pass@1 and G-RIR against four baselines, C3 and D2, two models, two datasets
improve(robustness)
  increase(pass1(perturbed))
    pass1(perturbed, CREME) = +63 % vs Base, LoRA, ROME, DINM, SelfDenoising @ abstract §1 §5.1 p1 l39-40 p2 l90-92 p7 l33-34 p11 l38 -- mean relative gain over the perturbed base LLM across 8 model×dataset×type settings, leave-one-in protocol
      ! pass1(perturbed, CREME) = +64 % vs Base @ table2 p7 l15 -- the Table 2 Avg column prints 64%; abstract, RQ1 box and conclusion say 63%
      pass1(perturbed, CREME) ∈ [+38, +108] % vs Base @ table2 p7 l15 -- per-setting relative gains; raw Pass@1 0.287–0.548
        pass1(perturbed, model=codellama, pop=HumanEval, type=c3, CREME) = 0.304 vs Base, LoRA, ROME, DINM, SelfDenoising @ table2 p7 l9-15 -- +38%; base 0.220, LoRA 0.294
        pass1(perturbed, model=qwencoder, pop=MBPP, type=c3, CREME) = 0.396 vs Base, SelfDenoising, LoRA @ table2 p7 l9-15 -- +108%; the one setting CREME loses: Self-Denoising 0.444, LoRA 0.427
      pass1(perturbed, CREME) = +23 % vs LoRA @ §5.1 p7 l34-35 -- "relative gain over the best baseline": average 64% against LoRA's 52%
      wins(pass1, perturbed, CREME) = 7/8 vs LoRA, ROME, DINM, SelfDenoising @ table2 p7 l42-43 -- highest Pass@1 in 7 of 8 settings
      wins(pass1, perturbed, CREME) = 8/8 vs Base @ p7 l43-45 -- "in all cases, CREME outperforms the unedited model on perturbed prompts"
  increase(grir(perturbed))
    grir(perturbed, CREME) = 0.3687 vs LoRA, ROME, DINM @ §5.1 table3 p7 l25 p7 l36-37 -- "0.37"; average over the 8 settings; Self-Denoising excluded as a single-instance method (p7 l60-63)
      grir(perturbed, CREME) = +41 % vs LoRA @ p7 l36-37 -- 0.3687 against LoRA's 0.2618
      wins(grir, perturbed, CREME) = 7/8 vs LoRA, ROME, DINM @ table3 p7 l22-25 p7 l56-57 -- "nearly all evaluated settings"; QwenCoder+MBPP C3: LoRA 0.4660 > 0.4332
      grir(perturbed, model=qwencoder, pop=MBPP, type=d2, CREME) = 0.5120 vs LoRA, ROME, DINM @ table3 p7 l25 p7 l58-59 -- "significantly outperforming all baselines" (no test); LoRA 0.3445, ROME 0.4891
      ! grir(perturbed, CREME) ∈ [0.2768, 0.5120] @ table6 p9 l11 -- the CREME_Full row of Table 6 differs from the CREME row of Table 3 in 4 of the 8 cells (0.2768 vs 0.2956, 0.3194 vs 0.3333, 0.3275 vs 0.3051, 0.4766 vs 0.4332) for the same configuration; not explained
    grir(perturbed, {ROME, DINM}) ∈ [-0.2829, 0.4891] @ table3 p7 l23-24 p7 l28-31 -- negative in 4 of 16 cells: "editing with a single standard answer may lead to overfitting and reduced robustness"

# ---- RQ2 generality across the 20 NLPerturbator types
  increase(grir(perturbed))
    grir(perturbed, CREME) = 30 % @ §5.2 table4 p8 l10 p7 l50-52 p8 l53-55 p11 l40-42 -- Finding 1: mean over 20 types × 2 models × 2 datasets; the abstract's "restores up to 30%"
      grir(perturbed, type, CREME) ∈ [3, 72] % @ table4 p8 l6-9 -- all 80 cells positive: "consistently yields positive G-RIR scores across all perturbation types"
      grir(perturbed, CREME) depends-on perturbation-type @ p7 l53-61 p8 l16-17 -- Finding 2
        grir(perturbed, level=word, CREME) ≈ 33 % vs level=sentence @ table4 p7 l53-61 p8 l55-57 -- category means computed from Table 4: addition 35, deletion 33, editing 32 against swap 27, paraphrasing 20; "many cases exceeding 30%"
          grir(perturbed, level=sentence, type=p1, CREME) = 16 % @ table4 p8 l10 p7 l60-61 -- the lowest type average
        because: semantics(perturbation, word-level) = preserved @ p7 l57-58 → attention(prompt, rephrased) = shifted @ p8 l16-17 → grir(perturbed) depends-on perturbation-type
      grir(perturbed, CREME) depends-on dataset @ p8 l18-19 -- Finding 3
        grir(perturbed, model=codellama, pop=MBPP, CREME) = 38 % vs pop=HumanEval @ table4 p8 l6-7 p8 l21-22 -- HumanEval 24%
        grir(perturbed, model=qwencoder, pop=MBPP, CREME) = 35 % vs pop=HumanEval @ table4 p8 l8-9 p8 l22-23 -- HumanEval 24%
        because: length(prompt, pop=MBPP) = 88.2 chars @ p7 l52-53 → regularity(prompt, pop=MBPP) = higher @ p8 l23-26 → grir(perturbed) increasing-in prompt-regularity @ p8 l26-27
        assume: regularity(prompt) decreasing-in prompt-length
      grir(perturbed, eval=cross-type, model=qwencoder, pop=HumanEval, edited=c3, CREME) = 18 % vs eval=within-type @ §5.2 table5 p8 l33-49 p8 l57-60 -- Finding 4: edited on a C3 task, scored on the 19 other types; within-type 24% (Table 4); "does not overfit to a specific perturbation category"
        ! grir(perturbed, eval=cross-type, model=qwencoder, pop=HumanEval, edited=c3, CREME) = 23 % @ table5 p8 l12-14 -- Table 5 prints Avg 23; its 19 cells average 17.9, which matches the text's 18%

# ---- Self-Denoising fails here although [3] reported it effective
refute(pass1(perturbed))
  pass1(perturbed, SelfDenoising) = -25 % vs Base @ table2 p7 l11 p7 l46-49 -- average over 8 settings; positive only for QwenCoder+MBPP (+134%, +35%); "contrasting with its previously reported effectiveness [3]" — the refuted result is a citation, not a Name -- SPECFAIL:OTHER
    because: tuning(instruction, model=codellama) = none @ p7 l49-51 → ability(revision, prompt, meta-instruction) = limited → pass1(perturbed) depends-on instruction-tuning
    because: length(prompt, pop=HumanEval) = 231.6 chars @ p7 l51-53 → drift(semantic, denoising) increasing-in prompt-length @ p7 l53-54 → pass1(perturbed) decreasing-in prompt-length
    note: both mechanisms are offered as "may be attributed to"; neither is tested

# ---- RQ3 ablation and λ sensitivity: what the effect depends on
explain(robustness)
  explain(grir(perturbed))
    grir(perturbed, CREME) depends-on localization @ §5.3 table6 p8 l28-35 p8 l49-51 p2 l104-107 -- "layer localization contributing most significantly"
      because: layer(key-layer) depends-on model @ fig3 p8 l64-66 → restoration(edit, layer=random) = lower @ table6 p9 l8 → grir(perturbed) depends-on localization
      grir(perturbed, CREME[nolocalization]) = -20.4 % vs CREME @ table6 p9 l8 p8 l32-35 -- mean relative drop over 8 settings when a middle layer is chosen at random (0.2966 vs 0.3728); lower in 7 of 8 cells
    grir(perturbed, CREME) depends-on early-stopping @ table6 p8 l36-40
      because: steps(editing, max) = 20 @ p6 l68-69 → overfitting(edit) increasing-in steps @ p8 l38-40 → grir(perturbed) depends-on early-stopping
      grir(perturbed, CREME[noearlystop]) = -14.2 % vs CREME @ table6 p9 l9 p8 l36-40 -- mean relative drop; lower in only 1 of 8 cells by the table's own ↓ marks (0.3193 vs 0.3728 on average)
    grir(perturbed, CREME) depends-on preservation-loss @ table6 p8 l40-44
      because: loss(preservation) = removed @ p8 l19-22 → deviation(hidden-state, clean) = unconstrained → grir(perturbed) depends-on preservation-loss
      grir(perturbed, CREME[nopreserve]) = -12.8 % vs CREME @ table6 p9 l10 p8 l42-44 -- mean relative drop (0.3242 vs 0.3728, i.e. 13.0% recomputed)
    grir(perturbed, CREME) depends-on ablation @ p8 l26-28 -- "CREME_Full consistently achieves the highest G-RIR scores"
      wins(grir, perturbed, CREME) = 8/8 vs CREME[nolocalization], CREME[noearlystop], CREME[nopreserve] @ p8 l26-28 -- the "consistently" claim
        ! wins(grir, perturbed, CREME) = 7/8 vs CREME[nolocalization], CREME[noearlystop], CREME[nopreserve] @ table6 p9 l10-11 -- w/o Preserve Loss 0.3469 > CREME_Full 0.3414 on CodeLlama+MBPP C3
    grir(perturbed, model=qwencoder, pop=HumanEval, type=c3, CREME) depends-on lambda @ §6.3 table9 p10 l19-21 p10 l57-63 p10 l11-13 -- rises 32.1 → 33.2 → 35.0 for λ = 0.01, 0.05, 0.1, then 30.3, 32.8, 27.6 for 0.2, 0.5, 1.0: a peak, not a monotone decline; Pass@1 41.4 → 42.2 → 39.6 likewise -- SPECFAIL:OTHER
recommend(lambda(preservation))
  lambda(preservation, CREME) = 0.1 @ §6.3 p10 l11-13 p10 l60-63 -- "a robust trade-off and a strong default"; the argmax of both G-RIR and Pass@1 in Table 9

# ---- RQ4 where the robustness-sensitive layers are
characterize(localization)
  characterize(layer(key-layer))
    layer(key-layer, CREME) depends-on model @ abstract §5.4 fig3 p1 l42-44 p8 l64-66 p9 l54-58 p11 l44-46 -- "vary significantly across models"; both concentrate in the middle-to-deep region
      layer(key-layer, model=codellama, CREME) = 18.93 @ p8 l66-68 -- mean selected layer of 32 (indexed 0–31): "later stages", dispersed
        stat: mean=18.93 sd=10.08
        share(layer, key-layer, model=codellama, layers=28+30, CREME) > 40 % @ fig3 p8 l68-70 p9 l19-29 -- layers 28 and 30 together
      layer(key-layer, model=qwencoder, CREME) = 15.76 @ p8 l70-72 -- mean selected layer of 28: "more centralized", strong concentration at layer 17
        stat: mean=15.76 sd=6.57
        share(layer, key-layer, model=qwencoder, layers=17, CREME) = shown @ fig3 p9 l31-39 -- the layer-17 column dominates every category row of the QwenCoder heatmap; no percentage given
      frequency(layer, key-layer, CREME) = shown @ fig3 p9 l39 p9 l45-53 p9 l72-76 -- non-uniform: "not uniformly distributed across the model but governed by specific layers"
        note: the caption counts "2 datasets × 20 perturbation types" editing cases (p8 l62-63), yet the heatmap frequencies sum to far more than 40 per model, i.e. one count per leave-one-in task; n is not stated
    layer(key-layer, CREME) depends-on perturbation-type @ §5.4 p9 l55-70 p9 l54-58
      layer(key-layer, mode, model=codellama, category=editing, CREME) = 30 vs category=additions @ fig3 p9 l57-61 -- modal layer; additions, deletions and paraphrasing peak at 28
      layer(key-layer, mode, model=qwencoder, category=editing, CREME) = 26 vs category=additions @ fig3 p9 l65-68 -- most other types peak at 17
      because: complexity(perturbation, editing, grammatical) = higher @ p9 l61-65 → processing(semantic, editing) = deeper → layer(key-layer) depends-on perturbation-type
      note: the mechanism is hedged ("suggests", "potentially due to"); no depth measure of "semantic-level processing" is defined

# ---- Clean inputs are preserved (§6.1, Table 7)
preserve(correctness)
  preserve(pass1(clean))
    pass1(clean, CREME) ∈ [-0.22, +0.68] % vs Base @ abstract §6.1 table7 p1 l40-41 p2 l108-110 p9 l59-75 p10 l5-13 -- absolute Δ in percentage points, "within a ±1% margin"; the edited model scored on the full clean dataset after each of 40 sampled edits per configuration
      stat: n=40
      pass1(clean, model=codellama, pop=HumanEval, CREME) = -0.17 % vs Base @ table7 p10 l6 -- 30.43 → 30.25
      pass1(clean, model=codellama, pop=MBPP, CREME) = -0.02 % vs Base @ table7 p10 l7 -- 51.69 → 51.67
      pass1(clean, model=qwencoder, pop=HumanEval, CREME) = +0.68 % vs Base @ table7 p10 l8 -- 45.67 → 46.35
      pass1(clean, model=qwencoder, pop=MBPP, CREME) = -0.22 % vs Base @ table7 p10 l9 -- 63.81 → 63.59
      because: loss(preservation, weight=0.1) = penalises-deviation @ §3.3 p4 l50-60 → hidden-state(clean, key-layer) ≈ unchanged → pass1(clean) ≈ unchanged
      unless: loss(preservation) = removed @ table6 p9 l10 -- the w/o Preserve Loss ablation, though only G-RIR, not clean accuracy, is reported for it
  preserve(pass10(clean))
    pass10(clean, CREME) ∈ [-0.24, +0.72] % vs Base @ table7 p10 l5-9 -- absolute points: 43.90 → 44.62, 67.33 → 67.35, 62.80 → 62.56, 79.10 → 79.58
      stat: n=40

# ---- Cost (§6.2, Table 8; HumanEval+QwenCoder, C3) and edit footprint
bound(cost)
  time(localization, CREME) = 494.5 s @ §6.2 table8 p10 l22-24 p10 l51 -- text: 495 s (8.3 min); the one step no baseline has (DINM 0.2 s); "justified" by the Table 6 ablation
  time(train, CREME) = 5.3 s vs DINM, LoRA, ROME @ table8 p10 l30-32 p10 l48-51 -- "significantly less than DINM (15.8 s)" (no test); LoRA 9.2, ROME 7.59
  time(test, CREME) = 3.0 s vs SelfDenoising, LoRA, ROME, DINM @ table8 p10 l32-34 p10 l47-51 -- "competitive": LoRA 2.8, ROME 3.4, DINM 3.9; "markedly faster" than Self-Denoising 29.4
  time(localization, CREME[lite]) ? @ p10 l35-41 -- proposed variant that searches only layers 28/30 or 17/26: "significantly lowers localization time cost while maintaining effectiveness"; neither is measured
  data(editing, CREME) = 1 prompt-pair @ §1 §3.1 p2 l6-9 p3 l52-56 -- a single (original, perturbed) pair per edit, no ground-truth code
  size(edit, CREME) = 1 matrix @ §3.3 p4 l55-66 -- only the MLP output projection W_V of the key layer is updated; all other parameters frozen
