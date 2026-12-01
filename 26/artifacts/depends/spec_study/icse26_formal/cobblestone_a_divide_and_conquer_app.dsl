paper: cobblestone_a_divide_and_conquer_app
title: Cobblestone: A Divide-and-Conquer Approach for Automating Formal Verification
venue: ICSE 2026
paper-version: arXiv 2410.19940v4
system: Cobblestone
name: system Cobblestone — LLM-based divide-and-conquer proof synthesis for Coq (hammer, whole-proof sampling, fail-safe mode, recursion)
name: term fail-safe — execution mode that localizes proof errors and marks subproofs correct or in progress
name: baseline CoqHammer — SMT-solver-based hammer for Coq [11]; Z3, CVC4, Vampire, E; 20 s prover and 5 s reconstruction timeouts
name: baseline Proverbot9001 — RNN-based neural theorem prover [60]; depth-limited search
name: baseline Tactician — online k-nearest-neighbour tactic selection [37]; 10-minute timeout; cannot run on CoqGym100 (N/A)
name: baseline PALM — LLM-based prover with retrieval augmentation, repair prompts and backtracking [43], on gpt-4-0613
name: baseline Rango — fine-tuned 1.3B-parameter LLM with retrieval of lemmas and proof scripts [70]; runs only on PnVRocqLib100 and BB5100
name: baseline ChainOfThought — gpt-4-0613 prompted 20 times exactly as Cobblestone prompts it; proofs only checked, no further processing
name: baseline LinearRegen — gpt-4-0613 up to 20 times; keeps the succeeding prefix and regenerates from the last successful proof state
name: baseline TacticByTactic — GPT-4 tactic-by-tactic search calling hammer at each step; 20 predictions, depth 20, 3 attempts per step
name: baseline POETRY — fine-tuned LLM that estimates proof points on which to recurse [71]
name: baseline Baldur — fine-tuned LLM that repairs whole Isabelle proofs once from error messages [20]
name: config nohammer — ablation that never calls CoqHammer (Cobblestone-NoHammer, TacticByTactic-NoHammer)
name: config withhammer — the tool's proofs unioned with one CoqHammer call per theorem ("ChainOfThought ∪ CoqHammer", "Cobblestone-NoHammer ∪ CoqHammer")
name: config x1 — PALM run once (3.7K tokens per theorem on CoqGym100)
name: config x15 — PALM run 15 times per dataset to match Cobblestone's token use; the "PALM" row of Figure 7
name: config perfprems — oracle supplies the lemmas the human-written proof uses (Cobblestone-PerfPrems)
name: config perfdecomp — oracle supplies the decomposing prefix of the human-written proof; also has perfprems (Cobblestone-PerfDecomp)
name: config default — fully automatic Cobblestone with no oracle
name: term added-value — theorems X proves that Y does not, divided by the theorems Y proves
name: term proven@k — sum of pass@k over the theorems of a dataset; expected theorems proven with k samples
name: term invocations — one Cobblestone invocation samples the LLM 4 times; max depth 5 and up to 5 invocations, so at most 20 samples
pop: CoqGym100 — 100 theorems sampled at random from CoqGym's test set (26 projects, 12,161 theorems); projects pre-date the GPT-4 cutoff n=100 sampling=random
pop: Wigderson100 — 100 theorems sampled at random from coq-wigderson (174 theorems; first commit March 2022, after the GPT-4 cutoff) n=100 sampling=random
pop: PnVRocqLib100 — 100 theorems sampled at random from PnVRocqLib (810 theorems; first commit August 2024) n=100 sampling=random
pop: BB5100 — 100 theorems sampled at random from coq-bb5 (1,446 theorems; first commit April 2024) n=100 sampling=random
pop: All400 — the union of the four 100-theorem subsets n=400 sampling=random
pop: Unproven — theorems no Cobblestone variant proves (45 in Wigderson100, 42 in CoqGym100), 14 sampled for manual study n=87 sampling=random
family: proving — success-rate, added-value, count, share, wins, localization, proven-at-k
family: cost — price, time, tokens, wins
family: guarantee — soundness, fine-tuning, support
family: technique — technique
family: proofs — length, depth, invocations, share, count, technique
family: leakage — share

novel(technique)
  novel(technique(proof-synthesis, coq)) vs POETRY, PALM, Baldur
    technique(proof-synthesis, coq, divide-and-conquer, Cobblestone) = first vs POETRY, PALM, Baldur @ abstract p1 l25-31 c1 p2 l14-17 c2 §5 p11 l40-41 c2 -- "a novel LLM-based, divide-and-conquer proof-synthesis approach"; a middle ground between whole-proof generation and tactic-by-tactic search; POETRY needs fine-tuning, PALM and Baldur do not recurse (p11 l17-24 c2)
    technique(proof-synthesis, coq, fault-localization, fail-safe, Cobblestone) = first @ p2 l18-19 c2 p5 l74-75 c1 -- "a novel way of executing a proof in the theorem prover"; localizes errors to the most deeply nested subproof (p6 l9-11 c1)
      defines: "fail-safe mode, a method for executing a proof to localize proof errors and separate working and failing parts of a proof"
      share(proof, coq, subproofs, llm-generated) = 43% @ p5 l28-31 c2 -- fail-safe mode relies on proofs having bulleted subproofs; 43% of the proofs from the ChainOfThought run of §3.2 do
      unless: subproofs(proof) = none @ p5 l43-46 c2 -- a proof that is only a prefix cannot be localized below the prefix

propose(guarantee)
  propose(fine-tuning(proof-synthesis, coq))
    fine-tuning(proof-synthesis, coq, Cobblestone) = none vs POETRY @ p2 l44-47 c1 p11 l21-27 c2 -- needs no fine-tuning or training data; changing LLM requires only minor API changes, POETRY needs model weights

provide(guarantee)
  provide(soundness(proof, coq))
    soundness(proof, coq, Cobblestone) ? @ abstract p1 l29-31 c1 -- "a correct proof that is guaranteed to be sound, despite the reliance on unsound LLMs"
      because: check(proof, coq-itp) = every-candidate @ p5 l68-70 c1 → soundness(proof, coq) = guaranteed
  provide(support(llm))
    support(llm, tool-use, Cobblestone) ? @ p8 l34-36 c2 p8 l53-54 c2 -- "works with any LLM that supports tool use"; three LLMs tried
      wins(llm, tool-use, Cobblestone) = 6/6 vs ChainOfThought[withhammer] @ fig8 p8 l35-53 c1 p8 l39-41 c2 -- GPT-4, GPT-3.5-turbo, Claude 3 Opus on CoqGym100 and Wigderson100

improve(proving)
  improve(proving(theorem, coq))
    defines: "The added value of tool X over tool Y is the number of new theorems X proves that Y does not, divided by the number of theorems Y proves"
    defines: "proven@k ... the sum of the pass@k values for each proof in a dataset, and represents the expected number of theorems proven with k samples"
    success-rate(theorem, coq, pop=CoqGym100, Cobblestone) = 48% vs CoqHammer, Proverbot9001, ChainOfThought, LinearRegen @ fig7 p8 l24 c1 p7 l38-39 c2 p2 l65-67 c1 -- RQ1 headline
      because: variation(prompt, context, chain-of-thought) = 4 @ p5 l57-60 c1 → diversity(proof, sample) increasing-in variation @ p5 l53-57 c1 → success-rate(theorem, coq) increasing-in diversity @ p5 l61-64 c1 -- Coq serves as the oracle that picks a correct proof among the samples
      success-rate(theorem, coq, pop=CoqGym100, CoqHammer) = 30% @ fig7 p8 l8 c1 p2 l60 c1 p7 l20-22 c1
    success-rate(theorem, coq, pop=Wigderson100, Cobblestone) = 38% vs CoqHammer, Proverbot9001, ChainOfThought, LinearRegen @ fig7 p8 l24 c1 p7 l38-40 c2 p2 l67 c1
      assume: leakage(pretraining, first-commit=after-cutoff) = none @ §3.1 p6 l55-58 c2 p11 l16-20 c1 -- a project first committed after September 2021 is taken to be absent from GPT-4's pre-training data
      success-rate(theorem, coq, pop=Wigderson100, CoqHammer) = 27% @ fig7 p8 l8 c1 p2 l60 c1
    success-rate(theorem, coq, pop=PnVRocqLib100, Cobblestone) = 44% vs CoqHammer, Proverbot9001, Tactician, ChainOfThought, LinearRegen @ fig7 p8 l24 c1
    success-rate(theorem, coq, pop=BB5100, Cobblestone) = 43% vs CoqHammer, Proverbot9001, Tactician, ChainOfThought, LinearRegen @ fig7 p8 l24 c1
    success-rate(theorem, coq, pop=CoqGym100, Proverbot9001) = 17% @ fig7 p8 l9 c1 p2 l58-59 c1 p7 l21-22 c1
    success-rate(theorem, coq, pop=Wigderson100, Proverbot9001) = 10% @ fig7 p8 l9 c1 p2 l59 c1
    success-rate(theorem, coq, pop=CoqGym100, ChainOfThought) = 25% @ fig7 p8 l13 c1 p2 l61-63 c1
    success-rate(theorem, coq, pop=Wigderson100, ChainOfThought) = 19% @ fig7 p8 l13 c1 p2 l63 c1
    success-rate(theorem, coq, CoqHammer) = 26.6% @ p7 l20-21 c1 -- full CoqGym, from prior work
      artifact: cite [60] = Proverbot9001 19.8% and CoqHammer 26.6% of CoqGym theorems
    success-rate(theorem, coq, hammer, ml) ≈ 33% @ p1 l40-47 c2 -- "only prove one third of the desired properties" on CoqGym, prior ML tools combined with a hammer
      artifact: cite [18] = ML proof synthesis plus hammer proves one third of CoqGym
    wins(theorem, coq, Cobblestone) = 4/4 vs {CoqHammer, Proverbot9001, Tactician} @ fig7 p8 l11 c1 p7 l40-43 c2 abstract p1 l33-34 c1 -- beats the union All non-LLM on every dataset: 48 vs 33, 38 vs 32, 44 vs 35, 43 vs 41
    success-rate(theorem, coq, pop=CoqGym100, {CoqHammer, Proverbot9001, Tactician}) = 33% @ fig7 p8 l11 c1
    success-rate(theorem, coq, pop=BB5100, {CoqHammer, Proverbot9001, Tactician}) = 41% @ fig7 p8 l11 c1
    added-value(theorem, coq, pop=CoqGym100, Cobblestone) = 54.5% vs {CoqHammer, Proverbot9001, Tactician} @ fig7 p8 l11 c1 p7 l43-44 c2
    added-value(theorem, coq, pop=Wigderson100, Cobblestone) = 25.0% vs {CoqHammer, Proverbot9001, Tactician} @ fig7 p8 l11 c1 p7 l45 c2
    added-value(theorem, coq, pop=PnVRocqLib100, Cobblestone) = 40.0% vs {CoqHammer, Proverbot9001, Tactician} @ fig7 p8 l11 c1 p7 l45 c2
    added-value(theorem, coq, pop=BB5100, Cobblestone) = 14.6% vs {CoqHammer, Proverbot9001, Tactician} @ fig7 p8 l11 c1 p7 l46-47 c2
    count(theorem, coq, proven-only, pop=All400, Cobblestone) = 46 vs {CoqHammer, Proverbot9001, Tactician} @ p7 l47-52 c2 -- All non-LLM proves 14 Cobblestone cannot; both prove 127
      because: induction(hammer) = unsupported @ p3 l115-116 c2 p11 l44-46 c1 → count(theorem, coq, proven-only) increasing-in induction -- hammers cannot use induction, a key step in many Coq proofs
    count(theorem, coq, proven-only, pop=All400, {CoqHammer, Proverbot9001, Tactician}) = 14 vs Cobblestone @ p7 l50-52 c2
    wins(theorem, coq, Cobblestone) = 4/4 vs ChainOfThought, LinearRegen @ fig7 p8 l13-14 c1 p7 l64-66 c2 -- 48/25/31, 38/19/21, 44/25/33, 43/31/22
    added-value(theorem, coq, Cobblestone) ≤ 100.0% vs ChainOfThought @ fig7 p8 l13 c1 p7 l66-68 c2 -- "up to"; maximum on Wigderson100
    added-value(theorem, coq, Cobblestone) ≤ 104.8% vs LinearRegen @ fig7 p8 l14 c1 p7 l68 c2 -- "up to"; maximum on Wigderson100
    wins(theorem, coq, Cobblestone) = 3/4 vs PALM[x15] @ fig7 p8 l17 c1 p7 l83-86 c2 abstract p1 l34-36 c1 -- "on many benchmarks, outperforms them"; loses on CoqGym100 (48 vs 52)
    success-rate(theorem, coq, pop=CoqGym100, PALM[x15]) = 52% @ fig7 p8 l17 c1
    success-rate(theorem, coq, pop=Wigderson100, Cobblestone) = +8 points vs PALM[x15] @ fig7 p8 l17 c1 p7 l85-87 c2 -- 38 vs 30
    success-rate(theorem, coq, pop=PnVRocqLib100, Cobblestone) = +9 points vs PALM[x15] @ fig7 p8 l17 c1 p7 l85-87 c2 -- 44 vs 35
    success-rate(theorem, coq, pop=BB5100, Cobblestone) = +2 points vs PALM[x15] @ fig7 p8 l17 c1 p7 l85-87 c2 -- 43 vs 41
    wins(theorem, coq, Cobblestone) = 4/4 vs PALM[x1] @ fig7 p8 l16 c1 p7 l83-84 c2 -- 48/34, 38/16, 44/16, 43/23
    count(theorem, coq, proven-only, pop=All400, Cobblestone) = 47 vs PALM[x15] @ p8 l59-61 c1 -- PALM alone proves 32; both prove 126
      ~ because: retrieval(palm) = rag @ p8 l67-69 c1 → count(theorem, coq, proven-only) depends-on retrieval -- "Cobblestone may benefit from techniques such as PALM's retrieval augmentation"
    count(theorem, coq, proven-only, pop=All400, PALM[x15]) = 32 vs Cobblestone @ p8 l60-61 c1
    count(theorem, coq, proven-both, pop=All400, {Cobblestone, PALM}) = 126 @ p8 l60-61 c1 -- the overlap (intersection) of the two tools; the same {…} form means the union in the Figure 7 rows; also 127 with All non-LLM, 55 with Rango -- SPECFAIL:NO-SUBJECT
    success-rate(theorem, coq, pop=BB5100, Cobblestone) = 43% vs Rango @ fig7 p8 l20-24 c1 p8 l70-71 c1 -- "the same number of theorems as Rango"
      success-rate(theorem, coq, pop=BB5100, Rango) = 43% @ fig7 p8 l20 c1
    success-rate(theorem, coq, pop=PnVRocqLib100, Cobblestone) = 44% vs Rango @ fig7 p8 l20-24 c1 p8 l70-71 c1 -- "significantly more"; no test
      success-rate(theorem, coq, pop=PnVRocqLib100, Rango) = 30% @ fig7 p8 l20 c1
    success-rate(theorem, coq, pop=BB5100, {Rango, Cobblestone}) = 54% @ fig7 p8 l22 c1 p8 l25-27 c2 -- union beats either tool alone
    success-rate(theorem, coq, pop=PnVRocqLib100, {Rango, Cobblestone}) = 47% @ fig7 p8 l22 c1 p8 l26-27 c2
    ! count(theorem, coq, proven-only, pop=All400, Cobblestone) = 28 vs Rango @ p8 l27-29 c2 -- Rango alone 15, overlap 55; but Figure 7 gives Cobblestone 44+43=87 (not 28+55=83), Rango 30+43=73 (not 70), union 47+54=101 (not 98)
    success-rate(theorem, coq, pop=CoqGym100, {PALM, Cobblestone}) = 61% @ fig7 p8 l18 c1
    success-rate(theorem, coq, pop=CoqGym100, {CoqHammer, Proverbot9001, Tactician, ChainOfThought, LinearRegen, PALM, Rango, Cobblestone}) = 63% @ fig7 p8 l25 c1 -- All Together; 48, 59, 61 on the other three
    success-rate(theorem, coq, Cobblestone) depends-on llm @ p8 l40-45 c2 fig8 p8 l33-53 c1 -- "LLM choice can affect performance relative to GPT-4"
      success-rate(theorem, coq, llm=gpt35, pop=CoqGym100, Cobblestone) = 37% vs llm=gpt4 @ fig8 p8 l43 c1 p8 l42-44 c2 -- GPT-3.5-turbo underperforms (gpt4 48%)
      success-rate(theorem, coq, llm=gpt35, pop=Wigderson100, Cobblestone) = 33% vs llm=gpt4 @ fig8 p8 l53 c1 -- gpt4 38%
      success-rate(theorem, coq, llm=claude3, pop=CoqGym100, Cobblestone) = 49% vs llm=gpt4 @ fig8 p8 l43 c1 p8 l44-45 c2 -- "mixed results in Cobblestone"
      success-rate(theorem, coq, llm=claude3, pop=Wigderson100, Cobblestone) = 32% vs llm=gpt4 @ fig8 p8 l53 c1 -- gpt4 38%
    success-rate(theorem, coq, ChainOfThought) depends-on llm @ p8 l42-45 c2 fig8 p8 l39 c1 p8 l49 c1
      success-rate(theorem, coq, llm=gpt35, pop=CoqGym100, ChainOfThought) = 13% vs llm=gpt4 @ fig8 p8 l39 c1 -- gpt4 25%
      success-rate(theorem, coq, llm=claude3, pop=CoqGym100, ChainOfThought) = 28% vs llm=gpt4 @ fig8 p8 l39 c1 p8 l44-45 c2 -- "Claude 3 Opus overperforms in ChainOfThought"; Wigderson100 22% vs 19%

bound(cost)
  bound(cost(theorem, coq))
    price(theorem, coq, Cobblestone) = 1.25 USD @ abstract p1 l36-37 c1 -- average per run; the mean of CoqGym100 and Wigderson100
      price(theorem, coq, pop=CoqGym100, Cobblestone) = 1.46 USD @ p7 l54-55 c2
      price(theorem, coq, pop=Wigderson100, Cobblestone) = 1.03 USD @ p7 l58-60 c2
      price(theorem, coq, successful, pop=CoqGym100, Cobblestone) = 0.23 USD @ p7 l56 c2
      price(theorem, coq, successful, pop=Wigderson100, Cobblestone) = 0.15 USD @ p7 l61-62 c2
    time(theorem, coq, Cobblestone) = 14.7 min @ abstract p1 l37 c1 -- average per run
      time(theorem, coq, pop=CoqGym100, Cobblestone) = 15.32 min @ p7 l54-56 c2
      time(theorem, coq, pop=Wigderson100, Cobblestone) = 14.21 min @ p7 l60 c2
      time(theorem, coq, successful, pop=CoqGym100, Cobblestone) = 2.54 min @ p7 l58 c2
      time(theorem, coq, successful, pop=Wigderson100, Cobblestone) = 3.66 min @ p7 l62 c2
  reduce(cost(theorem, coq))
    wins(tokens, theorem, coq, Cobblestone) = 4/4 vs LinearRegen @ p7 l69-78 c2 -- "more token-efficient than LinearRegen"
    tokens(theorem, coq, pop=CoqGym100, Cobblestone) = 59.3K vs LinearRegen @ p7 l72-74 c2
      tokens(theorem, coq, pop=CoqGym100, LinearRegen) = 99.3K @ p7 l74 c2
    tokens(theorem, coq, pop=Wigderson100, Cobblestone) = 42.0K vs LinearRegen @ p7 l74 c2
      tokens(theorem, coq, pop=Wigderson100, LinearRegen) = 72.3K @ p7 l74 c2
    tokens(theorem, coq, pop=PnVRocqLib100, Cobblestone) = 51.8K vs LinearRegen, PALM[x15] @ p7 l76 c2 p8 l64-66 c1
      tokens(theorem, coq, pop=PnVRocqLib100, LinearRegen) = 83.7K @ p7 l76 c2
    tokens(theorem, coq, pop=BB5100, Cobblestone) = 47.8K vs LinearRegen, PALM[x15] @ p7 l78 c2 p8 l66-67 c1
      tokens(theorem, coq, pop=BB5100, LinearRegen) = 80.6K @ p7 l78 c2
    tokens(theorem, coq, pop=CoqGym100, Cobblestone) ≈ tokens(theorem, coq, pop=CoqGym100, PALM[x15]) @ p8 l62-64 c1 -- "a similar number of tokens": 59.3K vs 58.1K; Wigderson100 42.0K vs 41.8K
    tokens(theorem, coq, pop=PnVRocqLib100, PALM[x15]) = 62.0K @ p8 l65-66 c1 -- Cobblestone uses fewer (51.8K)
    ! tokens(theorem, coq, pop=BB5100, PALM[x15]) = 40.7K @ p8 l66-67 c1 -- Cobblestone uses more on BB5100 (47.8K)
    tokens(theorem, coq, pop=CoqGym100, PALM[x1]) = 3.7K @ p7 l37-41 c1 -- 15 times less than Cobblestone's 59K, hence PALM is run 15 times
    tokens(theorem, coq, Rango) ? vs Cobblestone @ p8 l31-33 c2 p11 l27-29 c1 -- "not straightforward to compare": 1.3B-parameter model, different tokenizer

characterize(cost)
  characterize(cost(evaluation, llm))
    price(evaluation, llm) > 8K USD @ p6 l64-66 c2 -- LLM usage for the whole evaluation including ablations; why subsets of 100 theorems are used

improve(proving)
  improve(proving(theorem, coq, hammer))
    success-rate(theorem, coq, hammer, pop=CoqGym100, Cobblestone) = 48% vs Cobblestone[nohammer], Cobblestone[nohammer,withhammer] @ fig9 p8 l17 c2 p8 l59-61 c2 -- RQ2: "CoqHammer plays an important role"
      because: size(goal, decomposed) < size(goal, original) @ p2 l40-41 c1 → success-rate(hammer, goal) decreasing-in goal-size @ p2 l42-44 c1 → success-rate(theorem, coq, hammer) increasing-in decomposition
      because: hammer(proof-in-progress, admit) = replaced @ §2.3 p4 l49-53 c2 → share(goal, hammer-attempted) increasing-in recursion → success-rate(theorem, coq, hammer) increasing-in recursion @ p4 l54-56 c2
      success-rate(theorem, coq, hammer, pop=CoqGym100, Cobblestone[nohammer]) = 25% @ fig9 p8 l14 c2 p8 l60-61 c2
    success-rate(theorem, coq, hammer, pop=Wigderson100, Cobblestone) = 38% vs Cobblestone[nohammer], Cobblestone[nohammer,withhammer] @ fig9 p8 l17 c2 p8 l62 c2
      success-rate(theorem, coq, hammer, pop=Wigderson100, Cobblestone[nohammer]) = 16% @ fig9 p8 l14 c2 p8 l62 c2
    added-value(theorem, coq, hammer, pop=CoqGym100, Cobblestone) = 96.0% vs Cobblestone[nohammer] @ fig9 p8 l17 c2 p8 l62-63 c2
    added-value(theorem, coq, hammer, pop=Wigderson100, Cobblestone) = 137.5% vs Cobblestone[nohammer] @ fig9 p8 l17 c2 p8 l62-63 c2
    success-rate(theorem, coq, hammer, pop=CoqGym100, Cobblestone[nohammer,withhammer]) = 38% @ fig9 p8 l15 c2 p8 l68-71 c2 -- the simpler union, beaten by Cobblestone
    success-rate(theorem, coq, hammer, pop=Wigderson100, Cobblestone[nohammer,withhammer]) = 30% @ fig9 p8 l15 c2
    added-value(theorem, coq, hammer, pop=CoqGym100, Cobblestone[nohammer,withhammer]) = 52.0% vs Cobblestone[nohammer] @ fig9 p8 l15 c2 p9 l47-48 c1 -- vs Cobblestone's 96.0%
    added-value(theorem, coq, hammer, pop=Wigderson100, Cobblestone[nohammer,withhammer]) = 87.5% vs Cobblestone[nohammer] @ fig9 p8 l15 c2 p9 l48-49 c1 -- vs Cobblestone's 137.5%
    success-rate(theorem, coq, hammer, pop=CoqGym100, ChainOfThought[withhammer]) = 37% vs ChainOfThought @ fig9 p8 l11 c2 -- "Even running CoqHammer once improves ChainOfThought's success rate"; added value 48.0%
      success-rate(theorem, coq, hammer, pop=CoqGym100, ChainOfThought) = 25% @ fig9 p8 l10 c2
    ! success-rate(theorem, coq, hammer, pop=CoqGym100, ChainOfThought[withhammer]) = 36% vs ChainOfThought @ p8 l64-66 c2 -- text says "from 22% to 36%"; Figures 7, 8 and 9 give 25% to 37%
    success-rate(theorem, coq, hammer, pop=Wigderson100, ChainOfThought[withhammer]) = 31% vs ChainOfThought @ fig9 p8 l11 c2 -- added value 63.2%
      success-rate(theorem, coq, hammer, pop=Wigderson100, ChainOfThought) = 19% @ fig9 p8 l10 c2
    ! success-rate(theorem, coq, hammer, pop=Wigderson100, ChainOfThought) = 17% @ p8 l66 c2 -- text says "from 17% to 31%"; Figures 7, 8 and 9 give 19%
    wins(theorem, coq, hammer, Cobblestone) = 2/2 vs ChainOfThought[withhammer] @ fig9 p8 l11-17 c2 p8 l66-67 c2 -- 48 vs 37, 38 vs 31
    added-value(theorem, coq, hammer, pop=CoqGym100, Cobblestone[nohammer]) = 7.7% vs {CoqHammer, ChainOfThought, Proverbot9001, Tactician} @ fig10 p9 l12 c1 p9 l54-55 c1 -- RA2 "Even without CoqHammer, Cobblestone proves theorems other methods cannot"
    ! added-value(theorem, coq, hammer, pop=Wigderson100, Cobblestone[nohammer]) = 0.0% vs {CoqHammer, ChainOfThought, Proverbot9001, Tactician} @ fig10 p9 l12 c1 -- no theorem beyond All Prior Together on Wigderson100, against RA2's "Even without CoqHammer"

  improve(proving(theorem, coq, search))
    success-rate(theorem, coq, search, pop=CoqGym100, Cobblestone) = 48% vs TacticByTactic @ fig10 p9 l14 c1 p9 l32-33 c2 -- RQ3: whole-proof completions beat tactic-by-tactic search with the same number of samples
      success-rate(theorem, coq, search, pop=CoqGym100, TacticByTactic) = 40% @ fig10 p9 l13 c1 p9 l29-31 c2
    success-rate(theorem, coq, search, pop=Wigderson100, Cobblestone) = 38% vs TacticByTactic @ fig10 p9 l14 c1
      success-rate(theorem, coq, search, pop=Wigderson100, TacticByTactic) = 33% @ fig10 p9 l13 c1 p9 l29-31 c2
    added-value(theorem, coq, search, pop=CoqGym100, Cobblestone) = 30.8% vs {CoqHammer, ChainOfThought, Proverbot9001, Tactician} @ fig10 p9 l14 c1 -- TacticByTactic adds 20.5%
    added-value(theorem, coq, search, pop=Wigderson100, Cobblestone) = 17.6% vs {CoqHammer, ChainOfThought, Proverbot9001, Tactician} @ fig10 p9 l14 c1 -- TacticByTactic adds 11.8%
    success-rate(theorem, coq, search, pop=CoqGym100, {CoqHammer, ChainOfThought, Proverbot9001, Tactician}) = 39% @ fig10 p9 l10 c1 -- All Prior Together; 34% on Wigderson100
    success-rate(theorem, coq, search, pop=Wigderson100, TacticByTactic[nohammer]) = 8% @ fig10 p9 l11 c1 p9 l21-23 c2 -- "underperforms all prior tools"; 11% on CoqGym100
    wins(theorem, coq, search, TacticByTactic) = 2/2 vs Cobblestone[nohammer] @ fig10 p9 l12-13 c1 p9 l31-32 c2 -- 33 vs 16, 40 vs 25
    count(theorem, coq, search, samples=4, Cobblestone) > proven-at-k(theorem, coq, search, samples=20, ChainOfThought[withhammer]) @ fig11 p9 l43-45 c1 p9 l46-48 c2 -- a single invocation beats CoqHammer plus 20 ChainOfThought samples (proven@k); values only in the figure
      because: localization(error, fail-safe) = deepest-subproof @ §2.5 p6 l9-11 c1 → hammer(subgoal, proof-in-progress) = applied @ §2.3 p4 l47-56 c2 → count(theorem, coq, search) increasing-in localization @ p9 l48-49 c2
    count(theorem, coq, search, invocations=1, pop=CoqGym100, Cobblestone) = 44/48 @ p9 l55-57 c2 -- 91.6% of proven theorems need no recursion; recursion adds 4
      ! share(theorem, coq, search, recursion, pop=CoqGym100, Cobblestone) = 9.4% @ p9 l57 c2 -- the 4 recursive proofs; 4 of 48 is 8.3% (4 of 44 is 9.1%)
    count(theorem, coq, search, invocations=1, pop=Wigderson100, Cobblestone) = 31/38 @ p9 l58-59 c2 -- 81%; recursion adds 7
      share(theorem, coq, search, recursion, pop=Wigderson100, Cobblestone) = 19% @ p9 l58-59 c2
        ~ because: leakage(pretraining, pop=CoqGym100) = possible @ p9 l59-60 c2 p6 l52-54 c2 → share(sample, close-enough) increasing-in leakage @ p9 l60-62 c2 → share(theorem, coq, search, recursion) decreasing-in leakage -- "One possible explanation": recursion matters less on CoqGym100
    ~ success-rate(theorem, coq, search, temperature=1, pop=Wigderson100, Cobblestone) = 38% vs temperature=0 @ fig12 p9 l7-8 c2 p10 l18-19 c1 -- "A temperature of 1 may improve performance"; added value 25.0%
      success-rate(theorem, coq, search, temperature=0, pop=Wigderson100, Cobblestone) = 32% @ fig12 p9 l7 c2
      because: temperature(sampling) = 1.0 @ p9 l63-66 c2 → diversity(proof, sample) increasing-in temperature → success-rate(theorem, coq, search) increasing-in temperature
    success-rate(theorem, coq, search, pop=CoqGym100, Cobblestone) independent-of temperature @ fig12 p9 l7-8 c2 p10 l19-20 c1 -- 48% at temperature 0 and at 1; "does not harm performance"
    success-rate(theorem, coq, search, temperature=0, pop=CoqGym100, ChainOfThought) = 10% vs temperature=1 @ fig12 p9 l5-6 c2 p9 l69-71 c2 -- ChainOfThought-temp0 proves a subset of ChainOfThought's theorems (25%); Wigderson100 9% vs 19%

  improve(proving(theorem, coq, oracle))
    success-rate(theorem, coq, oracle, pop=Wigderson100, Cobblestone[perfprems]) = 43% vs Cobblestone @ fig13 p10 l6 c1 p10 l49-50 c1 -- RQ4: "outperforms Cobblestone on both datasets"; added value 21.1%
      artifact: oracle human-written-proofs (producers=? kind=human-proof; lemmas the human-written proof uses)
    success-rate(theorem, coq, oracle, pop=CoqGym100, Cobblestone[perfprems]) = 50% vs Cobblestone @ fig13 p10 l6 c1 -- added value 12.5% (Cobblestone 48%)
    success-rate(theorem, coq, oracle, pop=Wigderson100, Cobblestone[perfprems,perfdecomp]) = 52% vs Cobblestone @ fig13 p10 l7 c1 p10 l50-51 c1 -- "sometimes does even better"; added value 42.1%
      artifact: oracle human-written-proofs (producers=? kind=human-proof; decomposing prefix of the human-written proof)
    ! success-rate(theorem, coq, oracle, pop=CoqGym100, Cobblestone[perfprems,perfdecomp]) = 47% vs Cobblestone @ fig13 p10 l7 c1 p10 l55-56 c1 -- below Cobblestone's 48% yet added value 14.6%: "does not always result in more theorems proven"
    success-rate(theorem, coq, oracle, pop=CoqGym100, Cobblestone[default,perfprems,perfdecomp]) = 58% vs Cobblestone @ fig13 p10 l8 c1 abstract p1 l39-40 c1 p2 l9-12 c2 -- union of all 3 Cobblestone versions; abstract "up to 58%"; added value 20.8% -- SPECFAIL:NO-SUBJECT
      unless: interaction(oracle, human) = real @ §3.7 p11 l30-37 c1 -- oracles with human-written proofs only proxy a human; no user study, no noisy input
    success-rate(theorem, coq, oracle, pop=Wigderson100, Cobblestone[default,perfprems,perfdecomp]) = 55% vs Cobblestone @ fig13 p10 l8 c1 p2 l11-12 c2 -- union of all 3 versions; added value 44.7% -- SPECFAIL:NO-SUBJECT
    ! success-rate(theorem, coq, oracle, pop=CoqGym100, Cobblestone[default,perfprems,perfdecomp]) = 55% @ p10 l53-54 c1 -- text: "55% of CoqGym100 and 58% of Wigderson100"; Figure 13 and §1 give 58% and 55% -- SPECFAIL:NO-SUBJECT
    count(theorem, coq, oracle, proven-only, pop=CoqGym100, Cobblestone[default,perfprems]) = 6 vs Cobblestone[perfprems,perfdecomp] @ p10 l56-58 c1 -- Cobblestone-PerfPrems and Cobblestone together; 3 on Wigderson100; "some complementarity" -- SPECFAIL:NO-SUBJECT
      ~ because: information(oracle, run) = different → count(theorem, coq, oracle, proven-only) increasing-in information-kinds @ p10 l58-60 c1 -- "running Cobblestone several times, with different kinds of information in each run, may improve performance"
    count(theorem, coq, oracle, proven-only, pop=All400, Cobblestone[perfprems,perfdecomp]) = 26 vs Cobblestone @ p10 l38-40 c2 -- PerfPrems and PerfDecomp together; 10 in CoqGym100, 16 in Wigderson100 -- SPECFAIL:NO-SUBJECT
    ~ success-rate(theorem, coq, oracle, premise-selection, Cobblestone) ? vs Cobblestone @ p11 l10-12 c2 -- "could benefit from a premise selection or a proof-script selection model in the same way it benefits from perfect premises"

characterize(proofs)
  characterize(proofs(synthesized, coq))
    length(synthesized, coq, tactics, Cobblestone) ∈ [1, 24] tactics @ p10 l20-22 c2 -- RQ5; shortest is a single CoqHammer call
    length(synthesized, coq, tactics, multi-tactic, Cobblestone) = 8.3 tactics @ p10 l22-23 c2
      stat: mean=8.3
    depth(synthesized, coq, bullets, Cobblestone) ∈ [1, 4] @ p10 l23-24 c2 -- 1 is no bullets, 4 is three bullet levels
    invocations(synthesized, coq, hammer-or-llm, Cobblestone) ∈ [1, 9] @ p10 l24-25 c2 -- distinct CoqHammer invocations or LLM samples per proof
    length(synthesized, coq, prefix, decomposing, Cobblestone) ∈ [1, 4] tactics @ p10 l25-27 c2
      stat: mean=1.6
    share(synthesized, coq, prefix, decomposing, tactic=split, Cobblestone) = 41% @ p10 l27-28 c2 -- induction 36%, destruct 18%, apply 14%; the four shares sum to 109%
    share(synthesized, coq, decomposed, Cobblestone) = often @ p11 l7-9 c1 -- RA5 "often successfully leverage its divide and conquer approach"; no count given
    share(synthesized, coq, shorter-than-human, Cobblestone) = some @ p11 l7-8 c1 -- RA5 "sometimes shorter than their human-written counterparts"; §3.6 gives no count
    technique(synthesized, coq, custom-tactics=none, Cobblestone[perfprems]) = shown @ p10 l40-43 c2 -- human proof relies on custom Ltac tactics; Cobblestone-PerfPrems' proof uses none
    technique(synthesized, coq, assert-proposition, Cobblestone) = shown @ p10 l43-44 c2 -- Cobblestone asserts a helper proposition (Mcardinal_Scardinal)
characterize(proving)
  characterize(proving(theorem, coq, domain))
    success-rate(theorem, coq, domain=math, pop=CoqGym100, Cobblestone) = 61.1% vs domain=software @ p10 l31-34 c2 -- 36 mathematical theorems from 12 projects
      success-rate(theorem, coq, domain=software, pop=CoqGym100, Cobblestone) = 40.6% @ p10 l33-34 c2 -- 64 software theorems from 8 projects
    success-rate(theorem, coq, domain=math, pop=All400, n=236, Cobblestone) = 46.2% vs domain=software @ p10 l35-37 c2
      success-rate(theorem, coq, domain=software, pop=All400, n=164, Cobblestone) = 39.0% @ p10 l36-37 c2
characterize(proofs)
  characterize(proofs(unproven, coq))
    count(unproven, coq, pop=Wigderson100, Cobblestone) = 45 @ p10 l45-47 c2 -- unproven by Cobblestone and all its oracle variants; 42 in CoqGym100
    length(unproven, coq, human-proof, tactics, pop=Unproven, n=14) ≥ 20 tactics @ p10 l49-52 c2 -- for 5 of the 14 sampled; Cobblestone's average proof is 10 tactics
      share(unproven, coq, human-proof, twenty-plus-tactics, pop=Unproven, n=14) = 5/14 @ p10 l51-52 c2
    count(unproven, coq, no-decomposition, Cobblestone) = shown @ p10 l52-58 c2 -- request_VoteReply_term_sanity_client_request: unfold and apply each help, none decomposes the goal
      because: decomposition(goal, human-proof) = absent @ p10 l54-56 c2 → recursion(subgoal) = unavailable @ p10 l57-58 c2 → count(unproven, coq, no-decomposition) increasing-in whole-proof-difficulty
      ~ unless: progress(partial, non-splitting) = used @ p10 l58 c2 p11 l4-5 c1 -- "may allow Cobblestone to prove such theorems"

reduce(leakage)
  reduce(leakage(pretraining, evaluation))
    share(pretraining, evaluation, post-cutoff, pop=All400) = 300/400 @ p7 l7-8 c1 §3.7 p11 l16-20 c1 -- Wigderson100, PnVRocqLib100 and BB5100 post-date GPT-4's September 2021 pre-training cutoff
      assume: leakage(pretraining, first-commit=after-cutoff) = none @ p6 l55-58 c2 -- first-commit date stands in for absence from pre-training data
