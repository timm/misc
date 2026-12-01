paper: order_matters_an_empirical_study_on
title: Order Matters! An Empirical Study on Large Language Models' Input Order Bias in Software Fault Localization
venue: ICSE 2026, Rio de Janeiro (icse26_ai4se set; empirical bias study, input order)
paper-version: arXiv 2412.18750v4 (26 Sep 2025), 12 pp., two-column, ACM camera-ready layout (DOI 10.1145/3744916.3764524); loci are pdftotext -layout lines of this PDF, c1/c2 the column
family: bias — gap, leakage
family: dispersion — sd, spread
family: cost — tokens, prompts, latency
family: practice — ordering, segmentation
family: mechanism — reasoning
pop: Defects4J — Defects4J v2.0.0 faults from 13 Java projects, 490K LoC, 15,302 tests, 901 fault-triggering tests (Table 1) n=501
pop: BugsInPy — BugsInPy faults from 11 Python projects, 286.6K LoC, 8,078 tests, 249 fault-triggering tests (Table 1) n=207
name: system GPT4oMini — OpenAI gpt-4o-mini-2024-07-18 (128K context), temperature 0, LangChain v0.2; used in all four RQs
name: system DeepseekChat — DeepSeek deepseek-chat (DeepSeek-V3, 64K context), temperature 0; RQ1 only
name: baseline DepGraph — DepGraph [26], GNN-based supervised FL, run standalone without an LLM
name: baseline Ochiai — Ochiai SBFL [3, 30], run standalone without an LLM
name: baseline PriorNLP — prior order-bias studies on deductive and mathematical reasoning [7, 33]; what the novelty claim is made against
name: config depgraph — covered methods ordered by DepGraph's ranking (learning-based ordering)
name: config bfs — ordered by breadth-first traversal of the failing test's call graph (structure-based)
name: config dfs — ordered by depth-first traversal of the call graph (structure-based)
name: config ochiai — ordered by Ochiai suspiciousness aggregated from statement level (statistical-based)
name: config loc — ordered by lines of code, descending (metric-based)
name: term order — order=perfect (τ=1: ground-truth faulty methods first, then call-graph order), modperfect (τ=0.5), random (τ=0), modinverted (τ=−0.5), worst (τ=−1: faulty methods last); Kendall τ against the perfect order
name: term tau — Kendall Tau of the presented method order against the perfect order, in [−1, 1]
name: term segment — segment=S: the N covered methods split into ⌈N/S⌉ contiguous segments of at most S, ranked iteratively with the previous segment's ranking passed forward (RQ2, RQ3)
name: term gap — order bias measured as Top-K accuracy under order=perfect minus order=worst, in percentage points (pp)
name: term leakage — data-leakage proxy: relative Top-1 drop after renaming every method of the systems under test with GPT-4o-mini-generated meaningful names (RQ3)
name: term names — names=original / names=renamed (RQ3)
name: term topk — Top-N accuracy: share of faults with at least one faulty method ranked in the top N, N ∈ {1, 3, 5, 10}
note: The paper reports no statistical test; "significant"/"significantly" is informal throughout. RQ1 numbers are means of three runs (p7 l14-16). RQ2 uses gpt-4o-mini on both benchmarks; RQ3 and RQ4 use gpt-4o-mini on Defects4J only.
note: Percent values: Top-K accuracies are % of faults; differences between orders or strategies are written in percentage points (pp); the RQ3 renaming drop is a relative % (25/278 = 9%).

# ---- Novelty
novel(bias(order, fl, llm))
  bias(order, fl, llm, {GPT4oMini, DeepseekChat}) = shown vs PriorNLP @ §2.3 p3 l45-50 c1 -- "to the best of our knowledge, this study is the first to investigate the impact of input ordering on LLM-based fault localization"; prior order-bias results are on deductive and mathematical reasoning [7, 33]

# ---- RQ1: does input order change LLM fault-localization accuracy?
explain(quality)
  explain(accuracy(fl))
    accuracy(fl, {GPT4oMini, DeepseekChat}) depends-on order @ abstract §4 fig4 p1 l33-36 p2 l17-24 p6 l34-36 c1 p7 l10-12 c1 -- RQ1 headline: "LLMs exhibit a bias toward the initial input order, achieving higher accuracy at Top-1 for Perfect-Order compared to Worst-Order across both models and benchmarks"
      because: weight(tokens, position) decreasing-in position @ §1 p1 l61-62 c2 §4 p5 l52-54 c2 → accuracy(fl) depends-on order
      accuracy(fl, top1, pop=Defects4J, order=worst, {GPT4oMini, DeepseekChat}) ≈ -40 pp vs order=perfect @ §4 p7 l55-58 c1 -- RQ1 summary box: "the Top-1 accuracy of both models decreases by nearly 40% when the method list is reversed"
      accuracy(fl, top1, pop=Defects4J, GPT4oMini) increasing-in tau @ fig4 p6 l17-22 c2 -- "As Kendall Tau decreases, the accuracy declines further ... despite the code context remaining identical, except for the code order"
        accuracy(fl, top1, pop=Defects4J, order=perfect, GPT4oMini) = 57.4 % @ fig4 p6 l17-18 c2 abstract p1 l33-34 p2 l46-48 -- 57% in the abstract and contribution 1
        accuracy(fl, top1, pop=Defects4J, order=modperfect, GPT4oMini) = 26.1 % @ p6 l19-20 c2 -- "Δ 31.1%" below Perfect-Order
        accuracy(fl, top1, pop=Defects4J, order=worst, GPT4oMini) = 19.4 % @ fig4 p6 l20-22 c2 abstract p1 l34 p2 l48-49 -- "20%" in the abstract and contribution 1
          accuracy(fl, top1, pop=Defects4J, order=worst, GPT4oMini) = -38 pp vs order=perfect @ p7 l36-37 c1 -- "38% decline" on the full dataset
      accuracy(fl, top1, pop=BugsInPy, GPT4oMini) increasing-in tau @ fig4 p6 l23-26 c2 p7 l8-10 c1 -- "gradual decline in their performance as the order shifts from Perfect-Order to Worst-Order"
        accuracy(fl, top1, pop=BugsInPy, order=perfect, GPT4oMini) ≈ 33 % @ fig4 p6 l24-25 c2 p2 l21-22 p2 l49-50 -- "approximately 33%"
          ! accuracy(fl, top1, pop=BugsInPy, order=perfect, GPT4oMini) = 38 % @ abstract p1 l34-35 -- the abstract prints 38%; the introduction, contribution 1 and RQ1 text print 33%
        accuracy(fl, top1, pop=BugsInPy, order=worst, GPT4oMini) = 2.6 % @ fig4 p6 l25-26 c2 abstract p1 l35-36 p2 l22 -- "nearly 3%"
      accuracy(fl, top1, order=worst, DeepseekChat) = shown vs order=perfect @ fig4 p6 l26-28 c2 p2 l23-24 -- "the decline in Top-1 performance from Perfect-Order to Worst-Order followed a similar pattern for the deepseek-chat model across both benchmarks"; numbers only in fig4b and fig4d
      accuracy(fl, top3, pop=Defects4J, GPT4oMini) increasing-in tau @ fig4 p6 l32-36 c2 -- "This trend persists across all other Top-K metrics"
        accuracy(fl, top3, pop=Defects4J, order=perfect, GPT4oMini) = 70.9 % @ p6 l33 c2
        accuracy(fl, top3, pop=Defects4J, order=modperfect, GPT4oMini) = 38.6 % @ p6 l34 c2
        accuracy(fl, top3, pop=Defects4J, order=random, GPT4oMini) ≈ 33 % @ p6 l34-35 c2 -- "stabilizes to 33% for both Random-Order and Moderately Inverted-Order"
        accuracy(fl, top3, pop=Defects4J, order=modinverted, GPT4oMini) ≈ 33 % @ p6 l34-35 c2
        accuracy(fl, top3, pop=Defects4J, order=worst, GPT4oMini) = 26.3 % @ p6 l36 c2
      accuracy(fl, top5, pop=Defects4J, order=perfect, GPT4oMini) = 78 % @ fig4 p6 l37 c2 p7 l4 c1
        accuracy(fl, top5, pop=Defects4J, order=worst, GPT4oMini) = 30.5 % @ p7 l4-5 c1 -- "lowest fault detection"
      accuracy(fl, top10, pop=Defects4J, order=perfect, GPT4oMini) = 86 % @ fig4 p6 l37 c2 p7 l4 c1
        accuracy(fl, top10, pop=Defects4J, order=worst, GPT4oMini) = 35.2 % @ p7 l4-5 c1
      accuracy(fl, topk, pop=BugsInPy, order=worst, {GPT4oMini, DeepseekChat}) = shown vs order=perfect @ fig4 p7 l5-10 c1 -- "Similar decrease in performance ... in the Top-3, Top-5, and Top-10 categories in the Python-based benchmark BugsInPy"; Figure 4 (c) and (d) only

# ---- RQ1: the authors' reading of the bias
characterize(reasoning(code, llm))
  reasoning(code, llm, {GPT4oMini, DeepseekChat}) ? @ §4 p6 l28-31 c2 -- "These results highlight key limitations in how LLMs process code, suggesting they may rely more on surface-level patterns than on a deep understanding of code semantics"; asserted from the order effect, not measured

# ---- RQ1: consistency and stability of the bias
characterize(dispersion(accuracy, fl))
  sd(accuracy, fl, topk, runs=3, GPT4oMini) ∈ [0, 5.66] methods @ §4 p7 l13-25 c1 -- "The low variability in standard deviation across multiple runs suggests consistent order bias"; three runs averaged; the highest STDEV of 5.5 at Top-10 means "only five methods changing position across runs"
    stat: n=3
  sd(accuracy, fl, topk, runs=3, DeepseekChat) ∈ [0, 8.22] methods @ p7 l18-20 c1
    stat: n=3
  spread(accuracy, fl, pop=Defects4J, order=random, shuffles=3, GPT4oMini) > 5.56 faults vs shuffles=1 @ §4 p7 l43-53 c1 -- "random ordering introduces instability": 95% CI ±11.78 faults over three independently shuffled orders (temperature 0.3) against ±5.56 for one fixed random order (temperature 0); "the performance drop seen in worst cases is not merely hypothetical, but plausible in practice"
    note: The two arms differ in temperature (0.3 against 0) as well as in shuffling; the paper attributes the wider interval to the random orderings only.
    spread(accuracy, fl, top1, pop=Defects4J, order=random, shuffles=3, GPT4oMini) = 11.78 faults @ p7 l43-46 c1 -- 95% CI half-width; mean 96.33 faults located at Top-1
      stat: n=3 mean=96.33 spread=11.78
    spread(accuracy, fl, top3, pop=Defects4J, order=random, shuffles=3, GPT4oMini) = 10.21 faults @ p7 l46-47 c1
    spread(accuracy, fl, top5, pop=Defects4J, order=random, shuffles=3, GPT4oMini) = 12.72 faults @ p7 l47 c1
    spread(accuracy, fl, top10, pop=Defects4J, order=random, shuffles=3, GPT4oMini) = 8.79 faults @ p7 l47-48 c1
  spread(accuracy, fl, top1, pop=Defects4J, order=random, shuffles=1, temperature=0, GPT4oMini) = 5.56 faults @ p7 l48-49 c1 -- fixed random order, mean 106.33 faults at Top-1
    stat: mean=106.33 spread=5.56

# ---- RQ1: prompt length does not remove the bias
characterize(tokens(prompt))
  tokens(prompt, fl) ∈ [238, 51750] @ §4 p7 l26-29 c1
    tokens(prompt, fl, size=shortest25) < 1876 @ p7 l27-28 c1 -- shortest 25% of prompts; six methods on average
    tokens(prompt, fl, size=shortest50) < 4734 @ p7 l28-29 c1 -- shortest 50% of prompts; 20 methods on average

# ---- RQ2 and RQ3: what the size of the order gap depends on
explain(bias(fl))
  explain(gap(accuracy, fl))
    gap(accuracy, fl, top1, pop=Defects4J, GPT4oMini) independent-of prompt-length @ §4 p7 l29-42 c1 p8 l40-42 c2 -- "order biases exist regardless of the number of methods to be analyzed in the prompt, even when using smaller prompt sizes or fewer methods"; "order sensitivity is not limited to long inputs but also can appear in shorter lists"
      gap(accuracy, fl, top1, pop=Defects4J, size=shortest25, n=157, GPT4oMini) = 35.03 pp @ p7 l30-36 c1 -- Perfect 78.98% to Worst 43.95% on the 157 bugs with the shortest 25% of prompts; "similar to when using the full dataset (38% decline)"
      gap(accuracy, fl, top1, pop=Defects4J, size=second25, n=129, GPT4oMini) = 46.52 pp @ p7 l38-40 c1 -- 62.02% to 15.50% on the 129 bugs in the 26-50% prompt-length bracket
    gap(accuracy, fl, GPT4oMini) increasing-in segment-size @ §4 table2 p8 l24-28 c1 p8 l47-53 c2 -- RQ2 headline: "larger context windows exhibiting a stronger order bias ... Larger context windows tend to increase bias, whereas smaller context windows help reduce it"; segment sizes 10, 20, 30, 40, 50, gpt-4o-mini
      because: methods(prompt) increasing-in segment-size @ §4 p7 l63-67 c2 → weight(order, methods) increasing-in methods @ p7 l65-67 c1 p7 l4-5 c2 → gap(accuracy, fl) increasing-in segment-size
      gap(accuracy, fl, pop=Defects4J, GPT4oMini) increasing-in segment-size @ table2 p8 l29-62 c1 -- "As the segment size decreases, the difference between the Perfect-Order and Worst-Order becomes smaller across all Top-K"
        gap(accuracy, fl, top1, pop=Defects4J, segment=50, GPT4oMini) ≈ 22 pp @ table2 p8 l22-23 p8 l29-35 c1 p8 l49-51 c2 -- 55.5% against 33.9%: "around 22% fewer bugs than the Perfect-Order"
          count(faults, top1, pop=Defects4J, segment=50, order=perfect, GPT4oMini) = 278 @ table2 p8 l22 -- 55.5%
          count(faults, top1, pop=Defects4J, segment=50, order=worst, GPT4oMini) = 170 @ table2 p8 l23 -- 33.9%
        gap(accuracy, fl, top10, pop=Defects4J, segment=50, GPT4oMini) ≈ 23 pp @ table2 p8 l22-23 p8 l37-40 c1 -- 408 (81.4%) against 292 (58.3%); "also evident in the Top 3, 5, and 10"
        gap(accuracy, fl, top1, pop=Defects4J, segment=40, GPT4oMini) ≈ 20 pp @ table2 p8 l20-21 p8 l46-48 c1 -- 53.9% against 34.1%; "This pattern holds for Top-3, Top-5, and Top-10 as well"
        gap(accuracy, fl, top1, pop=Defects4J, segment=30, GPT4oMini) ≈ 17 pp @ table2 p8 l17-18 p8 l49-52 c1 -- 52.1% against 34.9%
        gap(accuracy, fl, top1, pop=Defects4J, segment=20, GPT4oMini) ≈ 12 pp @ table2 p8 l15-16 p8 l52-54 c1 -- 49.3% against 37.1%
        gap(accuracy, fl, top1, pop=Defects4J, segment=10, GPT4oMini) ≈ 1 pp @ table2 p8 l12-13 p8 l60-62 c1 -- 43.3% against 42.1%: "nearly no difference"
        ! accuracy(fl, top10, pop=Defects4J, segment=10, order=worst, GPT4oMini) = +4.8 pp vs order=perfect @ table2 p8 l12-13 p8 l62-66 c1 -- 362 (72.3%) against 338 (67.5%): at segment size 10 "the model performs slightly better using the Worst-Order" at Top-3 (+0.6), Top-5 (+3.4) and Top-10, in both benchmarks; the sign of the order effect reverses
      gap(accuracy, fl, top1, pop=BugsInPy, GPT4oMini) increasing-in segment-size @ table2 p8 l24-35 p8 l40-43 c1 p8 l56-59 c1 p8 l49-51 c2 -- "A similar pattern is observed in BugsInPy"
        gap(accuracy, fl, top1, pop=BugsInPy, segment=50, GPT4oMini) ≈ 6 pp @ table2 p8 l34-35 p8 l40-43 c1 p8 l50-51 c2 -- 46 (22.2%) against 34 (16.4%)
        gap(accuracy, fl, top1, pop=BugsInPy, segment=20, GPT4oMini) = 2.4 pp @ table2 p8 l27-28 p8 l56-59 c1 -- 42 (20.3%) against 37 (17.9%)
        gap(accuracy, fl, top1, pop=BugsInPy, segment=10, GPT4oMini) = -0.5 pp @ table2 p8 l24-25 p8 l64-66 c1 p8 l51 c2 -- the text says the gap falls "to just 1% at segment size 10"; Table 2 has Worst 41 (19.8%) above Perfect 40 (19.3%), and Worst also ahead at Top-3, Top-5, Top-10
    gap(accuracy, fl, top1, pop=Defects4J, GPT4oMini) independent-of names @ §4 table3 p9 l19-28 c1 p9 l20-25 c2 abstract p1 l39-43 p2 l31-37 p2 l56-59 p11 l55-62 c1 -- RQ3 headline: "order bias persists with renamed methods, indicating that the effect is not due to data leakage"; contribution 3; gpt-4o-mini, Defects4J, segment sizes 10 and 50 only
      gap(accuracy, fl, top1, pop=Defects4J, segment=50, names=renamed, GPT4oMini) ≈ 20 pp @ table3 p9 l14-15 p9 l23-28 c1 -- 253 (50.5%) against 152 (30.3%): "around 20% fewer than the Perfect-Order results"
        count(faults, top1, pop=Defects4J, segment=50, order=perfect, names=renamed, GPT4oMini) = 253 @ table3 p9 l14 -- 50.5%
        count(faults, top1, pop=Defects4J, segment=50, order=worst, names=renamed, GPT4oMini) = 152 @ table3 p9 l15 -- 30.3%
      gap(accuracy, fl, top1, pop=Defects4J, segment=10, names=renamed, GPT4oMini) = 2.2 pp @ table3 p9 l12-13 p9 l34-40 c1 -- 208 (41.5%) against 197 (39.3%); at Top-3, Top-5, Top-10 "the model performs slightly better or achieves comparable results when using the Worst-Order"

# ---- RQ2: segmentation as the mitigation
reduce(bias(fl))
  reduce(gap(accuracy, fl))
    gap(accuracy, fl, top1, segment=10, GPT4oMini) ≈ 1 pp @ abstract §4 §5.2 p1 l36-39 p2 l25-30 p2 l51-55 p8 l47-53 c2 p11 l22-26 c1 -- contribution 2: "dividing input sequences into smaller segments effectively mitigates order bias, the Top-1 gap ... decreases from 22% in Defects4J and 6% in BugsInPy at segment size 50 to just 1% at segment size 10"; §5.2: "a context size of 10 minimizes bias"
      because: methods(prompt) ≤ 10 @ §5.2 p11 l19-22 c1 → reasoning(context, stepwise) = enabled @ p11 l21-22 c1 → gap(accuracy, fl, top1) ≈ 0 pp

bound(cost(fl, segmented))
  latency(fl, segmented, GPT4oMini) ? @ §4 p8 l69-70 c1 p8 l38-39 c2 -- "using smaller segments implies issuing multiple prompts to the model, which could increase both latency and computational cost in real-world settings"; not measured

# ---- RQ3: how much leakage the renaming reveals
bound(leakage(fl))
  leakage(fl, top1, pop=Defects4J, GPT4oMini) ≤ 9 % @ §4 p9 l45-52 c1 p9 l20-25 c2 abstract p1 l39-43 p2 l31-34 p2 l56-59 -- "no significant data leakage issue on the benchmark data"; relative Top-1 drop after renaming; "some degree of memorization may exist, the overall impact on performance appears limited"; no test
    leakage(fl, top1, pop=Defects4J, segment=50, GPT4oMini) = 9 % @ p9 l48-50 c1 p9 l23-24 c2 p2 l33-34 -- Perfect-Order Top-1 278 to 253
    leakage(fl, top1, pop=Defects4J, segment=10, GPT4oMini) = 4 % @ p9 l47-49 c1 p9 l24 c2 p2 l34 -- Perfect-Order Top-1 217 to 208
explain(leakage(fl))
  leakage(fl, top1, pop=Defects4J, GPT4oMini) increasing-in segment-size @ p9 l59-61 c1 p9 l18-19 c2 -- hedged: "we observe a trend that larger context windows may amplify potential leakage, suggesting that segment size can influence how much the model 'recalls' training data"; two points (4% at 10, 9% at 50) -- SPECFAIL:OTHER

# ---- RQ4: ordering strategies when the ground truth is unknown
improve(quality)
  improve(accuracy(fl))
    accuracy(fl, pop=Defects4J, GPT4oMini) depends-on ordering @ §4 table4 p10 l48-53 c2 abstract p1 l43-49 p2 l37-43 p2 l60-64 -- RQ4 headline: "The choice of ordering strategy is critical in LLM's ability to localize faults"; five orderings, gpt-4o-mini, Defects4J, 501 faults
      because: position(faulty-methods, input) decreasing-in ordering-quality @ p10 l56-61 c2 → weight(tokens, position) decreasing-in position @ p5 l52-54 c2 → accuracy(fl) depends-on ordering
      accuracy(fl, top1, pop=Defects4J, GPT4oMini[depgraph]) = 48.3 % @ table4 p10 l10 abstract p1 l45 p2 l61-62 -- 242 of 501; the best ordering; "48%" in the abstract
        accuracy(fl, top1, pop=Defects4J, GPT4oMini[depgraph]) = +13.4 pp vs GPT4oMini[bfs] @ p10 l48-53 c2 p2 l61-62 -- "detecting almost 13.4% more faults in Top-1 compared to the next highest Top-1, achieved by CallGraphBFS" (34.9%)
      accuracy(fl, top3, pop=Defects4J, GPT4oMini[depgraph]) = +16 pp vs GPT4oMini[dfs], GPT4oMini[bfs] @ table4 p10 l10-13 p10 l54-55 c2 -- "16% more faults in Top-3"; Table 4 gives 67.5 against 50.5 (DFS) or 50.3 (BFS), i.e. 17 points
      accuracy(fl, top5, pop=Defects4J, GPT4oMini[depgraph]) = +16.1 pp vs GPT4oMini[dfs] @ table4 p10 l10-13 p10 l55 c2 -- 77.0 against 60.9
      accuracy(fl, top10, pop=Defects4J, GPT4oMini[depgraph]) = +13.5 pp vs GPT4oMini[dfs] @ table4 p10 l10-13 p10 l55 c2 -- 83.6 against 70.1
      count(faults, top1, pop=Defects4J, GPT4oMini[depgraph]) < 299 faults vs DepGraph @ table4 p10 l4-9 c2 -- 242 against DepGraph standalone's 299 (Top-3 338 vs 382, Top-5 386 vs 415, Top-10 419 vs 449): "domain-specific methods (like DepGraph) are still superior for accurate results"
      count(faults, top1, pop=Defects4J, GPT4oMini[ochiai]) > 101 faults vs Ochiai @ table4 p10 l10-17 c2 -- 164 against Ochiai standalone's 101: "even a simple statistical method can be significantly enhanced through LLM reasoning"; no test
      accuracy(fl, top1, pop=Defects4J, GPT4oMini[bfs]) = 34.9 % @ table4 p10 l12 p10 l26-30 c2 -- 175 of 501; "Simple static-based ordering strategies can match or even outperform more complex FL-derived ordering across all Top-K ranks"
        accuracy(fl, top1, pop=Defects4J, GPT4oMini[bfs]) = +0.4 pp vs GPT4oMini[dfs] @ p10 l29-31 c2 -- 175 against 173 (34.5%)
      accuracy(fl, pop=Defects4J, GPT4oMini[dfs]) ∈ [0, 0.02] pp vs GPT4oMini[ochiai] @ p10 l32-36 c2 -- "CallGraphDFS either matches or slightly outperforms Statistical-based ordering, with differences ranging from 0% to 0.02%"
        ! accuracy(fl, top1, pop=Defects4J, GPT4oMini[dfs]) = +1.8 pp vs GPT4oMini[ochiai] @ table4 p10 l13 p10 l15 -- 34.5 against 32.7; Table 4's DFS-Ochiai differences are 0.2 to 2.4 points, not 0 to 0.02%
      accuracy(fl, top1, pop=Defects4J, GPT4oMini[ochiai]) = +0.2 pp vs GPT4oMini[loc] @ table4 p10 l15 p10 l18 p10 l36-39 c2 -- 32.7 against 32.5: "comparable performance in Top-1 (Δ0.2%) and Top-3 (Δ0.8%)"
        ! accuracy(fl, top10, pop=Defects4J, GPT4oMini[ochiai]) = -1.8 pp vs GPT4oMini[loc] @ table4 p10 l15 p10 l18 p10 l38-39 c2 -- the text says Ochiai "outperforms in Top-5 (Δ0.8%) and Top-10 accuracy (Δ1.8%)"; Table 4 has LOC 351 (70.1%) above Ochiai 342 (68.3%) at Top-10
      accuracy(fl, top10, pop=Defects4J, GPT4oMini[dfs]) = 70.1 % @ table4 p10 l13 p2 l63-64 p2 l4-5 -- contribution 4: "simpler methods like CallGraphDFS reach 70.1% Top-10 accuracy, highlighting their practicality in resource-constrained environments"; LOC also 70.1%

# ---- Implications (§5.1): recommended practice, not measured
recommend(practice)
  recommend(ordering(fl, input))
    ordering(fl, input, fl-derived) ? @ §5.1 p10 l57-63 c2 p11 l4-5 c1 -- "the need for thoughtful ordering strategies": DepGraph/Ochiai-style ordering "prioritizes suspicious methods and improves accuracy"; CallGraph and LOC "suitable for resource-limited situations"
    ordering(fl, input, random) ? @ §5.1 p11 l6-8 c1 -- "When clear ordering metrics are unavailable, randomizing input orders can serve as a fallback to minimize potential biases introduced by positional effects"
      note: RQ1 found that random orderings widen the confidence interval and can resemble the worst case (p7 l43-53 c1); the fallback recommendation does not reconcile this.
    ordering(fl, input, prompt) ? @ §5.1 p11 l8-12 c1 -- "refining prompts to emphasize context rather than sequence and training LLMs on diverse input sequences could further reduce order bias"

# ---- Study population
characterize(count(faults))
  count(faults, pop=Defects4J) = 501 @ table1 §3.2 p3 l23 p4 l60-62 c2 -- 13 projects of Defects4J v2.0.0; projects with compilation errors or coverage exceeding one prompt excluded (p4 l73-76 c2, p5 l38 c1)
  count(faults, pop=BugsInPy) = 207 @ table1 §3.2 p3 l39 p4 l61-62 c2 -- 11 projects
  count(faults, studied) = 708 @ §3.2 p5 l38-40 c1 -- "with over 750 fault-triggering tests"; Table 1 totals 901 + 249 = 1,150 fault-triggering tests
