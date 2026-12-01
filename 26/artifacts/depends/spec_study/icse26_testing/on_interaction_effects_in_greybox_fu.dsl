paper: on_interaction_effects_in_greybox_fu
title: On Interaction Effects in Greybox Fuzzing
venue: ICSE 2026 (as catalogued; the PDF read is arXiv:2510.19984v1, 22 Oct 2025, ACM two-column camera-ready layout, 12 pages)
paper-version: arXiv 2510.19984v1
system: MuoFuzz
name: system MuoFuzz — AFL++ 4.21a with the havoc mutation strategy replaced: 1 h training of the pair matrix N(i,j), then a random walk over Pr(m_n | m_{n-1}) for the remaining 23 h; defaults are the best ablation settings (§6.4)
name: baseline AFLpp — AFL++ 4.21a with its fixed per-mutator selection probabilities (Table 1); the fuzzer MuoFuzz is built on and whose 32 mutators RQ1 studies. Spelled AFLpp because '+' is not a Name character
name: baseline MOPT — MOPT mutation scheduling as shipped in AFL++ 4.21a; optimises each mutator's probability in isolation (no interaction)
name: baseline Additive — the linear model N(i,j) = mu + alpha_i + beta_j without the interaction term (gamma_ij = 0), left columns of Table 2
name: config p2 — MuoFuzz_p=2: the next mutator is conditioned on the previous two, N(i,j,k)
name: config deflen — MuoFuzz_default length: sequence length l drawn from the AFL++ distribution (2..16) instead of the epsilon-greedy bandit
name: config weighted — MuoFuzz_weighted m1: first mutator sampled by its training score s_i instead of uniformly
name: config random — MuoFuzz_random: N(i,j) replaced by a random matrix
name: config t2 — training time T_train = 2 h (default 1 h)
name: config t05 — training time T_train = 0.5 h
name: config cross — MuoFuzz_cross program: no training; guided for all 24 h by the probability learned on freetype
name: benchmark fuzzbench — FuzzBench, branch coverage, 24 h, 30 trials per fuzzer and program, default seeds (§6.2)
name: benchmark magma — MAGMA v1.2, eight programs and all their drivers, 24 h, 20 trials, default seeds (§6.3)
name: term interesting-inputs — coverage-increasing inputs; N(i,j) counts those produced by the mutator pair <i,j>
name: term mutator-pair — a havoc-stage sequence of exactly two of AFL++'s 32 mutators (modification M1, l = 2)
name: term ablation — the RQ4 variations of Table 5, each compared with the original MuoFuzz
name: term coverage — FuzzBench branch coverage, median over trials after 24 h (Table 3, Table 5)
name: term time-to-coverage — hours a fuzzer needs to reach the coverage the named baseline has after 24 h (Table 4)
family: fuzzing — coverage, interesting-inputs, interaction, r2, delta, count, sparsity, time-to-coverage, bugs, time-to-bug, probability
pop: Fuzzbench — FuzzBench target programs, the union of those used by Lee et al. and Qian et al.; 13 of the 28 in FuzzBench n=13 sampling=prior-work
pop: Magma — MAGMA v1.2 target programs, all of them n=8 sampling=all
note: no artifact package was provided; the paper's replication package (Zenodo 10.5281/zenodo.17391100, [19]) was not inspected, so there are no artifact: lines
note: all p/l loci are pages and pdftotext -layout lines of arXiv:2510.19984v1, which is laid out as the 12-page ICSE camera-ready; two-column pages, so line numbers interleave columns
note: infrastructure: 16 identical VMs (AMD EPYC 7702, 32 CPUs, 125 GB RAM, Ubuntu 22.04), 24 of 32 cores used (§6.1.4 p7 l64-68, p8 l44-46)
note: RQ1 data: AFL++ with M1 (l = 2), M2 (uniform mutator sampling), M3 (count N(i,j)); 13 programs, 20 trials, T in {1, 5, 24} h (§4.1 p4 l31-58)

explain(fuzzing)
  explain(fuzzing(mutator-pair))
    interesting-inputs(mutator-pair, AFLpp) moderated-by previous-mutator @ abstract p1 l18-22 §1 p1 l59-67 p2 l4-7 §4.3 p5 l18-23 p5 l42-44 §9 p11 l24-26 -- Finding 1 (RQ1): two-way ANOVA on N(i,j) = mu + alpha_i + beta_j + gamma_ij rejects gamma_ij = 0 for all i,j in each of the nine programs that passed the independence check; "there exist some mutator pairs with a significant interaction effect", not all
      stat: test=anova p<0.0001 n=9
      assume: factors(mutator-location, extraneous) = evened-out @ §4 p3 l61-64 §4.2 p5 l4-15 -- hundreds of millions of mutations are taken to spread position and location uniformly over pairs
      unless: residuals(model, fitted) = trended @ §4.2 p4 l62-67 | lcms, libpng, libpcap, openssl -- independence assumption violated in four programs; no model fitted, no claim made for them
      note: heteroscedasticity in 3 of 9 programs, mitigated with HC3 robust errors (p4 l71-73); normality judged from a bell-shaped residual plot (p4 l67-70); the 1024 per-pair p-values are deliberately not read (p5 l23-29)
    interaction(mutator-pair, AFLpp) independent-of campaign-length @ §4.1 p4 l57-61 -- the significance of the interaction term is the same for T in {1, 5, 24} h
      because: interesting-inputs(campaign, early-hours) = most @ §4.1 p4 l59-61 → interaction(mutator-pair) independent-of campaign-length
    count(programs, mutator-pair, model-fitted, n=13, AFLpp) = 9 programs @ §4.2 p4 l62-67 table2 p4 l4-30 -- residuals-vs-fitted plots random in nine programs; systematic trend in lcms, libpng, libpcap, openssl
    r2(interesting-inputs, mutator-pair, adjusted, model=interaction, AFLpp) ∈ [0.350, 0.848] @ §4.2 table2 p4 l4-30 p4 l70-72 -- R2_adj of the model with the interaction term, nine programs; "high goodness-of-fit", no higher-order model tried
      r2(interesting-inputs, mutator-pair, adjusted, model=interaction, json, AFLpp) = 0.848 @ table2 p4 l16
      r2(interesting-inputs, mutator-pair, adjusted, model=interaction, proj4, AFLpp) = 0.847 @ table2 p4 l14
      r2(interesting-inputs, mutator-pair, adjusted, model=interaction, curl, AFLpp) = 0.814 @ table2 p4 l18
      r2(interesting-inputs, mutator-pair, adjusted, model=interaction, re2, AFLpp) = 0.811 @ table2 p4 l20
      r2(interesting-inputs, mutator-pair, adjusted, model=interaction, freetype, AFLpp) = 0.658 @ table2 p4 l22 p8 l47-51
      r2(interesting-inputs, mutator-pair, adjusted, model=interaction, php, AFLpp) = 0.595 @ table2 p4 l26 p8 l47-51
      r2(interesting-inputs, mutator-pair, adjusted, model=interaction, bloaty, AFLpp) = 0.593 @ table2 p4 l24
      r2(interesting-inputs, mutator-pair, adjusted, model=interaction, libxml, AFLpp) = 0.494 @ table2 p4 l28 p8 l47-51
      r2(interesting-inputs, mutator-pair, adjusted, model=interaction, sqlite, AFLpp) = 0.350 @ table2 p4 l30
    delta(r2, interesting-inputs, mutator-pair, adjusted, AFLpp) ∈ [0.001, 0.226] vs Additive @ §4.3 p5 l30-39 §4.2 p4 l74-80 table2 p4 l4-30 -- R2_adj of the interaction model minus the additive model, positive in all nine programs despite the parameter penalty; "agrees with the ANOVA null hypothesis test"
      delta(r2, interesting-inputs, mutator-pair, adjusted, re2, AFLpp) = +0.226 vs Additive @ table2 p4 l20
      delta(r2, interesting-inputs, mutator-pair, adjusted, json, AFLpp) = +0.220 vs Additive @ table2 p4 l16
      delta(r2, interesting-inputs, mutator-pair, adjusted, curl, AFLpp) = +0.142 vs Additive @ table2 p4 l18
      delta(r2, interesting-inputs, mutator-pair, adjusted, proj4, AFLpp) = +0.090 vs Additive @ table2 p4 l14
      delta(r2, interesting-inputs, mutator-pair, adjusted, freetype, AFLpp) = +0.020 vs Additive @ table2 p4 l22
      delta(r2, interesting-inputs, mutator-pair, adjusted, sqlite, AFLpp) = +0.001 vs Additive @ table2 p4 l30 -- 0.350 vs 0.349: the interaction term adds almost nothing once penalised

increase(coverage)
  increase(coverage(fuzzbench, 24h))
    coverage(fuzzbench, 24h, MuoFuzz) > ? vs AFLpp, MOPT @ abstract p1 l30-34 §1 p2 l31-32 §6.2 p8 l4-6 p8 l62-67 §9 p11 l28-30 -- Finding 2 (RQ2): higher median branch coverage than AFL++ in 9/13 and than MOPT in 8/13 programs "with statistical significance" (one-sided Mann-Whitney U per program, 30 trials; the paper's own thresholds count p < 0.1 as significant, and 9/13 and 8/13 hold only at that level: 8/13 and 6/13 at p < 0.05); highest median in 10/13 programs (json a three-way tie) -- SPECFAIL:OTHER
      stat: test=mann-whitney n=30
      because: probability(next-mutator, learned) ∝ interesting-inputs @ §5.3 p5 l46-48 p5 l60-65 → sequences(mutator, interesting) = earlier @ §7.1 p10 l72-76 → coverage(fuzzbench, 24h) > baseline
      assume: interaction(mutator-pair) = stable-over-campaign @ §5.5 p7 l24-27 -- probabilities learned in hour 1 guide hours 2-24; the paper notes pairs "could be more effective early on but less so toward the end" and tests only a 1 h shift of the training phase
      assume: sequences(mutator, space) = same @ §7.1 p10 l72-74 -- MuoFuzz cannot generate a sequence the baselines cannot; it only reorders when they appear
      unless: interaction(mutator-pair) = weak @ §6.2 p8 l33-51 -- lcms, libpng, openssl (independence violated in RQ1, no pattern in the learned matrix) and freetype, libxml, php (R2_adj 0.658, 0.595, 0.494): no significant improvement over at least one baseline
      unless: coverage(fuzzbench, 24h) = saturated @ §6.2 p8 l54-59 | json -- every fuzzer reaches the maximum 520 branches within 15 minutes; the mutation strategy cannot matter there
      coverage(fuzzbench, 24h, strong-interaction, MuoFuzz) > ? vs AFLpp, MOPT @ §6.2 p8 l51-54 -- in every program with R2_adj > 0.8 (proj4, json, curl, re2) MuoFuzz beats both baselines "with statistical significance, except for AFL++ in json"; proj4 vs MOPT (p = 0.0559) and json vs MOPT (p = 0.0926) only at p < 0.1
      coverage(fuzzbench, 24h, sqlite, MuoFuzz) = +0.9% vs AFLpp @ table3 p8 l20 -- 20,091 vs 19,907 branches
        stat: test=mann-whitney p=0.0003 effect=a12=0.76 n=30
      coverage(fuzzbench, 24h, sqlite, MuoFuzz) = +6.0% vs MOPT @ table3 p8 l20 -- 20,091 vs 18,954
        stat: test=mann-whitney p<0.0001 effect=a12=0.97 n=30
      coverage(fuzzbench, 24h, bloaty, MuoFuzz) = +0.6% vs AFLpp @ table3 p8 l8 -- 6,028 vs 5,990
        stat: test=mann-whitney p=0.0185 effect=a12=0.65 n=30
      coverage(fuzzbench, 24h, bloaty, MuoFuzz) = +15.6% vs MOPT @ table3 p8 l8 -- 6,028 vs 5,216, the largest gap in Table 3
        stat: test=mann-whitney p<0.0001 effect=a12=0.99 n=30
      coverage(fuzzbench, 24h, proj4, MuoFuzz) = +2.9% vs AFLpp @ table3 p8 l18 -- 7,068 vs 6,872
        stat: test=mann-whitney p<0.0001 effect=a12=0.78 n=30
      coverage(fuzzbench, 24h, proj4, MuoFuzz) = +1.2% vs MOPT @ table3 p8 l18 -- 7,068 vs 6,981; significant only at the paper's p < 0.1 level
        stat: test=mann-whitney p=0.0559 effect=a12=0.59 n=30
      coverage(fuzzbench, 24h, freetype, MuoFuzz) = +4.4% vs AFLpp @ table3 p8 l10 -- 11,491 vs 11,006
        stat: test=mann-whitney p=0.0006 effect=a12=0.73 n=30
      ! coverage(fuzzbench, 24h, freetype, MuoFuzz) = -1.6% vs MOPT @ table3 p8 l10 -- 11,682 for MOPT, MuoFuzz second; one of the three programs where MuoFuzz is not the highest median
        stat: test=mann-whitney p=0.9987 effect=a12=0.31 n=30
      ! coverage(fuzzbench, 24h, curl, MuoFuzz) = +0.4% vs AFLpp @ table3 p8 l9 p8 l21-24 -- 10,912 vs 10,867 = +0.41%; the text calls the same increase "0.9%"
        stat: test=mann-whitney p=0.0126 effect=a12=0.67 n=30
      coverage(fuzzbench, 24h, curl, MuoFuzz) = +1.3% vs MOPT @ table3 p8 l9 -- 10,912 vs 10,773
        stat: test=mann-whitney p<0.0001 effect=a12=0.89 n=30
      coverage(fuzzbench, 24h, re2, MuoFuzz) = +0.1% vs AFLpp @ table3 p8 l19 -- 2,879 vs 2,876
        stat: test=mann-whitney p=0.0022 effect=a12=0.68 n=30
      coverage(fuzzbench, 24h, libpcap, MuoFuzz) = +1.4% vs AFLpp @ table3 p8 l13 -- 2,840 vs 2,802
        stat: test=mann-whitney p=0.0323 effect=a12=0.61 n=30
      coverage(fuzzbench, 24h, openssl, MuoFuzz) = +0.2% vs AFLpp @ table3 p8 l16 -- 5,827 vs 5,818
        stat: test=mann-whitney p<0.0001 effect=a12=0.82 n=30
      coverage(fuzzbench, 24h, openssl, MuoFuzz) = ns vs MOPT @ table3 p8 l16 -- 5,827 vs 5,828
        stat: test=mann-whitney p=0.8350 effect=a12=0.42 n=30
      coverage(fuzzbench, 24h, php, MuoFuzz) = ns vs AFLpp @ table3 p8 l17 -- 16,689 vs 16,712; AFL++ has the highest median
        stat: test=mann-whitney p=0.4923 effect=a12=0.50 n=30
      coverage(fuzzbench, 24h, php, MuoFuzz) = +0.2% vs MOPT @ table3 p8 l17 -- 16,689 vs 16,653
        stat: test=mann-whitney p=0.0147 effect=a12=0.69 n=30
      coverage(fuzzbench, 24h, libpng, MuoFuzz) = +0.1% vs AFLpp @ table3 p8 l14 -- 2,006 vs 2,004; p < 0.1 only
        stat: test=mann-whitney p=0.0781 effect=a12=0.59 n=30
      coverage(fuzzbench, 24h, lcms, MuoFuzz) = ns vs AFLpp, MOPT @ table3 p8 l12 -- 2,004 vs 1,956 and 2,002; first stat line vs AFL++, second vs MOPT -- SPECFAIL:STATISTICS
        stat: test=mann-whitney p=0.3482 effect=a12=0.52 n=30
        stat: test=mann-whitney p=0.9525 effect=a12=0.40 n=30
      coverage(fuzzbench, 24h, libxml, MuoFuzz) = ns vs AFLpp, MOPT @ table3 p8 l15 -- 19,256 vs 19,212 and 19,247
        stat: test=mann-whitney p=0.7313 effect=a12=0.46 n=30
        stat: test=mann-whitney p=0.2214 effect=a12=0.55 n=30
      coverage(fuzzbench, 24h, json, MuoFuzz) = 520 branches @ table3 p8 l11 p8 l54-59 -- the maximum; all three fuzzers reach it within 15 minutes (MOPT not in every run: 520 ± 1); p vs AFL++ undefined (NaN), p vs MOPT 0.0926

reduce(time-to-coverage)
  reduce(time-to-coverage(fuzzbench, baseline-final))
    time-to-coverage(fuzzbench, baseline-final, MuoFuzz) = 15.0 h vs AFLpp @ §6.2 table4 p8 l26-41 p8 l7-31 p8 l64-67 -- median over the 13 programs of the median (30 trials) time MuoFuzz needs to reach AFL++'s own 24 h coverage; AFL++ first reaches it at 23.8 h median; delta 6.6 h. Motivated by the exponential cost of new branches (Böhme and Falk) -- SPECFAIL:OTHER
      time-to-coverage(fuzzbench, baseline-final, curl, MuoFuzz) = 15.8 h vs AFLpp @ table4 p8 l29 p8 l21-27 -- AFL++ reaches its own 10,867 only after 22.5 h; the paper's worked example
      time-to-coverage(fuzzbench, baseline-final, freetype, MuoFuzz) = 12.0 h vs AFLpp @ table4 p8 l30 -- AFL++ 23.8 h; delta 11.8 h, the largest
      time-to-coverage(fuzzbench, baseline-final, libpng, MuoFuzz) = 7.8 h vs AFLpp @ table4 p8 l33 -- AFL++ 17.2 h
      ! time-to-coverage(fuzzbench, baseline-final, php, MuoFuzz) = 23.8 h vs AFLpp @ table4 p8 l37 -- AFL++ reaches its final coverage at 22.0 h; MuoFuzz never does within 24 h (delta -1.8)
    time-to-coverage(fuzzbench, baseline-final, MuoFuzz) = 16.5 h vs MOPT @ §6.2 table4 p8 l26-41 p8 l28-31 p8 l64-67 -- median over the 13 programs; MOPT itself 23.3 h; delta 6.3 h -- SPECFAIL:OTHER
      time-to-coverage(fuzzbench, baseline-final, bloaty, MuoFuzz) = 1.5 h vs MOPT @ table4 p8 l28 -- MOPT 23.5 h; delta 22.0 h
      time-to-coverage(fuzzbench, baseline-final, sqlite, MuoFuzz) = 8.8 h vs MOPT @ table4 p8 l40 -- MOPT 22.0 h
      ! time-to-coverage(fuzzbench, baseline-final, freetype, MuoFuzz) = 23.8 h vs MOPT @ table4 p8 l30 -- MOPT 17.8 h; MuoFuzz never reaches MOPT's final coverage (delta -6.0)
      ! time-to-coverage(fuzzbench, baseline-final, openssl, MuoFuzz) = 19.5 h vs MOPT @ table4 p8 l35 -- MOPT 18.2 h (delta -1.3)

find(bugs)
  find(bugs(magma, 24h))
    bugs(magma, 24h, MuoFuzz) = +3 bugs vs AFLpp @ abstract p1 l34-35 §1 p2 l32-35 §6.3 p9 l11-15 p9 l44 §9 p11 l30 -- Finding 3 (RQ3): four bugs AFL++ never finds minus one MuoFuzz never finds, over eight programs and 20 trials; no per-bug test
      stat: n=20
      bugs(magma, 24h, unfound-by-baseline, MuoFuzz) = 4 bugs vs AFLpp @ §6.3 p9 l12-14 p9 l19-20 -- XML002, SSL009, LUA002, SQL010; three of them found in 3/20, 3/20 and 2/20 trials
      bugs(magma, 24h, missed, MuoFuzz) = 1 bug vs AFLpp @ §6.3 p9 l14-19 -- TIF001, found in 1 of 20 AFL++ trials and never by MOPT; "quite possibly due to the inherent randomness of fuzzing"
    bugs(magma, 24h, MuoFuzz) = +0 bugs vs MOPT @ §6.3 p9 l20-27 p9 l45-47 -- same total number of bugs; each fuzzer finds one the other does not, "MuoFuzz may trigger a different, unique behaviour"
      bugs(magma, 24h, unfound-by-baseline, MuoFuzz) = 1 bug vs MOPT @ §6.3 p9 l21-22 -- SQL010
      bugs(magma, 24h, missed, MuoFuzz) = 1 bug vs MOPT @ §6.3 p9 l21-27 p9 l46-47 -- SSL001, in openssl
        because: interaction(mutator-pair, openssl) = weak @ §6.3 p9 l25-27 §6.2 p8 l43-46 → probability(next-mutator, learned) = patternless → bugs(magma, 24h, missed) = 1
    bugs(magma, 24h, unique-to-fuzzer, MuoFuzz) = 1 bug vs AFLpp, MOPT @ abstract p1 l35 §1 p2 l34-35 §6.3 p9 l22 §9 p11 l30 -- SQL010, "one bug missed by both AFL++ and MOPT"; the abstract's headline
    bugs(magma, 24h, unique, mean-per-trial, MuoFuzz) = ns vs AFLpp, MOPT @ §6.3 p9 l28-34 -- unique bugs per trial averaged over 20 trials: libsndfile 7 for every fuzzer in every trial; in the other seven programs MuoFuzz ranks first in four, MOPT in two, AFL++ in one; differences not significant
      stat: test=mann-whitney n=20

reduce(time-to-bug)
  reduce(time-to-bug(magma, common-bugs))
    time-to-bug(magma, common-bugs, MuoFuzz) = ns vs AFLpp, MOPT @ §6.3 p9 l34-41 -- over the bugs all three fuzzers find, "no single fuzzer consistently outperforms the other two"; described as "a similar pattern" to the unique-bug test; per-program times only in the replication package
      stat: test=mann-whitney n=20

explain(fuzzing)
  explain(fuzzing(fuzzbench, ablation))
    coverage(fuzzbench, ablation, 24h, MuoFuzz[p2]) ∈ [-23.2, 0]% vs MuoFuzz @ §6.4.1 p9 l8-15 table5 p10 l4-21 -- conditioning on the previous two mutators underperforms the original in all 13 programs (json ties at 520)
      because: triplets(mutator, unique) = 32768 @ §5.4.3 p6 l89-94 p7 l4-8 → sparsity(matrix, triplets) ∈ [0.003, 0.1] @ §6.4.1 p9 l16-18 → probability(next-mutator, learned) = undertrained → coverage(fuzzbench, ablation, 24h) < original
      coverage(fuzzbench, ablation, 24h, libxml, MuoFuzz[p2]) = -23.2% vs MuoFuzz @ table5 p10 l13 -- 14,783 vs 19,256
      coverage(fuzzbench, ablation, 24h, proj4, MuoFuzz[p2]) = -22.3% vs MuoFuzz @ table5 p10 l8 -- 5,490 vs 7,068
      coverage(fuzzbench, ablation, 24h, openssl, MuoFuzz[p2]) = -0.1% vs MuoFuzz @ table5 p10 l17 -- 5,821 vs 5,827
    sparsity(fuzzbench, ablation, matrix, MuoFuzz[p2]) ∈ [0.003, 0.1] @ §6.4.1 p9 l16-18 -- share of observed cells in N(i,j,k), per program; "validates that the learning suffers from the curse of dimensionality"
    coverage(fuzzbench, ablation, 24h, MuoFuzz[deflen]) ≤ ? vs MuoFuzz @ §6.4.2 p9 l20-31 table5 p10 l4-21 -- AFL++'s default length distribution is better than or equal to the original in 4/13 programs and below in 9/13, so the bandit-chosen length "contributes to the performance" -- SPECFAIL:OTHER
      note: by Table 5's printed medians only curl (10,926 vs 10,912), bloaty (6,341 vs 6,028) and json (tie) are at or above the original: three, not four
      ! coverage(fuzzbench, ablation, 24h, bloaty, MuoFuzz[deflen]) = +5.2% vs MuoFuzz @ table5 p10 l11 -- 6,341 vs 6,028, the largest gain any variation shows over the original
    coverage(fuzzbench, ablation, 24h, MuoFuzz[weighted]) ≤ ? vs MuoFuzz @ §6.4.3 p9 l32-51 table5 p10 l4-21 -- uniform first mutator better than or equal to the weighted one in 10/13 programs; weighted ahead only in sqlite, libpcap, lcms -- SPECFAIL:OTHER
      because: determinism(first-mutator, weighted) = higher @ §6.4.3 p9 l48-51 → randomness(mutator-sequence) = lower → exploration(fuzzer) = lower → coverage(fuzzbench, ablation, 24h) ≤ original
    coverage(fuzzbench, ablation, 24h, MuoFuzz[random]) ∈ [-29.4, 0]% vs MuoFuzz @ §6.4.4 p9 l53-62 table5 p10 l4-21 -- a random N(i,j) is worse in all 13 programs (json ties); "the performance of MuoFuzz is a result of its design and not of randomness"
      coverage(fuzzbench, ablation, 24h, proj4, MuoFuzz[random]) = -29.4% vs MuoFuzz @ table5 p10 l8 -- 4,991 vs 7,068
      coverage(fuzzbench, ablation, 24h, lcms, MuoFuzz[random]) = -20.9% vs MuoFuzz @ table5 p10 l18 -- 1,585 vs 2,004
      coverage(fuzzbench, ablation, 24h, sqlite, MuoFuzz[random]) = -17.0% vs MuoFuzz @ table5 p10 l14 -- 16,675 vs 20,091
    coverage(fuzzbench, ablation, 24h, MuoFuzz[t2]) ≤ ? vs MuoFuzz @ §6.4.5 p9 l64-66 p10 l25-36 table5 p10 l4-21 -- 1 h of training is at least as good as 2 h in 10/13 programs (t=2 ahead in sqlite, libpcap, re2) -- SPECFAIL:OTHER
    coverage(fuzzbench, ablation, 24h, MuoFuzz[t05]) ≤ ? vs MuoFuzz @ §6.4.5 p10 l32-36 table5 p10 l4-21 -- 1 h at least as good as 0.5 h in 11/13 programs; by Table 5's printed medians only sqlite is ahead, i.e. 12/13 -- SPECFAIL:OTHER
    ! coverage(fuzzbench, ablation, 24h, different-pattern, MuoFuzz[cross]) ≤ ? vs MuoFuzz[random] @ §6.4.6 p10 l53-55 table5 p10 l4-21 -- "in the four programs that exhibit a different pattern than freetype, the performance of MuoFuzz_cp is lower than or equal to MuoFuzz_random"; Table 5 has cross above random in libpng (2,005 vs 1,977), libpcap (2,769 vs 2,307) and lcms (2,002 vs 1,585); only openssl (5,819 vs 5,822) agrees
    ! coverage(fuzzbench, ablation, 24h, shared-pattern, MuoFuzz[cross]) ≥ ? vs MuoFuzz[random] @ §6.4.6 p10 l55-57 table5 p10 l4-21 -- "worse than MuoFuzz_random only in two programs" of the nine that share freetype's pattern; by Table 5 cross is at or above random in all nine (json ties)
    coverage(fuzzbench, ablation, 24h, MuoFuzz[cross]) ≤ ? vs MuoFuzz @ §6.4.6 p10 l39-60 table5 p10 l4-21 -- guiding every program with freetype's probability: cross-program generalisation "possible between some (not all) programs", per-program training "generally leads to better results"; cross ahead only in freetype and sqlite
      ! coverage(fuzzbench, ablation, 24h, freetype, MuoFuzz[cross]) = +0.3% vs MuoFuzz @ table5 p10 l10 p10 l61-66 -- 11,520 vs 11,491: no training phase, so 24 h instead of 23 h of guided mutation; "the training phase slows down MuoFuzz"
        because: training(phase) = disabled @ §6.4.6 p10 l49-52 → time(guided-phase) = 24 h @ p10 l62-64 → coverage(fuzzbench, ablation, 24h) > original
    count(programs, fuzzbench, ablation, ahead-after-training, n=10, MuoFuzz) = 4 programs vs AFLpp, MOPT @ §6.4.6 p10 l66-68 p10 l25-28 -- at the end of the 1 h training phase MuoFuzz leads in only 4 of the 10 programs it wins at 24 h; in the other six it "started from a disadvantage and surpassed the baselines" during the guided phase
    count(programs, fuzzbench, ablation, pattern-shared, n=13, MuoFuzz) = 9 programs @ §6.4.6 p10 l43-47 -- the learned probability follows freetype's pattern (Fig. 1) in nine programs; libpng, libpcap, openssl and lcms show four distinct patterns
    coverage(fuzzbench, ablation, training-shifted-1h, MuoFuzz) < ? vs MuoFuzz @ §5.5 p7 l24-37 -- moving the training phase one hour later gave "a significant performance drop" in initial experiments; no number, no table

characterize(probability)
  characterize(probability(next-mutator, learned))
    probability(next-mutator, learned, chunk, first=unit, MuoFuzz) > ? @ §7.1 fig1 p3 l30-38 p10 l50-62 -- after a unit mutator the second mutator is more likely a chunk mutator; the pattern of freetype and eight other programs; magnitudes only in the Fig. 1 heatmap (freetype) and the replication package
    probability(next-mutator, learned, first=chunk, MuoFuzz) ≈ uniform @ §7.1 p10 l59-61 -- after a chunk mutator "the second mutator follows a roughly uniform distribution"
    probability(next-mutator, learned, unit, openssl, MuoFuzz) > ? @ §7.1 p10 l62-65 -- unit mutators dominate chunk mutators in openssl; a weaker version of the same pattern in libpng (l67-68)
      because: format(input, openssl) = strict @ §7.1 p10 l65-67 → inputs(chunk-mutated) = broken → probability(next-mutator, learned, unit) > chunk
    probability(next-mutator, learned, arithmetic, first=arithmetic, libpcap, MuoFuzz) > ? @ §7.1 p10 l68-71 -- arithmetic mutators (IDs 7-18) work better stacked on each other and followed by clone mutators (IDs 29, 30); unrelated to the unit/chunk split
