paper: can_sat_solvers_keep_up_with_the_lin
title: Can SAT Solvers Keep Up With the Linux Kernel's Feature Model?
venue: ICSE 2026 (formal methods), Rio de Janeiro
paper-version: preprint PDF, 13 pages, DOI placeholder 10.1145/nnnnnnn; p/l loci are PDF pages and pdftotext -layout lines of that page (two-column: one line spans both columns, c1/c2 pick the column)
name: treatment Current — meta-solver of RQ3.1: the feature model of year y analysed with the single best (gold) solver of that year's SAT competition
name: treatment Optimal — meta-solver of RQ3.2: the fastest solver on Linux available in year y (virtual best solver)
name: treatment Historic — meta-solver of RQ3.3: every feature model analysed with the fastest solver available today (≤ 2024)
name: treatment Pragmatic — meta-solver of RQ4 (experiment 2): the Sat4j version shipped in FeatureIDE at the time (2.1.0, 2.3.1, 2.3.5), years 2009–2024
name: treatment Kissat — Kissat family, winning solvers 2020–2022 and 2024
name: treatment Sat4j — Java-based SAT solver integrated into FeatureIDE
name: treatment SBVACaDiCaL — SBVA-CaDiCaL, 2023 competition winner (SBVA preprocessing, then CaDiCaL)
name: treatment Limmat — 2002 winner (SAT museum only)
name: treatment Zchaff — zChaff, 2004 winner
name: treatment BerkMin — 2003 winner (SAT museum only); disregarded as an outlier
name: treatment Glucose — Glucose family, winners 2011–2012
name: treatment Lingeling — Lingeling family, winners 2013–2014
name: treatment MapleSAT — MapleSAT family, winners 2016–2019
name: treatment CryptoMiniSat — 2010 winner
name: treatment AbcdSAT — abcdSAT, 2015 winner
name: treatment BlackHoleSAT — non-winning solver from the 2011 competition (about 1100 SLOC)
name: treatment Tinisat — non-winning solver from the 2008 competition (about 600 SLOC)
name: config y2020 — the 2020 member of a solver family
name: config y2021 — the 2021 member of a solver family
name: config y2022 — the 2022 member of a solver family
name: config y2024 — the 2024 member of a solver family
name: benchmark linux — yearly mainline Linux kernel feature models 2002–2024 (latest release of the last quarter), architectures x86 and arm, extracted with KConfigReader or KClause, transformed to CNF with KConfigReader (Plaisted-Greenbaum) or Z3 (Tseitin)
name: term sat — one SAT query per feature model: a consistency (void) check with a 20-minute timeout, total solver runtime including parsing and preprocessing
name: term extractor — KConfig formula extractor: kconfigreader or kclause
name: term transformation — CNF transformation: kconfigreader (Plaisted-Greenbaum) or z3 (Tseitin)
name: term compiler — source of the solver binary: competition (original binaries, compilers of varying age) or museum (Biere et al. recompiled with gcc 9.4.0)
name: term year — the year of the feature model; for the RQ3 strategies also the year of the solver paired with it
name: term slowdown — yearly growth of SAT runtime from a linear regression of log10 runtime over years (Table 4)
name: term variance — relative variance of runtime between the two compared values of a variable (Table 3, unbiased s²)
pop: Winners — SAT competition winning solvers 2002–2024 as used in RQ2–4 (SAT museum builds 2002–2022, competition binaries 2023–2024) n=23
pop: NonWinners — two randomly chosen non-winning solvers from each of the competitions 2002, '05, '08, '11, '14, '17, '20, '23 (additional experiment, §5.4) n=16 sampling=random
family: runtime — runtime, slowdown, doubling-time, speedup, variance, deviation, outlier, predictability, spread, wins, frequency
family: complexity — count, growth, sloc, share
family: evaluation — count, time, share
family: practice — choice, variability, solver, benchmarks, interfaces, regressions, scalability, effort, analyses, generality
family: contribution — study, count
family: performance — runtime, interval
note: no artifact package was provided; the reproduction package (torte, https://doi.org/10.5281/zenodo.16084321, p2 c1 l12-13 l62) was not inspected, so there are no artifact: lines except cite
note: the "system" of this study is a race between two evolving populations (feature models and solvers); solver strategies are written as treatments (Current, Optimal, Historic, Pragmatic) and solver collections as pop= arguments

# Headline — SAT solvers cannot keep up with the kernel (abstract, RQ2–RQ4, §5.5, §7)
explain(runtime)
  explain(runtime(sat, linux)) @ §3 p4 c1 l56-62 -- problem statement: "Is the Linux kernel's feature model growing more complex at a faster pace than SAT solvers become more efficient?"
    runtime(sat, linux) increasing-in year @ abstract p1 c1 l27-28 table5 p11 c1 l13 §5.5 p11 c1 l27-28 §7 p11 c2 l35-37 -- "SAT solvers are generally not able to keep up with Linux"; runtime of the contemporaneous solver grows with the feature model's year
      because: count(features, linux) increasing-in year @ fig1a p3 p2 c1 l58-60 → runtime(sat, linux) increasing-in year @ p8 c2 l59-61 -- "in line with Linux becoming more complex"
      unless: speedup(sat, algorithms) > growth(complexity, linux) @ p4 c1 l60-62 -- the race the paper tests; a disruptive solver (Kissat) offsets it only temporarily (p11 c1 l42-45)
      runtime(sat, linux, pop=Winners) increasing-in year @ §5.3.6 p8 c1 l69-80 fig4a p9 table5 p11 c1 l12 -- RQ2: every historic winning solver, run on every feature model; each line of Fig. 4a is one solver
        stat: test=pearson model=log-linear effect=r=0.98 p<0.005
        slowdown(sat, linux, yearly, pop=Winners) ∈ [13, 29]% @ §5.3.6 p8 c1 l75-78 table4 p8 c2 l9-39 table5 p11 c1 l12 -- per-solver medians over 8 configurations range from 13.4 % (2020–2022) to 29.4 % (2003); "SAT solvers age considerably on the Linux kernel"
          slowdown(sat, linux, yearly, solver-year=2003, pop=Winners) ∈ [24.3, 41.1]% @ table4 p8 c2 l11 -- the steepest ageing
            stat: median=29.4 effect=r=0.98 p<0.005
          slowdown(sat, linux, yearly, solver-year=2020, pop=Winners) ∈ [10.7, 17.7]% @ table4 p8 c2 l35 -- Kissat 2020; 2021 and 2022 identical to one decimal
            stat: median=13.4 effect=r=0.98 p<0.005
          slowdown(sat, linux, yearly, solver-year=2024, pop=Winners) ∈ [11.1, 24.4]% @ table4 p8 c2 l39 -- Kissat 2024; r ranges .46–.99 and the maximum p (.029) is not significant at α=.005 (emphasised in the table)
            stat: median=13.5 effect=r=0.88 p=0.029
        doubling-time(runtime, sat, linux, pop=Winners) ∈ [3, 6] years @ §5.3.6 p8 c2 l61-63 -- "SAT runtime doubles every 3–6 years (depending on the solver)"
          because: slowdown(sat, linux, yearly) ∈ [13, 29]% @ table4 p8 → doubling-time(runtime, sat, linux) ∈ [3, 6] years
        spread(runtime, sat, linux, pop=Winners) ∈ [3, 4] orders-of-magnitude @ §5.3.6 p8 c1 l69-71 fig4 p9 -- over all solvers and feature models, "regardless of extractor and CNF transformation"; "the chosen feature model and solver crucially influence the analysis performance" (p8 c2 l57-59)
        runtime(sat, linux, median, since=2018, pop=Winners) > 1 s @ §5.3.6 p8 c1 l71-72 p8 c2 l65-66
        runtime(sat, linux, pop=Winners) peaks-at solver-year=2005-2019 @ §5.3.6 p8 c1 l72-75 p8 c2 l78-80 fig4a fig4b p9 -- "SAT runtime generally depends on the solver, with recent and early solvers in Figure 4a requiring the least time, and all other solvers requiring more"; plateau 2005–2019; outliers are 2003's BerkMin, 2023's SBVA-CaDiCaL and 2024's Kissat
          count(solvers, improving, linux, period=2005-2019, pop=Winners) = none @ fig4b p9 p8 c2 l78-80 -- plateau: "no SAT solver improves noticeably upon the previous ones"; "SAT solvers have essentially stagnated on the kernel"
          runtime(sat, linux, pop=Winners, {Limmat,Zchaff}) < runtime(sat, linux, pop=Winners) @ §5.3.6 p8 c2 l69-73 fig4a p9 -- 2002's Limmat and 2004's zChaff are "surprisingly efficient", surpassed only by the Kissat family 2020–2022
            ~ because: preprocessing(sat, rudimentary) = sufficient @ p8 c2 l73-77 → runtime(sat, linux) < runtime(sat, linux, pop=Winners) -- "We hypothesize that these solvers may perform well because the kernel's feature model does not actually require sophisticated pre- or inprocessing"
          runtime(sat, linux, pop=Winners, Kissat[y2020,y2021,y2022]) < runtime(sat, linux, pop=Winners, {Limmat,Zchaff}) @ p8 c2 l71-73 fig4b p9 -- the only solvers faster than Limmat and zChaff; Kissat is a C reimplementation of CaDiCaL with less inprocessing
          runtime(sat, linux, recent, pop=Winners, SBVACaDiCaL) ≥ 120 s @ §5.3.6 p9 c1 l72-76 -- "the worst-performing solver in our evaluation"
            because: time(preprocessing, sbva, recent) = 120 s @ p9 c1 l73-75 → runtime(sat, linux, recent) ≥ 120 s -- SBVA is hard-coded to stop after 120 s, "after which CaDiCaL easily solves the formula"
          runtime(sat, linux, pop=Winners) depends-on solver-recency @ p9 c1 l76-78 -- "more recent solvers are not necessarily more efficient, and ... not every innovation is beneficial for Linux" -- SPECFAIL:DIRECTION
          predictability(runtime, sat, linux, versions, pop=Winners, Kissat[y2024]) < predictability(runtime, sat, linux, versions, pop=Winners, Kissat[y2020,y2021,y2022]) @ §5.3.6 p9 c1 l78-83 fig4a p9 -- "much less predictable on varying versions than its Kissat predecessors'"
            ~ because: preprocessing(sbva) = problematic @ p9 c1 l85-86 → predictability(runtime, sat, linux) = low -- "We hypothesize that these jumps may be due to the problematic SBVA preprocessing"
          runtime(sat, linux, versions, pop=Winners, Kissat[y2024]) ∈ {very-hard, very-easy} @ p9 c1 l81-83 fig4a p9 -- "a given feature model is either very hard or very easy to solve", huge "jumps" in Fig. 4a
          ~ runtime(sat, linux, versions, pop=Winners, Kissat[y2024]) depends-on clause-order @ p9 c1 l83-85 -- "the position of these jumps seem to depend upon the formula's clause order"
          frequency(fastest, linux, pop=Winners, Kissat[y2020,y2021,y2022,y2024]) = some @ §5.3.9 p10 c1 l23-24 fig5c p9 -- RQ3.3 (Historic strategy, the fastest winner per feature model): "Each solver in the Kissat family is the fastest on some models"
        runtime(sat, linux, pop=Winners, {Glucose,Lingeling,MapleSAT,Kissat}) increasing-in year @ §5.3.7 p9 c2 l86-90 -- "there is a slowdown in each solver family ... although each family member attempts to improve upon its predecessors"
        runtime(sat, linux, hardware=laptop, pop=Winners) increasing-in year @ §4.2.5 p6 c2 l23-26 -- smaller pre-experiments on an AMD Ryzen 7 laptop "lead us to the same conclusions" as the Xeon server
      runtime(sat, linux, Current) increasing-in year @ §5.3.7 p9 c2 l79-86 fig5a p9 table5 p11 c1 l13 -- RQ3.1: "the most recent SAT solver cannot keep up with Linux, as there is an upward trend"
        defines: Current — "we analyze the kernel's feature model from year y with the single best solver from the same year y" (p9 c2 l71-73); if solvers keep up, runtime should "stay nearly constant on average ... or even reduce" (p9 c2 l76-78)
        slowdown(sat, linux, yearly, Current) ∈ [13.1, 22.0]% @ §5.3.7 p9 c2 l79-81 table4 p8 c2 l47 -- "slowing down by 16% per year in the median"; "significant and moderate to strong log-linear correlation"; r .43/.61/.67 and p .000/.003/.039 (min/median/max over eight configurations; the maximum p is not significant at α=.005) -- SPECFAIL:STATISTICS
          stat: test=pearson model=log-linear median=15.9 effect=r=0.61 p=0.003
        speedup(sat, linux, period=2020-2022, Current) ≈ 10× @ §5.3.7 p9 c2 l81-82 fig5a p9 -- "The Kissat family of solvers from 2020 to 2022 reduces SAT runtime by about one order of magnitude"; "promising, but cannot completely counteract the kernel's growth" (p9 c2 l84-86)
      runtime(sat, linux, Optimal) increasing-in year @ §5.3.8 p10 c1 l12-17 fig5b p9 table5 p11 c1 l13 -- RQ3.2: "even the optimal SAT solver still cannot keep up with Linux, as there is a clear upward trend"
        defines: Optimal — "the fastest solver on Linux available in year y (i.e., the virtual best solver)", the idea behind portfolio solvers (p10 c1 l5-8)
        slowdown(sat, linux, yearly, Optimal) ∈ [9.0, 13.5]% @ abstract p1 c1 l28-29 §5.3.8 p10 c1 l12 table4 p8 c2 l48 -- "Even the optimal SAT solver is slowing down by 10% every year"
          stat: test=pearson model=log-linear median=10.4 effect=r=0.84 p<0.005
        speedup(sat, linux, Optimal) ≤ 10× vs Current @ §5.3.8 p10 c1 l14-16 fig5a fig5b p9 -- "up to one order of magnitude faster than in RQ3.1, so choosing the solver carefully does pay off"
      runtime(sat, linux, Historic) increasing-in year @ §5.3.9 p10 c1 l23-24 fig5c p9
        defines: Historic — "we analyze every feature model with the fastest solver available today"; retrospective analysis as needed for evolutionary analyses (p10 c1 l19-22)
        slowdown(sat, linux, yearly, Historic) ∈ [10.5, 16.2]% @ §5.3.9 p10 c1 l23 table4 p8 c2 l49 -- "SAT runtime slows down by 12% per year"
          stat: test=pearson model=log-linear median=11.8 effect=r=0.98 p<0.005
      runtime(sat, linux, Pragmatic) increasing-in year @ §5.3.10 p10 c1 l43-47 fig5d p9 table5 p11 c1 l14 -- RQ4: "A pragmatic SAT solver cannot either"
        defines: Pragmatic — "we pair each feature model with the version of Sat4j that was available in FeatureIDE at the time" (p10 c1 l39-41); experiment 2 studies the solver in situ (p6 c1 l38-44)
        slowdown(sat, linux, yearly, Pragmatic) ∈ [4.9, 19.7]% @ §5.3.10 p10 c1 l45 table4 p8 c2 l50 table5 p11 c1 l14 -- "slows down by 11% per year in the median"
          stat: test=pearson model=log-linear median=10.6 effect=r=0.98 p<0.005
          slowdown(sat, linux, yearly, extractor=kclause, transformation=kconfigreader, Pragmatic) ≈ 5% @ p10 c1 l45-47 -- "only slows down by 5% per year" in this configuration
        slowdown(sat, linux, yearly, minimum, Pragmatic) < slowdown(sat, linux, yearly, minimum, Optimal) @ p10 c1 l51-53 -- 5 % against 9 % per year
        ~ runtime(sat, linux, future, Pragmatic) < runtime(sat, linux, future, Optimal) @ p10 c1 l53-55 -- "if this trend continues, Sat4j may theoretically even outperform the optimal solver at some point"
          ~ because: slowdown(sat, linux, yearly, minimum) = lower @ p10 c1 l51-53 → runtime(sat, linux, future) < runtime(sat, linux, future, Optimal)
          assume: slowdown(sat, linux, yearly) independent-of year @ p10 c1 l53 -- "if this trend continues"
        frequency(faster, runtime, linux, Pragmatic) = often vs CryptoMiniSat, Glucose, Lingeling, AbcdSAT, MapleSAT @ §5.3.10 p10 c1 l43-44 fig4a p9 fig5d p9 -- "Sat4j is often faster than solvers from the 2010s"; "surprisingly ... quite well ... although it is Java-based and never ranked highly" (p10 c1 l48-50)
        frequency(faster, runtime, linux, Pragmatic) = none vs Kissat @ p10 c1 l44 -- "always slower than the Kissat solvers"
          ~ because: exchange(solver, featureide) = rare @ p6 c1 l18-19 → frequency(faster, runtime, linux) = none @ p10 c1 l55-56 -- FeatureIDE "may have missed out in raw SAT performance by not exchanging solvers regularly"; only two upgrades since 2009
      runtime(sat, linux, aggregate=min-max, pop=Winners) increasing-in year @ §5.3.5 p8 c1 l51-55 -- plotting min and max instead of the median, "We came to identical conclusions"

    # RQ1 — which experiment variables influence SAT runtime
    runtime(sat, linux, median, architecture=x86) ≈ runtime(sat, linux, median, architecture=arm) @ §5.3.1 p7 c1 l69-71 p7 c2 l7-17 fig3a p7 table3 p8 c1 l7 table5 p11 c1 l7 -- RQ1.1: "a significant, but negligible difference"; "both architectures' feature models are of similar computational complexity", so RQ2–4 report x86 only
      stat: test=mann-whitney-u p<0.005 effect=r=0.04
    variance(runtime, sat, linux, architecture) = 11.4% @ table3 p8 c1 l7 -- relative variance between x86 and arm; which architecture varies more is not stated
    runtime(sat, linux) depends-on extractor @ §5.3.2 p7 c2 l19-31 fig3b p7 table3 p8 c1 l8 table5 p11 c1 l8 -- RQ1.2: "Different encodings of tristate features noticeably affect SAT runtime"; "differs significantly (large effect size)"
      stat: test=mann-whitney-u p<0.005 effect=r=-0.56
      because: encoding(tristate, extractor=kclause) = bool @ p7 c2 l27-29 → hardness(formula, extractor=kclause) = lower @ p7 c2 l29 → runtime(sat, linux) depends-on extractor -- "KClause treats commonly occurring tristate features as bool, which makes its feature models much easier to solve"
      runtime(sat, linux, extractor=kconfigreader) > runtime(sat, linux, extractor=kclause) @ p7 c2 l22-23 -- "With KConfigReader, SAT solving is noticeably slower"
    variance(runtime, sat, linux, extractor) = 99.2% @ table3 p8 c1 l8 -- relative variance between KConfigReader and KClause; direction not stated
    runtime(sat, linux) depends-on transformation @ §5.3.3 p7 c2 l33-48 fig3c p7 table3 p8 c1 l10 table5 p11 c1 l9 -- RQ1.3: "Different CNF transformations affect SAT runtime, but only slightly"
      stat: test=mann-whitney-u p<0.005 effect=r=-0.02
      runtime(sat, linux, median, transformation=kconfigreader) < runtime(sat, linux, median, transformation=z3) @ p7 c2 l35-38 -- "in the median, solved slightly faster"
        ~ because: runtime(sat, linux, transformation) moderated-by extractor @ p7 c2 l39-42 → runtime(sat, linux, median) ≈ runtime(sat, linux, median, transformation=z3) @ p7 c2 l44-46 -- "These effects appear to nearly cancel each other, which explains the negligible difference in the median"
      runtime(sat, linux, transformation) moderated-by extractor @ p7 c2 l39-48 -- "two opposing effects"
        runtime(sat, linux, transformation=z3, extractor=kconfigreader) < runtime(sat, linux, transformation=kconfigreader, extractor=kconfigreader) @ p7 c2 l39-41 -- KConfigReader formulas are solved faster if transformed with Z3
          stat: effect=r=0.06
        runtime(sat, linux, transformation=kconfigreader, extractor=kclause) < runtime(sat, linux, transformation=z3, extractor=kclause) @ p7 c2 l41-42 -- KClause formulas are solved faster if transformed with KConfigReader
          stat: effect=r=-0.11
    variance(runtime, sat, linux, transformation=kconfigreader) = +72.6% vs transformation=z3 @ p7 c2 l37-39 table3 p8 c1 l10 -- "they also have a 72.6% larger variance in runtime"
    runtime(sat, linux, compiler=museum) ≈ runtime(sat, linux, compiler=competition) @ §5.3.4 p7 c2 l50-74 fig3d p7 table3 p8 c1 l12 table5 p11 c1 l10 -- RQ1.4: median runtime, "significant, but negligible difference"; "the compiler is not generally a confounding variable"; 2002–2003 and 2023–2024 excluded; hence "We cannot trust in better compilers, either" (p11 c1 l36-37)
      stat: test=mann-whitney-u p<0.005 effect=r=0.01
      wins(runtime, sat, linux, compiler=museum) = 5/19 vs compiler=competition @ p7 c2 l58-63 -- museum builds significantly faster in 2004, 2005, 2011, 2012, 2021; "For all remaining solvers, there is no significant difference"; n=19 is derived from the compared years 2004–2022
      runtime(sat, linux, year=2004, compiler=museum) < runtime(sat, linux, year=2004, compiler=competition) @ p7 c2 l59-60 -- the largest per-year effect
        stat: p<0.005 effect=r=0.12
      runtime(sat, linux, year=2012, compiler=museum) < runtime(sat, linux, year=2012, compiler=competition) @ p7 c2 l60 -- 2005 and 2021 at r=.02; 2011 reported without an effect size
        stat: p<0.005 effect=r=0.06
      runtime(sat, linux, year=2006, compiler=museum) > runtime(sat, linux, year=2006, compiler=competition) @ p7 c2 l61-62 -- the one museum solver that is slower
        stat: p<0.005 effect=r=-0.04
    variance(runtime, sat, linux, compiler) = 2.5% @ table3 p8 c1 l12 -- relative variance between competition and museum binaries; direction not stated
    runtime(sat, linux) depends-on iteration @ §5.3.5 p8 c1 l32-55 fig3e p7 table5 p11 c1 l11 -- RQ1.5: "Nondeterministic extraction and CNF transformation affect SAT runtime"; "For most solvers, the differences in SAT runtime are negligible"
      because: order(clauses, cnf) depends-on iteration @ p6 c2 l29-33 → runtime(sat, linux) depends-on iteration @ p8 c1 l47-49 -- extraction and transformation are nondeterministic (clause order, auxiliary variables)
      deviation(runtime, sat, linux, relative, median, pop=Winners) = 2.2% @ p8 c1 l35-36 -- "Half of all our measurements are within 2.2% of the median SAT runtime"
      outlier(runtime, sat, linux, worst-case, pop=Winners, Kissat[y2024]) = 55× @ p8 c1 l36-37 -- times the median runtime; Kissat 2024 "is sensitive to said steps"
      outlier(runtime, sat, linux, worst-case, except=kissat2024, pop=Winners) ≤ 3.5× @ p8 c1 l37-39 -- all other solvers
      deviation(runtime, sat, linux, relative, median, step=fixed, pop=Winners) = 0.7% @ p8 c1 l39-40 -- one extraction and transformation step
      outlier(runtime, sat, linux, worst-case, step=fixed, pop=Winners) ∈ [1.2, 1.8]× @ p8 c1 l40-44 -- "the above factors drop to 1.2 and 1.8"; which factor belongs to Kissat 2024 is not stated

# Prediction — the kernel will become harder to analyse (abstract, §5.4, §5.5, §7)
predict(runtime)
  predict(runtime(sat, linux, future)) @ abstract p1 c1 l30-31 §5.4 p10 c2 l11-14 §5.5 p11 c1 l29-32 §7 p11 c2 l37-38 -- "the Linux kernel will become increasingly difficult to analyze if its growth is not counteracted"
    doubling-time(runtime, sat, linux, future, Optimal) ≈ 7 years @ abstract p1 c1 l28-30 §5.5 p11 c1 l29-30 -- "its performance halves every seven years"; "we expect optimal SAT runtime to double every seven years (cf. RQ3.2)"
      because: slowdown(sat, linux, yearly) ≈ 10% @ p10 c1 l12 → doubling-time(runtime, sat, linux) ≈ 7 years
      assume: slowdown(sat, linux, yearly) independent-of year @ §5.4 p10 c2 l11-14 -- "we can also not know for sure how the kernel or SAT solvers will develop in the future"
      unless: speed(hardware) increasing-in year @ §5.5 p11 c1 l33-36 -- trusting Moore's law "to offset the slowdown"; "it is questionable how long this law will hold"
      artifact: cite [42] = hardware improvements may offset the slowdown
      artifact: cite [36] = doubts on how long Moore's law holds
    ~ runtime(sat, linux, future, analyses=advanced) ? @ §5.5 p11 c1 l30-31 -- "it is even unclear whether advanced analyses will scale to Linux in 10–20 years"
  predict(runtime(sat, product-lines, future)) @ §5.4 p10 c2 l4-11 -- external validity: other subject systems
    ~ runtime(sat, product-lines, future, other) increasing-in year @ p10 c2 l8-11 -- "It is plausible that SAT solvers may also have trouble keeping up with these systems, depending on their growth and the complexity of their feature dependencies"
      ~ because: configurability(product-lines) increasing-in year @ p10 c2 l6-8 → runtime(sat, product-lines, future) increasing-in year
      artifact: cite [117] = small open-source systems grow in configurability over time
      artifact: cite [8,115] = large industrial systems grow in configurability over time

# §5.4 — additional experiment: non-winning solvers and further query types
replicate(runtime)
  replicate(runtime(sat, linux, pop=NonWinners)) vs pop=Winners @ §5.4 p10 c2 l15-40 p11 c1 l18-23 -- third, smaller experiment (x86, KClause, Z3, one iteration); "the results of this additional experiment confirm our main findings from RQ2–4"; "strengthens our confidence in the generalizability of our main results to other solvers and analysis queries on Linux"
    runtime(sat, linux, all-queries, pop=NonWinners) = 2.94× vs pop=Winners @ p10 c2 l42-45 -- "typically slower across all queries (by factor 2.94 in the median)"
      stat: median=2.94
      wins(runtime, sat, linux, pop=NonWinners) = 0/16 vs Kissat[y2020] @ p10 c2 l49-50 -- "no non-winning solver outperforms Kissat from 2020"
    runtime(sat, linux, pop=NonWinners) increasing-in year @ p10 c2 l45-48 -- "they also age considerably"
      slowdown(sat, linux, yearly, pop=NonWinners) ∈ [4, 34]% @ p10 c2 l46-47 -- simple SAT query
        stat: median=16.2
      slowdown(sat, linux, yearly, pop=NonWinners, Optimal) ≈ 4% @ p10 c2 l47-48
      slowdown(sat, linux, yearly, pop=NonWinners, Historic) ≈ 5% @ p10 c2 l47-48
      slowdown(sat, linux, yearly, pop=NonWinners, BlackHoleSAT) = 4.2% @ p10 c2 l50-54
      slowdown(sat, linux, yearly, pop=NonWinners, Tinisat) = 4.9% @ p10 c2 l50-54
    runtime(sat, linux, latest, pop=NonWinners, BlackHoleSAT) = 3.2× vs Kissat @ p10 c2 l50-53 -- simple SAT query on the latest kernel version
    runtime(sat, linux, latest, pop=NonWinners, Tinisat) = 3.6× vs Kissat @ p10 c2 l50-53
    ~ runtime(sat, linux, future, pop=NonWinners, {BlackHoleSAT,Tinisat}) < runtime(sat, linux, future, Kissat) @ p10 c2 l54-55 -- "these solvers have potential to outperform Kissat in the future, similar to Sat4j"
      ~ because: slowdown(sat, linux, yearly) ≤ 4.9% @ p10 c2 l53-54 → runtime(sat, linux, future) < runtime(sat, linux, future, Kissat)
    runtime(sat, linux, implementation=simple, pop=NonWinners) = shown vs implementation=complex @ p10 c2 l55-58 -- "simple solvers can compete surprisingly well with complex ones": BlackHoleSAT 1100 and Tinisat 600 SLOC
    ~ runtime(sat, linux, pop=NonWinners) independent-of query-type @ p10 c2 l26-32 p11 c1 l18-21 -- feature consistency (50 features, two queries each) and partial configurations (25 pairs, four queries each) "confirm these observations without major deviations, which suggests that these types of queries are not fundamentally harder or easier to solve on Linux"

# §1 contributions, §4, §5.2 — the longitudinal evaluation
provide(evaluation)
  provide(evaluation(linux)) @ §1 p2 c1 l4-13 §5.2 p7 c1 l38-48 -- contributions: yearly Linux snapshots 2002–2024, historic winning solvers, FeatureIDE's Sat4j versions, runtime of every solver on every version, automated evaluation in torte published as a reproduction package
    count(linux, feature-models, yearly) = 23 @ §4.2.1 p5 c1 l73-80 table2 p5 fig2 p5 -- 2002–2024, one per year, each for x86 and arm; experiment 2 uses 16 years (2009–2024)
    count(linux, solvers, source=competition) = 23 @ §4.2.4 p5 c2 l75-83 table2 p5 -- single best solver of each competition's main track
    count(linux, solvers, source=museum) = 21 @ p6 c1 l26-27 -- compiler-controlled SAT museum builds by Biere et al.
    count(linux, solvers, source=featureide) = 3 @ p6 c1 l16-20 table2 p5 -- the Sat4j versions FeatureIDE shipped; upgraded only twice since 2009
    count(linux, queries, sat) ≈ 500K @ §5.2 p7 c1 l49-51 -- "roughly six weeks (more than five weeks spent on roughly 500,000 SAT queries in total)"
    time(linux, evaluation) ≈ 6 weeks @ p7 c1 l49-51
    count(linux, queries, sat, pop=NonWinners) ≈ 100K @ §5.4 p10 c2 l32-34 -- "about five days of solving time"
    count(linux, timeouts, sat) = 0 @ p7 c1 l53-54 -- "the 20-minute timeout is never hit"
    share(linux, feature-models, satisfiable) = all @ p7 c1 l54-56 -- "all feature models are found to be satisfiable by every SAT solver"
    share(linux, feature-models, extracted) = all @ p7 c1 l51-52
    count(linux, transformation-failures) = 1 @ p7 c1 l52-53 p7 l75-76 -- Linux v6.12 arm: the KClause formula cannot be transformed by KConfigReader (reproducible Scala exception)

# §2 — background carried over from cited studies
characterize(complexity)
  characterize(complexity(linux)) @ §2.1 p2 c1 l47-60 fig1a p3 -- "The Linux kernel's feature model has grown considerably in complexity over the last two decades"
    count(linux, features) increasing-in year @ p2 c1 l51-60 fig1a p3 -- "grown approximately linearly over time"
      stat: test=pearson model=linear effect=r=0.99 p<0.001
      artifact: cite [81] = number of features, r=.99
    sloc(linux) increasing-in year @ p2 c1 l51-60 fig1a p3
      stat: test=pearson model=linear effect=r=0.98 p<0.001
      artifact: cite [81] = source lines of code, r=.98
    growth(linux, features, yearly) > 800 @ p2 c2 l4-5 -- "over 800 new features per year since 2002"
    growth(linux, sloc, yearly) ≈ 1M @ p2 c2 l4-5 -- "about one million source lines of code"
    count(linux, features) > 20K @ §1 p1 c2 l20
    share(linux, features, propositional) ≈ 96% @ §2.4 p3 c2 l54-56
      artifact: cite [15,81,100] = propositional fragment of the kernel's feature model
characterize(performance)
  characterize(performance(sat-solving)) @ §2.3 p2 c2 l50-65 p3 c1 l44-63 fig1b p3 -- "SAT solvers have become considerably more time-efficient over the last two decades"
    runtime(sat-solving, satcomp2022) decreasing-in solver-year @ fig1b p3 p3 c1 l46-59 -- on fixed hardware, "purely due to algorithmic advances"
      artifact: cite [19] = SAT museum cactus plot on the SAT Competition 2022 benchmark
    interval(sat-solving, leap) ∈ [3, 5] years @ p3 c1 l52-53 -- "a new leap in performance every 3–5 years"
      artifact: cite [19] = leaps in solver performance
    runtime(sat-solving, linux, year=2010) ≈ 0.5 s @ §3 p4 c1 l11-12 -- "a typical satisfiability check requires half a second on a standard computer" (as of 2010)
      artifact: cite [87] = typical satisfiability check on Linux
characterize(practice)
  characterize(scalability(analyses, linux)) @ §3 p4 c1 l13-34 -- "many nontrivial analyses are challenging or even intractable on Linux"
    scalability(analyses, linux, repeated-queries) decreasing-in runtime @ p4 c1 l15-18 p8 c2 l65-68 -- a median query of 10 versus 100 ms "might make the difference in scalability"; runtimes over one second "severely hamper repeated SAT queries often encountered in practice"
      artifact: cite [71,113,133] = analyses built on repeated SAT queries
    scalability(analyses, linux, parsing, benchmark=linux) = 85 h vs benchmark=busybox @ p4 c1 l18-22 -- BusyBox is parsed and type checked in roughly one hour; type checking all Linux variants "has not been successful yet"
      artifact: cite [71] = SAT-assisted parsing of BusyBox and Linux
    scalability(analyses, linux, sharp-sat) = decades-old-versions @ p4 c1 l39-42 -- counting valid configurations with #SAT "is currently limited to decades-old kernel versions"
      artifact: cite [68,81] = #SAT on Linux
  characterize(effort(maintenance, solver-exchange, featureide)) @ §5.3.10 p10 c1 l55-58
    effort(maintenance, solver-exchange, featureide, Pragmatic) ? @ p10 c1 l56-58 -- "sticking to Sat4j for fifteen years turned out to be remarkably future-proof, performance-wise, and minimized maintenance costs"; no maintenance cost is measured

# Novelty (§3, §6, §7)
novel(study)
  novel(study(evolution, propositional-formulas)) vs [19,42] @ §3 p4 c2 l15-17 §6 p11 c2 l4-6 p11 c2 l7-27 §7 p11 c2 l39-41 -- "we are not aware of any study that investigates the long-term evolution of propositional formulas"; the SAT museum [19] fixes instances and varies solvers, Fichte et al. [42] vary hardware; this study varies solvers and instances and tests the compiler as a confounder that [19] only hypothesises about
  novel(study(longitudinal, feature-model)) @ §3 p3 c2 l84 p4 c1 l4-7 -- "the Linux kernel is likely the only product line that is suited for a longitudinal study"
    study(longitudinal, feature-model, candidates=published-product-lines) = 1 @ p4 c1 l4-7 -- number of published product lines that qualify (Linux); history back to 2002 matching the documented history of SAT solving; "We are not aware of any other published product line that fits this criterion"

# §5.3 discussions, §5.5 — insights and recommendations
recommend(practice)
  recommend(choice(solver, linux)) @ §5.3.9 p10 c1 l25-27 -- "researchers should rely on Kissat if performance is key"
    choice(solver, linux, performance=key) = kissat @ p10 c1 l25-27 -- "Kissat is currently the state of the art for analyzing (any version of) the feature model of the Linux kernel"
      because: frequency(fastest, linux, kissat) = some @ fig5c p9 → choice(solver, linux) = kissat
    choice(solver, linux, performance=key, predictable) = kissat-before-2024 @ p10 c1 l71-72 -- footnote 17: "We recommend to use Kissat from before 2024, which are more predictable"
      because: predictability(runtime, sat, linux, kissat2024) = low @ p9 c1 l78-83 → choice(solver, linux, predictable) = kissat-before-2024
  recommend(choice(extractor, linux)) @ §5.3.2 p7 c2 l29-31
    choice(extractor, linux) depends-on use-case @ p7 c2 l29-31 -- "As the desired semantics depend on the concrete analysis use case, no extractor is clearly preferable"
  recommend(choice(transformation, linux)) @ §5.3.3 p7 c2 l46-47
    choice(transformation, linux) depends-on extractor @ p7 c2 l46-47 -- "the preferable CNF transformation depends on the chosen extractor"
  recommend(variability(linux, growth)) @ §5.5 p11 c1 l38-40 §4 p4 c1 l50-54 -- kernel developers "can aim to reduce variability, or at least limit its growth more"; "often called for, but rarely practiced consequently"
  recommend(solver(sat, improvement)) @ §5.5 p11 c1 l41-45 -- automated reasoning researchers "can further improve SAT solvers"; "Kissat exemplifies how such disruptive innovations can temporarily offset the yearly slowdown"
  recommend(benchmarks(sat-competition, product-lines)) @ p11 c1 l45-46 -- "SAT researchers can consider including Linux and other product lines in their competition benchmarks"
  recommend(interfaces(standardized, product-line-tools)) @ p11 c1 l47-50 -- "make their product-line tools comply with standardized interfaces (e.g., IPASIR)", allowing "seamless upgrades and exchanges of SAT solvers"
    because: interfaces(solvers, tools) = non-standardized @ p4 c2 l55-57 → effort(solver, upgrade) = high @ p4 c2 l57-60 → interfaces(standardized, product-line-tools) = needed
  recommend(regressions(performance, solver-upgrade)) @ p11 c1 l50-51 -- after an upgrade, "check for performance regressions (cf. RQ3.1)"
  recommend(analyses(compositional, knowledge-compilation)) @ p11 c1 l51-54 -- compositional analyses "cut the feature model into smaller, simpler pieces"; knowledge compilation "can mitigate performance loss due to repeated SAT queries"
