paper: loopscc_summarizing_complex_multi_br
title: LoopSCC: Summarizing Complex Multi-branch Nested Loops via Periodic Oscillation Interval
venue: ICSE 2026
paper-version: arXiv 2411.02863v1 (preprint "LoopSCC: Towards Summarizing Multi-branch Loops within Determinate Cycles", 20 pp; page space of this file)
system: LoopSCC
name: system LoopSCC — SCC-based loop summarizer: inside-out nesting elimination, SPath graph contracted by SCC into a CSG, oscillatory intervals for high-order SCCs (Python 3.12, z3 4.13, sympy)
name: baseline CBMC — bounded model checker [16]; abstract interpretation
name: baseline CPAchecker — configurable software verifier [7]; abstract interpretation
name: baseline VeriAbsL — strategy-prediction reachability verifier [18], SV-COMP 2024 ReachSafety winner; abstract interpretation
name: baseline ICRA — interprocedural compositional recurrence analysis [29]; abstract interpretation
name: baseline Proteus — loop summarizer for multi-path loops with simple cycles via a path dependency automaton [46]
name: baseline WSummarizer — loop summarizer combining loop unwinding with Proteus [9]
name: baseline LESE — single-branch loop summarization in symbolic execution [39]
name: baseline APLS — single-branch loop summarization [25]
name: baseline APC — single-branch loop summarization [42]
name: baseline KLEE — symbolic execution engine [13]
name: config loopscc — KLEE with the program's loops replaced by LoopSCC summaries
name: benchmark c4b — C4B loop benchmark [14]
name: benchmark svcomp24 — SV-COMP 2024 loop categories (loop-acceleration, loop-crafted, loop-new, loops, loop-zilu, loop-simple)
name: term scc-order — number of SPath nodes in an SCC of the CSG; high = more than one node, low = 0- or 1-order
name: term oscillatory-interval — value interval closed under the SPath operations of an SCC (Definition 9)
name: term inductiveness-trap — iteration counts that become non-inductive functions (floor, exponentiation, logarithm) of the inputs
name: term connected-cycle — several branch cycles sharing nodes, so the jump target after a branch finishes is not fixed
name: term irregular-transitions — branch-to-branch jumps that do not form one simple cycle
name: term j-intervals — value intervals that make an SPath jump to another node of the same SCC
name: term pp — percentage points
pop: C4B — C4B loop programs without memory-related operations (36 reduced to 30); 1k random inputs each n=30 sampling=filtered
pop: SVCOMP — SV-COMP 2024 loop-category tasks without memory-related operations n=107 sampling=filtered
pop: Algorithms — integer division (cohendiv), factorization (fermat), GCD, LCM, square root [20] n=5 sampling=purposive
pop: Loops — LLVM-IR loops of Bitcoin, musl and Z3 without memory-related operations n=7406 sampling=census
family: theory — summarizability, soundness, decidability, complexity, subintervals
family: technique — technique, semantics
family: cost — time, memory
family: analysis — coverage
family: mechanism — constraints, restrictions, operation, recursion, expression, iterations, summary, shape, search, cycles, methods, selection, periodicity, structure, values, operations, revisits, synthesis

novel(support(loop, multi-branch)) vs LESE, APLS, APC, Proteus, WSummarizer @ abstract p1 l20-24 §1 p2 l45-49 §7.1 p18 l9-11 -- first summarization by determinate cycles for multi-branch loops with irregular branch-to-branch transitions
  support(loop, multi-branch, irregular-transitions, {LESE, APLS, APC, Proteus, WSummarizer}) = none @ abstract p1 l20-22 §2 p4 l42-44 -- "only suitable for single-branch loops or multi-branch loops with simple cycles"; argued with the Fig. 1 examples
    support(loop, multi-branch, irregular-transitions, inductiveness-trap, {Proteus, WSummarizer}) = none @ §2 p4 l29-38 fig1 p3 l34-50 -- Fig. 1(c): the iteration count N = floor((60-x)/11) is non-inductive
      because: expression(iterations, parameterized) = non-inductive @ p4 l30-35 → support(loop, inductiveness-trap) = none
      defines: inductiveness trap — simple addition, subtraction, multiplication and division yield non-inductive functions (floor, exponentiation, logarithm) when the number of loop iterations is summarized (p4 l35-38)
    ! support(loop, multi-branch, irregular-transitions, connected-cycle, WSummarizer) ? @ §5.1.3 p12 l38-39 §7.1 p17 l48-50 -- the baseline list says WSummarizer handles the connected-cycle issue of §2, against §2 p4 l39-41 "makes the current methods ineffective"
  support(loop, multi-branch, irregular-transitions, LoopSCC) = shown vs Proteus, WSummarizer @ §5.1.4 p12 l44-46 fig7a p14 l17-30 -- custom_4 (inductiveness trap and connected cycles) summarized; Proteus and WSummarizer fail on it
    because: search(oscillatory-interval) independent-of connected-cycle @ §4.3 p10 l43-45 → cycles(execution, scc-order=high) = determinate @ §8 p18 l34-37 → support(loop, multi-branch, irregular-transitions) = covered
    defines: oscillatory interval — an enclosed interval [a, b] under the SPath operations: a pre-variable in [a, b] still lies in [a, b] after the operation (Definition 9, p10 l4-6)

propose(technique)
  propose(technique(summarization, loop))
    technique(summarization, loop, scc, LoopSCC) ? @ abstract p1 l23-32 §4.1 p7 l15-40 fig3 -- inside-out conversion of nested loops; SPath graph contracted by SCC into the CSG; loop summary as a combination of SCC summaries (0-, 1-, high-order)
    technique(summarization, loop, dynamic-programming, spath-conditions, LoopSCC) ? @ §1 p3 l19-21 §4.3.1 p8 l40-45 -- improved dynamic programming finds the iteration count of 1-order SCCs
    technique(summarization, loop, oscillatory-interval, search, LoopSCC) ? @ §4.3.2 p10 l33-36 -- Algorithm 3: iterative convergence from the J-Interval nodes
preserve(semantics(loop))
  semantics(loop, equivalence, LoopSCC) = exact vs CBMC, CPAchecker, VeriAbsL, ICRA @ abstract p1 l18-20 §1 p2 l6-17 §7.2 p18 l27-29 -- concrete interpretation is semantically equivalent; abstract interpretation over- or under-approximates

characterize(decidability(semantics, loop))
  decidability(semantics, loop, concrete) = undecidable @ §1 p2 l19-24 -- only certain loop structures admit concrete semantic interpretation
    artifact: cite [38] = Rice's theorem
    artifact: cite [19] = the halting problem

provide(summarizability(scc, scc-order=high))
  summarizability(scc, scc-order=high, as-low-order) = proven @ §4.3.2 p10 l22-31 -- Theorem 1: if the oscillatory interval covers all J-Intervals and splits into finitely many periodic subintervals -- SPECFAIL:EVIDENCE-KIND
    assume: coverage(oscillatory-interval, j-intervals) = all @ p10 l22
    assume: subintervals(oscillatory-interval, periodic) = finite @ p10 l23

bound(subintervals(periodic, scc, scc-order=high))
  subintervals(periodic, scc, scc-order=high) ≤ values(oscillatory-interval) @ §4.3.2 p10 l37-42 -- Theorem 2: at most N periodic subintervals when the interval holds finitely many (N) values -- SPECFAIL:EVIDENCE-KIND
    because: operations(oscillatory-interval) = enclosed @ p10 l39 → revisits(nodes, n-executions) ≥ 1 @ p10 l39-41 → subintervals(periodic, scc) ≤ values(oscillatory-interval)
    artifact: cite [45] = the pigeonhole principle

bound(complexity(summary, scc, scc-order=high))
  complexity(summary, scc, scc-order=high, time) ∝ values-in-interval @ §4.3.2 p11 l45-47 -- "both O(T)" for time and space, T = number of values in the oscillatory interval -- SPECFAIL:OTHER

provide(soundness(summarization))
  soundness(summarization, loop, LoopSCC) ? @ §1 p3 l25-28 -- "not only theoretically sound and effective"; Theorems 1-2 cover the high-order SCC reduction only

improve(quality)
  improve(accuracy(summarization, loop))
    accuracy(summarization, loop, c4b, pop=C4B, {LoopSCC, CBMC, CPAchecker, ICRA, VeriAbsL, WSummarizer, Proteus}) ∈ [62.3, 100]% @ §5.1.4 table1 p13 l4-42 -- #A: mean accuracy over each tool's successfully executed cases; 1k random inputs per case, 5-minute limit, about 1M iterations
      accuracy(summarization, loop, c4b, pop=C4B, LoopSCC) = 100% vs CBMC, CPAchecker, ICRA, VeriAbsL, WSummarizer, Proteus @ abstract p1 l32-35 §1 p3 l7-10 §5.1.4 p12 l40-42 table1 p13 l39 -- "outperforming all the baselines"
        stat: n=28 mean=100
        ! accuracy(summarization, loop, c4b, pop=C4B, n=30, LoopSCC) = 93.3% @ table1 p13 l7-36 -- mean over all 30 rows including the two 0% rows (IDs 27, 29); the headline 100% excludes the failures
      accuracy(summarization, loop, c4b, pop=C4B, CBMC) = 62.3% @ table1 p13 l39 -- 30 successful cases
      accuracy(summarization, loop, c4b, pop=C4B, CPAchecker) = 69.1% @ table1 p13 l39 -- 30 successful cases
      accuracy(summarization, loop, c4b, pop=C4B, ICRA) = 86.0% @ table1 p13 l39 p13 l47 -- 29 successful cases; highest of the abstract interpreters
      accuracy(summarization, loop, c4b, pop=C4B, VeriAbsL) = 72.9% @ table1 p13 l39 -- 29 successful cases
      accuracy(summarization, loop, c4b, pop=C4B, WSummarizer) = 88.5% @ table1 p13 l39 -- 16 successful cases
        accuracy(summarization, loop, c4b, pop=C4B, WSummarizer) = +2.5 pp vs max{CBMC, CPAchecker, ICRA, VeriAbsL} @ §5.1.4 p13 l45-48 -- the worst concrete summarizer beats the best abstract interpreter (86.0%)
          because: semantics(loop, abstraction) = approximate @ p12 l47 → accuracy(summarization, loop) = lower
      ! accuracy(summarization, loop, c4b, pop=C4B, Proteus) = 100% @ table1 p13 l39 -- 23 successful cases; ties LoopSCC on #A, against "outperforming all the baselines" (p3 l8-10)
    accuracy(summarization, loop, c4b, pop=C4B, high=90%, LoopSCC) = 28/30 vs Proteus, ICRA @ table1 p13 l38 -- #H: cases with accuracy above 90%; Proteus and ICRA 23, CPAchecker 17, VeriAbsL 15, WSummarizer 10, CBMC 4

find(bugs)
  find(bugs(nondeterminism))
    bugs(nondeterminism, output, WSummarizer) = shown @ §5.1.4 p13 l48-50 -- the same input run twice can give different outputs
      ~ because: constraints(expressions, implementation) = missing @ p13 l50-51 → restrictions(variable-values) = inadequate → bugs(nondeterminism, output) = present

improve(generality)
  improve(support(loop))
    support(loop, c4b, pop=C4B, LoopSCC) = 28/30 vs Proteus, WSummarizer @ §5.1.4 p12 l42-44 table1 p13 l37 -- #S: accuracy not 0%; "a wider range of loop types"
      support(loop, c4b, pop=C4B, LoopSCC) = +5 cases vs Proteus @ p12 l44
      support(loop, c4b, pop=C4B, LoopSCC) = +12 cases vs WSummarizer @ p12 l44
      support(loop, c4b, pop=C4B, Proteus) = 23/30 @ table1 p13 l37
      unless: operation(loop, nested, floor) = present @ §5.1.4 p14 l4-10 fig6 -- t27 (ID 27): the eliminated inner loop leaves a floor computation
      unless: recursion(loop, multivariate) = present @ p14 l11-13 fig7c -- t30 (ID 29): x_n = y_(n-1), y_n = x_(n-1) - 1, not implemented
    support(loop, c4b, pop=C4B, WSummarizer) = 16/30 @ table1 p13 l37
    support(loop, c4b, pop=C4B, LoopSCC) = -1 cases vs min{CBMC, CPAchecker, ICRA, VeriAbsL} @ §5.1.4 p12 l47-49 table1 p13 l37 -- abstract interpreters execute 30, 30, 29, 29 cases but "lose partial program semantics"
      because: semantics(loop, abstraction) = approximate @ p12 l47 → support(loop) = wider @ p13 l45-46

improve(accuracy(verification))
  accuracy(verification, svcomp24, pop=SVCOMP, {LoopSCC, CBMC, CPAchecker, VeriAbsL, Proteus}) ∈ [19.6, 86]% @ §5.2.4 fig8 p15 l12-37 -- share of the 107 tasks verified correctly; ICRA and WSummarizer could not be applied (p15 l4-8)
    accuracy(verification, svcomp24, pop=SVCOMP, LoopSCC) = 86% vs max{CBMC, CPAchecker, VeriAbsL, Proteus} @ §1 p3 l10-12 §5.2.4 p15 l40-41 fig8 p15 l13
      accuracy(verification, svcomp24, pop=SVCOMP, LoopSCC) = +10.3 pp vs VeriAbsL @ §1 p3 l11-12 p15 l40-41 -- paper writes "by 10.3%"; 86 - 75.7
      unless: operation(loop, nonlinear) = present @ p15 l41-44 → expression(closed-form) = unrepresentable -- square or division in phases_2-1, phases_2-2, underapprox; incomplete implementation
    accuracy(verification, svcomp24, pop=SVCOMP, VeriAbsL) = 75.7% @ fig8 p15 l14
    accuracy(verification, svcomp24, pop=SVCOMP, Proteus) = 72% @ fig8 p15 l15
      accuracy(verification, svcomp24, pop=SVCOMP, Proteus) = -3.7 pp vs VeriAbsL @ p15 l45-46 -- "slightly worse"
        because: methods(summarization, verifier) = multiple @ p15 l46-47 → selection(method, machine-learning) = per-task → accuracy(verification) = higher
    accuracy(verification, svcomp24, pop=SVCOMP, CPAchecker) = 60.8% @ fig8 p15 l21
    accuracy(verification, svcomp24, pop=SVCOMP, CBMC) = 19.6% @ fig8 p15 l27

reduce(time(symbolic-execution))
  time(symbolic-execution, program, pop=Algorithms, KLEE[loopscc]) ∈ [1.13, 1.32] s vs KLEE @ §1 p3 l12-14 §5.3.2 p16 l24-26 fig9a p16 l7-17 -- "from initially several minutes or even hours to around 1 second"; inputs bounded to [0, 10k] (one variable) or [0, 100] (two) by klee_assume
    time(symbolic-execution, program=cohendiv, pop=Algorithms, KLEE[loopscc]) = 1.15 s vs KLEE @ fig9a p16 l11
      time(symbolic-execution, program=cohendiv, pop=Algorithms, KLEE) = 896 s @ fig9a p16 l11 -- 14 m 56 s
    time(symbolic-execution, program=fermat, pop=Algorithms, KLEE[loopscc]) = 1.32 s vs KLEE @ fig9a p16 l12
      time(symbolic-execution, program=fermat, pop=Algorithms, KLEE) = 17340 s @ fig9a p16 l12 -- 04 h 49 m
    time(symbolic-execution, program=gcd, pop=Algorithms, KLEE[loopscc]) = 1.24 s vs KLEE @ fig9a p16 l13
      time(symbolic-execution, program=gcd, pop=Algorithms, KLEE) = 1196 s @ fig9a p16 l13 -- 19 m 56 s
    time(symbolic-execution, program=lcm, pop=Algorithms, KLEE[loopscc]) = 1.31 s vs KLEE @ fig9a p16 l14
      time(symbolic-execution, program=lcm, pop=Algorithms, KLEE) = 1576 s @ fig9a p16 l14 -- 26 m 16 s
    time(symbolic-execution, program=sqrt, pop=Algorithms, KLEE[loopscc]) = 1.13 s vs KLEE @ fig9a p16 l15
      time(symbolic-execution, program=sqrt, pop=Algorithms, KLEE) = 1.79 s @ fig9a p16 l15
      time(symbolic-execution, program=sqrt, pop=Algorithms, KLEE) increasing-in input-range @ §5.3.2 p16 l29-31 fig9b p16 l4-19 -- "grows significantly"
        because: iterations(loop) increasing-in input-range @ p16 l32-33 → time(symbolic-execution) increasing-in input-range
      time(symbolic-execution, program=sqrt, pop=Algorithms, KLEE[loopscc]) independent-of input-range @ p16 l31-33 fig9b p16 l4-19 -- "relatively stable execution times"
        because: summary(loop, closed-form) independent-of iterations @ p16 l32-33 → time(symbolic-execution) independent-of input-range
    time(symbolic-execution, program, pop=Algorithms, KLEE[loopscc]) independent-of baseline-time @ §5.3.2 p16 l25-27 -- "roughly consistent" whatever KLEE alone needs
      because: time(symbolic-execution, loop) = dominant @ p16 l27-28 → time(symbolic-execution, residual-code) = negligible → time(symbolic-execution, program) independent-of baseline-time

increase(coverage(symbolic-execution))
  coverage(symbolic-execution, KLEE[loopscc]) ? vs KLEE @ §1 p3 l12-14 -- "significantly improves the analysis efficiency and coverage"; RQ3 reports time only

improve(support(loop, real-world))
  support(loop, real-world, pop=Loops, LoopSCC) = 6038/7406 @ abstract p1 l35-36 §1 p3 l14-17 §5.4.2 p16 l53-54 -- 81.5%; "outstanding scalability"
    share(loop, real-world, pop=Loops, scc-order=low) = 4687/7406 @ §5.4.2 p16 l49-50 table2 p17 l10 -- 63.3% without any high-order SCC
      because: shape(loop, real-world) = single-branch-for @ p16 l50 → share(loop, real-world, scc-order=low) = most
      share(loop, real-world, pop=Loops, scc-order=low, program=bitcoin) = 816/1437 @ table2 p17 l7 -- 56.8%
      share(loop, real-world, pop=Loops, scc-order=low, program=musl) = 165/241 @ table2 p17 l8 -- 68.5%
      share(loop, real-world, pop=Loops, scc-order=low, program=z3) = 3706/5728 @ table2 p17 l9 -- 64.7%
    share(loop, real-world, pop=Loops, scc-order=high) = 2719/7406 @ p16 l50-51 table2 p17 l10 -- 36.7%
      share(loop, real-world, pop=Loops, scc-order=high, interval=finite) = 2520/2719 @ p16 l50-51 table2 p17 l10-11 -- 92.7%; finite oscillatory interval = fewer than 1M values
        share(loop, real-world, pop=Loops, scc-order=high, interval=finite, program=bitcoin) = 548/621 @ table2 p17 l7 -- 88.2%
        share(loop, real-world, pop=Loops, scc-order=high, interval=finite, program=musl) = 69/76 @ table2 p17 l8 -- 90.8%
        share(loop, real-world, pop=Loops, scc-order=high, interval=finite, program=z3) = 1903/2022 @ table2 p17 l9 -- 94.1%
    count(loop, real-world, pop=Loops, nested, closed-form=unavailable) = 1169 @ p16 l51-53 -- "1,169 of these programs contain complex nested loops"; 4687 + 2520 - 1169 = 6038
      because: structure(loop, nested) = complex @ p16 l52 → expression(recurrence, closed-form) = underivable → count(loop, nested, closed-form=unavailable) = 1169

bound(support(loop))
  ~ support(loop, scc-order=high, interval=infinite, LoopSCC) = none @ §6.1 p17 l16-21 fig5b -- "may not present excepted periodicity, making LoopSCC invalid"; e.g. x real-valued in Fig. 5(b)
    ~ because: values(oscillatory-interval) = infinite @ p17 l17-18 → periodicity(execution) = absent → support(loop, scc-order=high) = none
  support(loop, nested, LoopSCC) = some @ §6.2 p17 l24-30 -- "can only summarize a subset of nested loops"
    because: expression(summary, inner-loop) = iteration-variables @ p17 l25-26 → expression(outer-loop, closed-form) = hard @ p17 l28-29 → support(loop, nested) = some
    ~ unless: synthesis(summary, inner-outer) = applied @ p17 l30-32 -- "a possible solution", future work

bound(cost(summarization, real-world))
  time(summarization, real-world, interval=finite, pop=Loops, LoopSCC) < 1 s @ §5.4.1 p16 l46-48 -- average per loop
  memory(summarization, real-world, interval=finite, pop=Loops, LoopSCC) < 300 KB @ p16 l47-48 -- average per loop
