paper: eurosys2022-safepm
title: SafePM: A Sanitizer for Persistent Memory
venue: EuroSys 2022
system: SafePM
name: system SafePM — a memory-safety sanitizer for persistent memory, built on PMDK and AddressSanitizer with persistent shadow memory
name: baseline PMDK — the unmodified Persistent Memory Development Kit (native PM performance)
name: baseline ASan — AddressSanitizer on volatile memory (the guarantee SafePM carries over to PM)
name: benchmark pmembench — PMDK's microbenchmark suite: persistent indices (ctree, btree, rbtree, rtree, hashmap) and PM operations (alloc, realloc, free)
name: benchmark pmemkv — the pmemkv key-value store, cmap engine
name: benchmark ripe — the RIPE buffer-overflow attack suite (attacks classified Always / Sometimes / Never successful)
name: benchmark pool — creating and opening a PM pool (a one-time operation)
name: benchmark recovery — recovering a pool after a crash
name: config noasan — SafePM's wrappers only, ASan disabled ("SafePM w/o ASan" in the paper)
name: config partial — partial safety coverage: only a stated fraction of objects is protected
paper-file: appendix-paper-examples/3492321.3519574.pdf
artifact-dir: appendix-paper-examples/artifacts/eurosys2022-safepm/repo
appendix: in-paper §A, pp. 523-524; claims C1-C4, experiments E1-E5; entry points under artifact_evaluation/, figures drawn by figure_N.sh from benchmarks/*/results
note: static inspection 2026-09-16; no reference numbers are shipped, so no data: line carries a value — the scripts plot what they measure and the reader compares by eye

provide(safety)
  provide(safety(memory, persistent))
    detections(memory, persistent, ripe, SafePM) = same vs ASan @ C2 E3 §6.4 table5 p518 -- 27 Always / 1 Sometimes / 1306 Never for both; 3 repeats, gcc 9.3.0
      note: the appendix labels this claim "Efficiency" although it is a safety-equivalence claim; the artifact prints the table with table_4.sh, while in the camera-ready paper the RIPE results are Table 5 and Table 4 is space overhead
      artifact: script artifact_evaluation/run_ripe.sh
      artifact: script benchmarks/ripe/run-variants.sh (variants include memcheck, which stops 35 fewer attacks than SafePM)
      artifact: script artifact_evaluation/table_4.sh (prints Always / Sometimes / Never per variant from benchmarks/ripe/results; no expected values)
    safety(memory, persistent, SafePM) ? @ C1 §4.3 p513-514 -- "comprehensive memory safety, both temporal and spatial"; temporal safety without a quarantine, intra-object overflows not detected
      artifact: none artifact_evaluation/ (no experiment beyond RIPE addresses the safety summary; E1 and E2 are performance runs)

preserve(correctness)
  preserve(correctness(memory, persistent))
    crash-consistency(memory, persistent, SafePM[noasan]) = preserved @ C3 E4 §6.5 p518 -- for PM data and the safety metadata; validated with pmemcheck and memcheck
      note: the claim names SafePM; the paper validates the variant with ASan disabled
      artifact: script artifact_evaluation/run_crash_consistency.sh
      artifact: script benchmarks/crash_consistency/run-variants.sh
      artifact: script artifact_evaluation/valgrind_summary.sh (tails each results file; no expected output stated)
    errors(memory, persistent, pmembench, SafePM[noasan]) = 0 @ §6.5 p518 -- pmemcheck and memcheck over the persistent indices (10,000 ops) and the PM-operations benchmark; none beyond unmodified PMDK
      artifact: script benchmarks/crash_consistency/run-variants.sh

find(bugs)
  find(bugs(memory, persistent))
    bugs(memory, persistent, pmdk, SafePM) = 2 @ C4 E5 §6.7 p518 -- previously unreported: an off-by-one overflow in the btree example (btree_map.c:378, PMDK 1.9.2) and an invalid free in pmembench's transactional benchmark (pmemobj_tx.cpp:295)
      artifact: script artifact_evaluation/reproduce_bugs.sh
      artifact: script benchmarks/bugs/safepm_bugs.sh (expected: an ASan report and a failed assertion)
      ! artifact: none artifact_evaluation/run_reproduce_bugs.sh (E5 names ./run_reproduce_bugs.sh; the script is reproduce_bugs.sh)

bound(overhead)
  bound(overhead(safety, memory))
    bound(overhead(safety, memory, persistent))
      slowdown(safety, memory, persistent, pmembench, SafePM) ∈ [1.16, 2.00]× vs PMDK @ C1 E1 §6.2 fig3 p515 -- persistent indices, 1M ops, 8 B keys, uniform, 16 B red zones, ≥3 repeats
        slowdown(safety, memory, persistent, pmembench, op=insert, SafePM) ∈ [1.68, 2.00]× vs PMDK @ fig3 p515
        slowdown(safety, memory, persistent, pmembench, op=get, SafePM) ∈ [1.16, 1.50]× vs PMDK @ fig3 p515
        slowdown(safety, memory, persistent, pmembench, op=remove, SafePM) ∈ [1.68, 1.87]× vs PMDK @ fig3 p515
        slowdown(safety, memory, persistent, pmembench, SafePM[noasan]) < 1.20× vs PMDK @ fig3 p515 -- except rtree insert (1.34×)
        artifact: script artifact_evaluation/run_pmembench.sh (variants asan, pmdk, safepm, wrappers_only; results in benchmarks/pmembench/results)
        artifact: script artifact_evaluation/figure_3.sh (import_pmembench.sh → plot_utils/generate_plots.py → plots/figure3.pdf; no comparison to the paper's values)
      slowdown(safety, memory, persistent, pmemkv, SafePM) ∈ [1.20, 2.55]× vs PMDK @ C1 E2 §6.2 fig4 p516 -- cmap engine, 1M entries, 10M ops, 16 B keys, 1 KB values, 1-24 threads
        artifact: script artifact_evaluation/run_pmemkv.sh (results in benchmarks/pmemkv/results)
        artifact: script artifact_evaluation/figure_4.sh
      slowdown(safety, memory, persistent, pmembench, op=alloc, SafePM) ∈ [2.4, 5.8]× vs PMDK @ C1 fig5 p516 -- atomic and transactional allocation, 64 B-16 KB objects, 100K ops, 10 repeats; decreasing in object size
        artifact: script artifact_evaluation/figure_5.sh
      slowdown(safety, memory, persistent, pmembench, op=realloc, SafePM) ∈ [1.85, 2.25]× vs PMDK @ fig5 p516
        artifact: script artifact_evaluation/figure_5.sh
      slowdown(safety, memory, persistent, pmembench, op=free, SafePM) ∈ [3.5, 7.0]× vs PMDK @ fig5 p516
        artifact: script artifact_evaluation/figure_5.sh
      slowdown(safety, memory, persistent, pool, op=open, SafePM) ≤ 3× vs PMDK @ C1 fig6 p517 -- ≈30 ms vs 10 ms for 256 MB-128 GB pools; pool creation grows with pool size
        artifact: script artifact_evaluation/figure_6.sh
      slowdown(safety, memory, persistent, pmembench, hashmap, SafePM[partial]) decreasing-in unsafe-objects vs PMDK @ C1 §6.6 fig7 p518 -- insert/remove stay above 1× at 100% unsafe objects because ASan still intercepts malloc/free; get reaches 1×
        note: the appendix cites §6.2 for this figure; it is in §6.6
        artifact: script artifact_evaluation/figure_7.sh
      latency(safety, memory, persistent, recovery, SafePM) ≈ +10 ms vs PMDK @ §6.3 table3 p517 -- 25.44-29.79 ms vs 15.00-19.13 ms, 4 KB-4 MB logs, 100 repeats; no appendix claim or experiment
        latency(safety, memory, persistent, recovery, SafePM[noasan]) < +300 µs vs PMDK @ table3 p517
        artifact: none benchmarks/ (no recovery microbenchmark in the artifact)
      space-overhead(safety, memory, persistent, pmembench, SafePM) = 12.5% vs PMDK @ §6.3 table4 p517 -- persistent shadow memory is one eighth of the pool; ctree, rbtree, hashmap; no appendix claim
        space-overhead(safety, memory, persistent, pmembench, rtree, SafePM) ∈ [13.8, 14.25]% vs PMDK @ table4 p517 -- red zones add 1.3-1.75%
        artifact: none artifact_evaluation/ (no script produces Table 4; table_4.sh prints the RIPE table)
