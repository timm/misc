paper: eurosys2022-isolating-at-the-hardware-limit-with-virtines
title: Isolating Functions at the Hardware Limit with Virtines
venue: EuroSys 2022
system: Wasp
name: system Wasp — the embeddable hypervisor/runtime that creates and runs virtines
name: term virtine — a single function executed in its own minimal hardware-virtualised context (the paper's isolation unit; a tiny VM)
name: baseline vmrun — the bare VM-entry instruction (vmrun/vmlaunch); the hardware floor for starting a context
name: baseline Linux — creating a Linux thread or process
name: baseline Native — the same program without virtines (for js: the unmodified Duktape engine)
name: benchmark fib — recursive Fibonacci(n), n = 0..30, as a virtine call
name: benchmark echo — a minimal echo/HTTP server booted inside a virtine
name: benchmark http — a single-threaded HTTP server whose connection handler is a virtine; one static file, localhost client
name: benchmark js — a JavaScript function run by the Duktape engine inside a virtine
name: benchmark openssl — OpenSSL `speed -elapsed -evp aes-128-cbc` with the block cipher in a virtine
name: config snapshot — start the virtine from a pre-initialised memory image instead of booting it
name: config cache — reuse a pooled, pre-created virtine context
name: config async — clean the reused context asynchronously (Wasp+CA in the paper)
name: config noteardown — do not tear the context down after the call (NT in the paper)
paper-file: appendix-paper-examples/3492321.3519553.pdf
artifact-dir: appendix-paper-examples/artifacts/eurosys2022-isolating-at-the-hardware-limit-with-virtines/repo
appendix: in-paper §A, pp. 660-662; claims C1-C8, experiments E1-E8; Makefile targets per figure, gold reference data under data_example/gold/
note: static inspection 2026-09-16; Makefile line numbers from the repository checkout; data: values computed from the shipped gold CSVs

improve(performance)
  improve(performance(vm))
    reduce(latency(vm, start))
      reduce(latency(vm, start, cold))
        latency(vm, start, cold, Wasp) ∈ [3.6K, 40K] cycles @ C1 E1 §4.2 table1 p648 -- per boot component (cli, GDT loads, protected mode, paging, long mode); minima of the Table 1 rows sum to 36,564 cycles
          artifact: rule Makefile:table1_data l274-278 l292
          artifact: bin build/test/boottime
          artifact: data data_example/gold/table1.csv (columns cli, lgdt, prot, in32, idmap, long, in64; the header does not match the Table 1 row labels one-for-one)
          ! artifact: none Makefile:figure1_data (E1 says `make figure1_data` and data/figure1_data.csv; only table1_data and data/table1.csv exist)
        latency(vm, start, cold, echo, Wasp) < 1 ms @ C3 E3 §4.2 fig4 p648-649 -- response time of a minimal server, no optimisations
          latency(vm, start, cold, echo, Wasp) < 300 µs @ p649 l15-18 -- entry + recv + send, including context creation
          artifact: rule Makefile:fig4_data l124-128
          artifact: bin build/echo_server.bin
          artifact: plot plotgen/fig4-boot-milestones.py
          artifact: data data_example/gold/data/fig4/echo-server.csv (cycles at PAE, kmain, after recv, after send)
      reduce(latency(vm, start, warm))
        latency(vm, start, warm, Wasp[cache,async]) ≈ 1.04× vs vmrun @ C4 E4 §5.2 fig8 p650-651 -- "within 4% of a bare vmrun"; Figure 2 is elided from the artifact as a subset of Figure 8
          artifact: rule Makefile:fig8_data l136-156
          artifact: plot plotgen/fig8-wasp-latency.py
          artifact: data data_example/gold/data/fig8/wasp_create_cache_async.csv = 0.99× vs vmrun (median of 1000 trials; 9975 vs 10080 cycles in wasp_vmrun.csv)
          ! artifact: data data_example/gold/data/fig8/wasp_create_cache_async.csv = 1.13× vs vmrun (mean; one first-trial outlier of 1,786,554 cycles)
          artifact: data data_example/gold/data/kernel-latency/ (raw samples behind Figure 2; shipped but wired to no Makefile target)
        latency(vm, start, warm, Wasp[cache]) < 1× vs Linux @ fig8 p650 l52 -- cheaper than creating a Linux thread
          artifact: rule Makefile:fig8_data l136-156 (variants linux_thread, linux_process, wasp_create, wasp_create_cache, wasp_create_cache_async, wasp_vmrun)

explain(performance)
  explain(latency(vm))
    latency(vm, start, cold, Wasp) increasing-in image-size @ C6 E6 §6.2 fig12 p653 -- past ≈2 MB the copy of the image dominates: memory-bandwidth bound
      latency(vm, start, cold, image=16MB, Wasp) = 2.3 ms @ fig12 p653 -- ≈6.8 GB/s against a measured memcpy of 6.7 GB/s
      artifact: rule Makefile:fig12_data l212-216
      artifact: plot plotgen/fig12-image-size.py
      artifact: data data_example/gold/data/fig12/image_size.csv = 15.5 / 95.4 / 386.6 / 2230.2 µs (medians at 32 B / 2 MB / 4 MB / 16 MB)
      artifact: none test/ (no memcpy-bandwidth measurement to compare the knee against)
    latency(vm, fib, Wasp) depends-on mode @ C2 E2 §4.2 fig3 p648 -- 16-bit mode is cheaper on the test machine; an optimisation lever when building contexts
      artifact: rule Makefile:fig3_data l108-116
      artifact: plot plotgen/fig3-mode-latency.py
      artifact: data data_example/gold/data/fig3/fib16.csv = 75287 cycles (median; fib32.csv 82392, fib64.csv 81695)

bound(overhead)
  bound(overhead(isolation))
    bound(overhead(isolation, call))
      slowdown(isolation, call, fib, Wasp[snapshot]) decreasing-in n vs Native @ C5 E5 §6.1 fig11 p652 -- the fixed creation cost is amortised as the function does more work
        slowdown(isolation, call, fib, n=0, Wasp[snapshot]) = 6.6× vs Native @ p652 l60
        slowdown(isolation, call, fib, n=25, Wasp[snapshot]) = 1.03× vs Native @ p652 l64
        slowdown(isolation, call, fib, n=30, Wasp[snapshot]) = 1.01× vs Native @ p652 l64
        artifact: rule Makefile:fig11_data l170-200
        artifact: bin build/fib.bin
        artifact: plot plotgen/fig11-fib-latency.py
        artifact: data data_example/gold/data/fig11/virtine+snapshot_0.csv = 6.40× vs Native (median; against baseline_0.csv)
        artifact: data data_example/gold/data/fig11/virtine+snapshot_25.csv = 1.03× vs Native (median)
        artifact: data data_example/gold/data/fig11/virtine+snapshot_30.csv = 1.02× vs Native (median)
        artifact: data data_example/gold/data/fig11/virtine_0.csv = 16.6× vs Native (median; without snapshot)
      amortization(isolation, call, fib, Wasp) ≈ 100 µs @ C5 §6.1 p652 l34 p661 l52 -- work after which a virtine call costs about as much as a native call
        amortization(isolation, call, fib, Wasp[snapshot]) ≈ 0.1× vs Wasp @ C5 E5 p661 l53-54 -- "pushing the amortization point down by about 10×": prose only
          artifact: none data_example/gold/data/fig11/ (no script or shipped data computes an amortisation point for either variant)
    bound(overhead(isolation, app))
      throughput(isolation, app, http, Wasp[snapshot]) > -20% vs Native @ C7 E7 §6.3 fig13 p653 -- one connection handler annotated with the virtine keyword
        throughput(isolation, app, http, Wasp[snapshot]) = -12% vs Native @ p653 l56-57
        ! throughput(isolation, app, http, Wasp) ≈ -50% vs Native @ E7 p661 l77-78 -- the appendix's expected result ("2× drop") describes the variant without snapshots
        artifact: rule Makefile:fig13_tput_data l244-266
        artifact: plot plotgen/fig13-http-tput.py
        ! artifact: data data_example/gold/data/http/http_virtine_snapshot_thru.csv = -21.7% vs Native (harmonic mean of 100 trials against http_baseline_thru.csv; outside the claimed 20%)
        artifact: data data_example/gold/data/http/http_virtine_thru.csv = -33.9% vs Native (harmonic mean; without snapshot)
      latency(isolation, app, http, Wasp) ≈ 2× vs Native @ E7 p661 l77-78 -- "a little more than 2×", without snapshot
        artifact: rule Makefile:fig13_lat_data l244-265
        artifact: plot plotgen/fig13-http-latency.py
        artifact: data data_example/gold/data/http/http_virtine_lat.csv = 2.08× vs Native (mean against http_baseline_lat.csv)
      slowdown(isolation, app, js, Wasp) ∈ [0.32, 1.31]× vs Native @ C8 E8 §6.5 fig14 p654 -- a Duktape function in a virtine, four configurations
        note: the appendix states two incompatible bounds, "(< 1.5×)" and "(∼2×)"; the paper's "roughly 2×" (p654 l50) is the gain from snapshotting, not a slowdown against native
        slowdown(isolation, app, js, Wasp) = 1.30× vs Native @ p654 l40-41 -- 544 µs vs 419 µs, no optimisations
        artifact: rule Makefile:fig14_data l223-235
        artifact: plot plotgen/fig14-js.py
        artifact: data data_example/gold/data/fig14/virtine.csv = 1.31× vs Native (median; baseline.csv median 418 µs)
        artifact: data data_example/gold/data/fig14/virtine_noteardown.csv = 1.02× vs Native (median)
        artifact: data data_example/gold/data/fig14/virtine_snapshot.csv = 0.55× vs Native (median; faster than native)
        artifact: data data_example/gold/data/fig14/virtine_snapshot_noteardown.csv = 0.32× vs Native (median)
      slowdown(isolation, app, openssl, Wasp[snapshot]) = 17× vs Native @ §6.4 p654 l3-6 -- aes-128-cbc at 16 KB blocks; the paper states the workload is a poor fit; no appendix claim covers §6.4
        artifact: rule Makefile:data/openssl.txt l280-290
        artifact: data data_example/gold/data/openssl/virtine_snapshot.csv = 17.6× vs Native (292050 vs 16592 KB/s at 16384 B, against baseline.csv)

improve(usability)
  improve(usability(isolation))
    effort(isolation, openssl, Wasp) ≈ 1 person-hour @ §6.4 p653 l70-77 -- annotate the block-cipher function, swap in the clang/LLVM toolchain; an experienced developer
      artifact: rule Makefile:build/wasp-openssl l280-281
      artifact: ext https://github.com/virtines/wasp-openssl
