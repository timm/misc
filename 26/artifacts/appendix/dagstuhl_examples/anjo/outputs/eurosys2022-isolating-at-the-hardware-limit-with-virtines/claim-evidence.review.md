# Claim–evidence map: Isolating Functions at the Hardware Limit with Virtines

Paper: 10.1145/3492321.3519553 (`appendix-paper-examples/3492321.3519553.pdf`)  Artifact: Zenodo 10.5281/zenodo.6350453, unpacked as `zenodo-extracted/virtines-wasp-1d2d2be` (GitHub `virtines/wasp`, tag `v1.0.1`)  Appendix: in-paper §A

Reviewed 2026-09-15 with skill `claim-evidence-map` on top of `claim_evidence.py` v0.2. Static inspection only; nothing was executed (needs KVM on x86-64 with SVM/VT-x).

## Appendix claims

| Claim | Verbatim text (trimmed) | Experiments | Paper location | Evidence in A | Verdict |
|---|---|---|---|---|---|
| C1 | "The core components of virtual context creation comprise only a few tens of thousands of cycles. … (E1) described in Section 4.2, whose results are shown in Table 1." | E1 | §4.2, Table 1 ("Boot time breakdown for our minimal runtime environment on KVM") | `test/boottime/`, `Makefile:data/table1.csv` (`build/test/boottime > data/table1.csv`), target `table1_data`; gold data `data_example/gold/table1.csv` | ⚠ Appendix says `make figure1_data` → `data/figure1_data.csv`; neither exists. The Makefile target is `table1_data` → `data/table1.csv`, which matches the claim's Table 1. Wrong target name in the appendix; evidence exists. |
| C2 | "The latency to run a function in different processor modes can vary (e.g., 16-bit mode is cheaper on some microarchitectures) … (E2) in Section 4.2 … Figure 3." | E2 | §4.2, Figure 3 | `make fig3.pdf` → `fig3_data` (`data/fig3/fib{16,32,64}.csv` from `build/fib*.virtine`) → `plotgen/fig3-mode-latency.py`; gold `data_example/gold/fig3.pdf` | ✔ Measures per-mode latency of the same function (fib) in 16/32/64-bit virtines, which is what Figure 3 plots. |
| C3 | "A runtime system that boots a basic server in a minimal execution environment can achieve response times <1ms, even without optimizations. … (E3) … Figure 4." | E3 | §4.2, Figure 4 ("Latency for echo server startup milestones in protected mode") | `make fig4.pdf` → `data/fig4/echo-server.csv` (`build/echo_server.bin`, `test/echo_server/`) → `plotgen/fig4-boot-milestones.py` | ✔ Appendix `[Results]` states the expected outcome (<1 ms to first response). |
| C4 | "Virtual context creation latencies with Wasp approach the hardware limit of the vmrun/vmcall instruction by employing optimizations. … (E4) in Section 5.2 of the paper (Figure 8). Note that we see Figure 2 as a subset of the results in Figure 8, so we elide it in the artifact." | E4 | §5.2, Figure 8 (Figure 2 elided) | `make fig8.pdf` → `data/fig8/{linux_thread,linux_process,wasp_create,wasp_create_cache,wasp_create_cache_async,wasp_vmrun}.csv` (`test/{process,pthread,create,create_cache,create_cache_async,vmrun}/`) → `plotgen/fig8-wasp-latency.py` | ⚠ Stated, justified omission of Figure 2 (its bars are a subset of Figure 8's). Figure 8 chain complete; expected result described qualitatively ("Wasp+C and Wasp+CA bars … close to the vmrun bar and outperform pthreads"). |
| C5 | "Virtine creation overheads can be amortized with roughly 100𝜇s of work. In finer-grained scenarios, snapshotting can reduce overheads significantly, pushing the amortization point down by about 10×. … (E5) … Figure 11." | E5 | §6.1, Figure 11 | `make fig11.pdf` → `data/fig11/*` (`test/fib/`) → `plotgen/fig11-fib-latency.py` | ✔ fib(n) sweep with/without snapshotting vs native, which is what Figure 11 plots. The "100 µs" and "10×" numbers are only checkable by reading the plot. |
| C6 | "Once virtine image size reaches around 2MB, start-up latency becomes bottlenecked by memory bandwidth. … (E6) in Section 6.2 … Figure 12." | E6 | §6.2, Figure 12 | `make fig12.pdf` → `test/image_size/` → `plotgen/fig12-image-size.py` | ✔ Direct correspondence. Paper additionally states 2.3 ms at 16 MB and 6.8 GB/s ≈ measured memcpy bandwidth; the artifact does not measure memcpy bandwidth. |
| C7 | "An HTTP server using our virtine compiler extensions experiences a less than 20% drop in throughput relative to a native environment. … (E7) in Section 6.3 … Figure 13." | E7 | §6.3, Figure 13 (latency (a) and throughput (b)) | `make fig13_lat.pdf`, `make fig13_tput.pdf` → `data/fig13/http_{baseline,virtine,virtine_snapshot}_{lat,thru}.csv` (`build/http*`, `test/http/`) → `plotgen/fig13-http-{latency,tput}.py` | ⚠ Paper §6.3: "virtines with snapshots incur only a 12% decrease in throughput relative to the baseline" — so C7 refers to the snapshot configuration and is consistent with the paper. But E7 `[Results]` only states "Expect to see … 2× drop in throughput relative to native" (the unoptimised virtine) and warns that snapshotting "may actually reduce performance … on machines with limited memory bandwidth". The appendix never states the <20%/12% expectation the claim rests on, and pre-empts its non-reproduction. Chain complete; expected result under-specified for the claimed configuration. |
| C8 | "Virtines can be integrated with an off-the-shelf Javascript engine, with acceptable (< 1.5×) slow-downs (∼2×). Snapshotting improves performance when environment setup in the virtual context is non-trival. … (E8) in Section 6.5 of the paper (Figure 14)." | E8 | §6.5, Figure 14 ("Slowdown of JavaScript virtines relative to native") | `make fig14.pdf` → `js` target (`build/jsinterp.bin` with Duktape, `build/js_baseline`, `test/js/`) → `plotgen/fig14-js.py` | ⚠ Chain complete. Claim text is internally inconsistent ("< 1.5×" and "∼2×"); paper §6.5 says snapshotting yields "a significant reduction in overhead–roughly 2×", so "∼2×" most likely describes the snapshot improvement, not the slowdown. E8 expects "1.5–2× range" for the unoptimised bar. Claim text was split by a page break in the PDF text layer (structural check `claim-text-continued`). |

## Claims made in the paper but not in the appendix

| # | Verbatim sentence | Location | Why it matters | Evidence in A (if any) |
|---|---|---|---|---|
| P1 | "We ran the built-in speed benchmark to measure the throughput of the block cipher using virtines (with our snapshotting optimization) compared to the baseline (native execution)." (OpenSSL integration) | §6.4 | Whole evaluation subsection with no appendix claim. | Partial: `Makefile:data/openssl.txt` clones `virtines/wasp-openssl` at build time and runs `virtine-test.sh`; `data/openssl_baseline.txt` runs `openssl speed`. Not part of `artifacts.tar`, not documented in the appendix. |
| P2 | "We measure the performance of invoking the same base64 JS encoding function … on our Vespid platform (which uses Duktape) and compare it to vanilla OpenWhisk … The results are shown in Figure 15." | §7.1, Figure 15 | Serverless end-to-end comparison; not in appendix. | Not found. No OpenWhisk/Vespid code in the artifact tree. |
| P3 | "Since a virtine constitutes only a subset of the call graph, virtine images are typically small (∼16KB)" | §2 | Quantitative; image size is measured only as a variable in E6. | Not directly; `test/image_size/` varies size, does not measure default image size. |
| P4 | Table 2 "Comparing costs of crossing isolation boundaries." | §5.4 | Comparison table across published systems. | Not applicable (literature values); state so in the appendix. |

## Experiments without a claim

None after continuation repair (E8 ↔ C8). Shared entry points from A.3/A.4.2: `make smoketest`, `make artifacts.tar` (produces `data/` + all `fig*.pdf`), gold data `data_example/gold/`, machine descriptions `data_example/README.md`.

## Chain audit notes

- All figure numbers used by the Makefile/plotgen (3, 4, 8, 11, 12, 13, 14) match the camera-ready paper; Table 1 is produced as `data/table1.csv`. Only the appendix's E1 uses a stale name (`figure1_data`).
- Gold data per machine under `data_example/<machine>/` plus `data_example/gold/` allow visual comparison; `Makefile` has `fig3_gold.pdf`/`fig4_gold.pdf` targets for re-plotting the paper's data. No numeric comparison script.
- The artifact vendors newlib under `libc/` (≈7,900 files) built by `scripts/build_newlib.sh`; provenance is stated in `libc/` upstream files, not in the appendix.
- `make artifacts.tar` requires `venv` (Python plotting deps in `plotgen/requirements.txt`) and LLVM 10 (`CMAKE_PREFIX_PATH:=/usr/lib/llvm-10`) — hardcoded path.

## Summary

8 claims: 4 ✔, 4 ⚠, 0 ❌. 4 additionally claimed (OpenSSL §6.4, OpenWhisk/Vespid Figure 15, default image size, Table 2). Top issues:

- C7 claims "< 20% throughput drop" (paper: 12% with snapshots) but E7's expected result only mentions the unoptimised "~2× drop" and warns the snapshot benefit may not reproduce; the claimed configuration has no stated expected value.
- E1 names a make target and output file that do not exist (`figure1_data` / `data/figure1_data.csv`); the real target is `table1_data`.
- C8 states two incompatible slowdown bounds ("< 1.5×" and "∼2×").
- OpenSSL (§6.4) and serverless (Figure 15) evaluations are outside the appendix; OpenSSL is partially buildable from the Makefile but undocumented.
- Figure 2 is elided with a stated justification (acceptable).
