# Coverage: authors' appendix claims (claim1) vs body-reader claims (bob), three EuroSys 2022 papers

Discipline: ../DISCIPLINE.md. Per-paper files: <paper>/registry.json, claims_dsl.md, coverage.json.

## Executive summary

**Question.** Do the authors' artifact-appendix claims (claim1, 15 claims) and an independent body-of-paper read (bob, 29 claims) say the same things, for three EuroSys 2022 Distinguished Artifact papers?

**Answer.** They overlap but never coincide. Of 26 claim pairs: 0 identical, 14 where the body is a tighter version of the appendix, 8 where they conflict, 4 body results the appendix never claims, 3 appendix claims the body never quantifies.

**Agreement (14 pairs, entailment).** The appendix rounds, the body gives the number. "<20% throughput drop" vs "12%"; "reasonable overhead" vs three measured ranges. Every one of these is bob ⊨ claim1, never the reverse: the appendix never says anything the body does not.

**Disagreement (8 pairs, conflict).**
- Virtines: appendix experiment E7 expects a ~2× HTTP throughput drop; body reports 12%. Appendix claims a 10× shift of the amortization point and a ~2MB memory-bandwidth knee; body gives neither number. Appendix says JS slowdown "<1.5× (~2×)"; body data derive to 1.30×.
- SafePM: appendix claims "comprehensive" temporal and spatial safety unconditioned; body says temporal safety is probabilistic (no quarantine). Appendix crash-consistency claim is about SafePM; every body measurement is on SafePM with ASan disabled.
- VMSH: appendix "no overhead" is unconditional; body holds it only for the ioregionfd implementation and, for Firecracker, only with seccomp disabled. Appendix Table 1 kernel list (5.4, 4.14, 4.9) is not what the artifact tests (5.10, 5.15, 5.16).

**Silent.** Body-only: SafePM recovery time (T3) and space overhead (T4); Virtines OpenSSL port and Windows/Hyper-V support. Appendix-only: VMSH generality, correctness and use-case claims, stated without a measurable atom.

**Vagueness.** 22 of the appendix's atoms and 25 of the body's are qualitative tokens ("reasonable", "no overhead", "similar", "correct and functional"). Appendix vagueness is by design; body vagueness is mostly negative-result phrasing.

**Two rules still open, each flips 1–3 conflicts.** (a) Is "no overhead" a vague token or `= 0%`? (b) Does a load-bearing condition present in the body and absent from the appendix count as conflict or entailment? Scored strict here. Lenient scoring: conflicts 8 → 5.

**Bottom line.** For these three, the appendix is a lossy summary of the body: never wrong on direction, wrong on magnitude in 3 places, missing conditions in 3, and missing 4 results entirely. A reviewer working from the appendix alone would under-read every paper and mis-set two expected values.


| paper | claim1 | bob | ≡ | ⊨ | ⊭ | claim1 silent | bob silent | vague atoms (claim1/bob) | atoms |
|---|---|---|---|---|---|---|---|---|---|
| virtines | 8 | 10 | 0 | 4 | 4 | 0 | 2 | 11/3 | 86 |
| safepm | 4 | 10 | 0 | 6 | 2 | 0 | 2 | 7/13 | 103 |
| vmsh | 3 | 9 | 0 | 4 | 2 | 3 | 0 | 4/9 | 65 |
| **all** | 15 | 29 | 0 | 14 | 8 | 3 | 4 | 22/25 | |

## Every pair

| paper | claim1 | bob | relation | direction | reason |
|---|---|---|---|---|---|
| virtines | C1 | C1 | ⊨ | bob⊨claim1 | bob's latency(minimal-runtime) < 30K cycles / sum-of-component-minima and the Table 1 rows (28109, 3217) entail claim1's vague latency(minimal-runtime) = "a few |
| virtines | C2 | C2 | ⊨ | bob⊨claim1 | bob's latency(vs(16-bit mode, 64-bit mode)) ≈ -10K cycles / machine=tinker is one instance of claim1's latency(vs(16-bit mode, 32-bit mode, 64-bit mode)) < 0% / |
| virtines | C3 | C3 | ⊨ | bob⊨claim1 | bob's latency(echo-server) < 300 µs entails claim1's latency(echo-server) < 1 ms; E3's [100K, 500K] cycles (37–186 µs at 2.69 GHz) is consistent with both and t |
| virtines | C4 | C4 | ⊨ | bob⊨claim1 | bob's latency(vs(Wasp+CA, vmrun)) ≤ +4% tightens claim1's vague latency(vs(Wasp+CA, vmrun)) = "relatively close"; bob's latency(vs(Wasp+C, Linux pthread)) < 0%  |
| virtines | C5 | C5 | ⊭ | - | amortization-work ≈ 100 µs is ≡ (bob attaches it to virtine+snap-fib); but claim1's amortization-work(vs(virtine+snap-fib, virtine-fib)) ≈ 0.1× ("about 10×") is |
| virtines | C6 | C6 | ⊭ | - | bob's throughput(vs(virtine-halt, memcpy)) ≈ 0% / image-size=16MB is one point of claim1's ≈ 0% / image-size≥2MB, but claim1's knee-image-size(virtine-halt) ≈ 2 |
| virtines | C7 | C7 | ⊭ | - | bob's throughput(vs(virtine+snap-http, native-http)) = -12% entails claim1's throughput(vs(virtine-http, native-http)) > -20% (claim1 drops the snapshots=on con |
| virtines | C8 | C9 | ⊭ | - | bob's derived slowdown(vs(virtine-js, native-js)) = 1.30× satisfies claim1's < 1.5× but conflicts with claim1's ≈ 2× and E8's ∈ [1.5, 2]×; claim1's latency(vs(v |
| safepm | C1 | C1 | ⊭ | - | claim1's unconditioned safety(SafePM)="comprehensive"/kind=spatial+temporal drops conditions bob states as needed: safety(SafePM)="probabilistic"/kind=temporal, |
| safepm | C1 | C3 | ⊨ | bob⊨claim1 | bob's slowdown(vs(SafePM,Native))∈[1.68,2.00]×/op=insert, ∈[1.16,1.50]×/op=get, ∈[1.68,1.87]×/op=remove (F3) and ∈[1.20,2.55]×/workload=pmemkv (F4) are tighter  |
| safepm | C1 | C4 | ⊨ | bob⊨claim1 | bob's slowdown(vs(SafePM,Native))∈[2.4,5.8]×/op=alloc, ∈[1.85,2.25]×/op=realloc, ∈[3.5,7.0]×/op=free (F5, repeats=10) instantiate claim1's "reasonable" on F5; 7 |
| safepm | C1 | C5 | ⊨ | bob⊨claim1 | bob's slowdown(vs(SafePM,Native))≤3×/op=pool-open (≈30 ms vs 10 ms) and latency(SafePM) increasing-in pool-size/op=pool-create, ="a few seconds" (F6) are tighte |
| safepm | C1 | C9 | ⊨ | bob⊨claim1 | bob restates claim1's slowdown(vs(partial safety coverage,Native)) decreasing-in unsafe-objects-percentage/index=hashmap (F7) per op and adds slowdown=1.0×/op=g |
| safepm | C2 | C2 | ⊨ | bob⊨claim1 | bob's absolute counts safety(SafePM)=27/1/1306 and safety(ASan w/ system heap)=27/1/1306 attacks/benchmark=RIPE,repeats=3,compiler=gcc-9.3.0 (T5) entail claim1' |
| safepm | C3 | C8 | ⊭ | - | claim1's atoms are on subject SafePM (crash-consistency(SafePM)="preserved", count(SafePM)=0 errors/tool=pmemcheck+memcheck) while every bob atom is on SafePM w |
| safepm | C4 | C10 | ⊨ | bob⊨claim1 | bob's count(SafePM)=1 bugs/in=btree-example,location=btree_map.c:378 and count(SafePM)=1 bugs/in=transactional-operations-benchmark,location=pmemobj_tx.cpp:295  |
| safepm | - | C6 | silent | - | No claim1 atom touches latency(*)/workload=recovery (T3): recovery time is not named by any appendix claim or experiment. |
| safepm | - | C7 | silent | - | No claim1 atom touches space-overhead(*) (T4): space overhead is not named by any appendix claim or experiment. |
| vmsh | C1 | C4 | ⊭ | - | Both carry count(VMSH)=4 hypervisors and =6 LTS kernels from T1, but claim1 drops the condition bob needs for Firecracker (support(VMSH)=yes / seccomp=disabled, |
| vmsh | C2 | C1 | ⊭ | - | claim1's slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 'no slowdown' drops mode=ioregionfd, which bob's same-as atoms require, and bob's slowdown = 1.5× (throughput,  |
| vmsh | C2 | C6 | ⊨ | bob⊨claim1 | bob's slowdown(vs(vmsh-blk, qemu-blk)) = 1.5× ±0.6 (mean) plus ≤ 3.7× (fio 2MB) entail claim1's slowdown = 1.5× mean on Phoronix. |
| vmsh | C2 | C7 | silent | - | claim1 cites F6/E5 but has no atom on overhead(vs(vmsh-blk, qemu-blk)) or vs qemu-9p under fio (94%/7%/14%/7×, 'halved'); those measure/subject pairs appear onl |
| vmsh | C2 | C8 | silent | - | claim1 lists E6/F7 among its experiments but states no atom on latency(vmsh-console) or latency(vs(vmsh-console, ssh)); bob has ≈ 0.9 ms and ≈ 0.1× human-eye. |
| vmsh | C3 | C5 | ⊨ | bob⊨claim1 | bob's count(native)=0, count(qemu-blk)=3, count(vmsh-blk)=3 failed of 619 and count(vs(vmsh-blk, qemu-blk, native))=0 regressions entail claim1's vague correctn |
| vmsh | C3 | C2 | ⊨ | bob⊨claim1 | Same size(vs(lightweight VM image, top-40 Docker images)) = -60% mean; bob adds the per-image range ∈ [-97%, -50%] and count = 3 images with reduction<10% (whic |
| vmsh | C3 | C3 | ⊨ | bob⊨claim1 | Same count(VMSH) = 3 use-cases; bob adds per-use-case support atoms with conditions (vHive/Firecracker, agent=none/attached-while-running, Alpine Linux) and a v |

## Vague atoms

- virtines claim1:C1  `latency(minimal-runtime) = "a few tens of thousands" cycles`
- virtines claim1:C1  `latency(minimal-runtime) = "most expensive components" | component∈{Paging identity mapping, Protected transition}`
- virtines claim1:C2  `latency(vs(16-bit mode, 32-bit mode, 64-bit mode)) < 0% | machine="some microarchitectures"`
- virtines claim1:C2  `latency(vs(16-bit mode, 32-bit mode, 64-bit mode)) ≈ 0% | machine="some machines", value="little difference"`
- virtines claim1:C4  `latency(vs(Wasp+C, vmrun)) = "relatively close"`
- virtines claim1:C4  `latency(vs(Wasp+CA, vmrun)) = "relatively close"`
- virtines claim1:C5  `latency(vs(virtine+snap-fib, virtine-fib)) < 0% | image-size=small, value="significantly"`
- virtines claim1:C7  `throughput(vs(virtine+snap-http, virtine-http)) < 0% | machine="limited memory bandwidth", hedge=may`
- virtines claim1:C7  `overhead(virtine-http) = "mostly hypercall interactions"`
- virtines claim1:C8  `slowdown(vs(virtine-js, native-js)) = "acceptable"`
- virtines claim1:C8  `latency(vs(virtine+snap-js, virtine-js)) < 0% | value="a real effect"`
- virtines bob:C2  `latency(vs(32-bit mode, 64-bit mode)) ≈ 0% | value="essentially the same"`
- virtines bob:C4  `latency(vs(Wasp+C, Linux pthread)) < 0% | value="much lower"`
- virtines bob:C10  `latency(Wasp) = "similar" | host=Hyper-V, baseline-host=KVM`
- safepm claim1:C1  `safety(SafePM) = "comprehensive" | kind=spatial+temporal`
- safepm claim1:C1  `slowdown(vs(SafePM, Native)) = "reasonable" | workload=persistent-indices`
- safepm claim1:C1  `slowdown(vs(SafePM, Native)) = "reasonable" | workload=pmemkv`
- safepm claim1:C1  `slowdown(vs(SafePM, Native)) = "reasonable" | workload=PM-operations-benchmark`
- safepm claim1:C1  `slowdown(vs(SafePM, Native)) = "reasonable" | workload=PM-pool-create/open`
- safepm claim1:C2  `safety(vs(SafePM, ASan w/ system heap)) = "same guarantees" | memory=PM-vs-volatile`
- safepm claim1:C3  `crash-consistency(SafePM) = "preserved" | scope=PM-data+safety-metadata`
- safepm bob:C1  `safety(SafePM) = "comprehensive" | kind=spatial+temporal, source-changes=none`
- safepm bob:C1  `novelty(SafePM) = "first" | class=comprehensive-spatial+temporal, target=PMDK-based`
- safepm bob:C1  `safety(SafePM) = "probabilistic" | kind=temporal, quarantine=none, reuse-delay=PMDK-allocator`
- safepm bob:C2  `safety(vs(SafePM, ASan w/ system heap)) = "same guarantees" | memory=PM-heap-vs-system-heap`
- safepm bob:C3  `slowdown(vs(SafePM, ASan)) = "marginally higher" | workload=pmemkv`
- safepm bob:C3  `slowdown(vs(SafePM, Native)) = "does not affect scalability" | workload=pmemkv, threads=1-24`
- safepm bob:C3  `slowdown(vs(SafePM, ASan)) = "very close" | workload=persistent-indices, except=hashmap-get`
- safepm bob:C4  `slowdown(vs(SafePM, Native)) = "higher than alloc and realloc" | op=free, object-size=each`
- safepm bob:C4  `slowdown(vs(SafePM, Native)) = "higher than transactional" | mode=atomic`
- safepm bob:C5  `latency(vs(SafePM w/o ASan, Native)) = "close" | op=pool-open`
- safepm bob:C5  `slowdown(vs(SafePM, Native)) = "significant" | op=pool-create`
- safepm bob:C5  `latency(SafePM) = "a few seconds" | op=pool-create`
- safepm bob:C8  `crash-consistency(SafePM w/o ASan) = "validated" | scope=application-data+SafePM-metadata, ASan=disabled`
- vmsh claim1:C1  `count(VMSH) = "wide range" hypervisors`
- vmsh claim1:C2  `slowdown(vs(qemu-blk+VMSH, qemu-blk)) = "no slowdown" | workload=fio`
- vmsh claim1:C3  `correctness(VMSH) = "correct and functional"`
- vmsh claim1:C3  `correctness(vmsh-blk) = "robust" | workload=xfstests`
- vmsh bob:C1  `overhead(vs(qemu-blk+VMSH, qemu-blk)) = "no overhead"`
- vmsh bob:C1  `throughput(vs(qemu-blk+VMSH, qemu-blk)) = "same-as(qemu-blk)" | workload=fio, mode=ioregionfd, bs=256KiB`
- vmsh bob:C1  `iops(vs(qemu-blk+VMSH, qemu-blk)) = "same-as(qemu-blk)" | workload=fio, mode=ioregionfd, bs=4KiB`
- vmsh bob:C3  `overhead(VMSH) = "without interfering with VM execution" | context=use-cases`
- vmsh bob:C4  `count(VMSH) = "all current LTS" kernels`
- vmsh bob:C8  `latency(vs(vmsh-console, ssh)) = "very similar"`
- vmsh bob:C9  `support(VMSH) = "hypervisor-independent" | hypervisor=KVM`
- vmsh bob:C9  `overhead(VMSH) = "no limitations on guest application or spawned service"`
- vmsh bob:C9  `support(VMSH) = "non-cooperative attach" | hypervisor=KVM`

## Notes

- **virtines**: Appendix says what the body does not: the 10× amortization shift (C5), the ~2MB knee (C6), the 2× throughput drop / 2× latency rise for HTTP (E7), the 1.5–2× unoptimized JS slowdown (E8), the 100K–500K-cycle echo-server range (E3) and the <100K-cycle boot total (E1); it also contradicts itself in C8 (< 1.5× vs ∼2×). Body says what the appendix does not: the OpenSSL port (1 hour, 17× slowdown, bob C8), Windows/Hyper-V support (bob C10), the 16MB/2.3ms/6.7GB/s memcpy comparison, the 4% Wasp+CA-vs-vmrun figure, the 6.6×/1.03×/1.01× fib slowdowns, the 419µs/125µs/137µs JS numbers, and Figure 15 (Vespid vs OpenWhisk) which neither source claims. Body-internal: Table 1 rows sum to 36564 cycles although p648 l30 says '<30K cycles', and the 'Load 32-bit GDT' row (4118) exceeds 'Protected transition' (3217) although p648 l34 and E1 call the protected transition the second most expensive component.
- **safepm**: The appendix states no number at all (every claim1 performance/safety/consistency value is a qualitative token; only C4's '2 bugs' and C2's 'same' as diff=0 on T5 are mechanical) and is silent on Table 3 recovery time and Table 4 space overhead, while the body gives ranges for every figure, absolute RIPE counts, the 12.5% PSM fraction, the temporal-safety and pool-size limits of §4.3, the ASan=disabled condition of §6.5 that makes appendix C3 a claim about a subject (SafePM) the experiment never runs, and an internal 1.20-2.62× (intro) vs 1.20-2.55× (§6.2) disagreement for pmemkv.
- **vmsh**: The appendix states 'no slowdown' and 'wide range' without the conditions the body attaches (mode=ioregionfd for no-slowdown, seccomp=disabled for Firecracker) and gives only one number (60%, via E7) where the body gives xfstests 619/3/3, fio 94%/7%/14%/7×/'halved', console 0.9 ms, the 1.5×±0.6 spread and the 50-97% range with 3 images <10%; the body says nothing the appendix contradicts except that its own fio numbers ('halved' vs 7%/14%) and size range (50-97% vs <10%) disagree internally, and the appendix alone records experiment runtimes and the ioregionfd patch as optional.