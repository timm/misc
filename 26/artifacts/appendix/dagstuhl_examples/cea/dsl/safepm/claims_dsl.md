# claims_dsl — eurosys2022-safepm (DISCIPLINE v0.1)
# Pages are printed proceedings pages; lines from `pdftotext -layout -f N -l N | cat -n` per page.
# Sources: claim1 = Artifact Appendix A.4.1 (p523); bob = cea/safepm.json (paper-body reader).
# Names are registry.json names; conditions after |; qualitative values quoted and tagged [vague].

claim1:eurosys2022-safepm:C1   scope=product   cea=n/a
  quote: "SafePM provides comprehensive memory safety, both temporal and spatial, while incurring reasonable performance overheads. This is proven by the experiments (E1 & E2) described in Section 6.2 whose results are illustrated in Figure 3, Figure 4, Figure 5 and Figure 6. These overheads can be further reduced via SafePM's partial coverage approach as shown in Figure 7."   ⊢ appendix p523 l43
  atoms:
    safety(SafePM) = "comprehensive" [vague] | kind=spatial+temporal ⊢ A.4.1 @ p523
    ∧ slowdown(vs(SafePM, Native)) = "reasonable" [vague] | workload=persistent-indices ⊢ F3 @ p515
    ∧ slowdown(vs(SafePM, Native)) = "reasonable" [vague] | workload=pmemkv ⊢ F4 @ p516
    ∧ slowdown(vs(SafePM, Native)) = "reasonable" [vague] | workload=PM-operations-benchmark ⊢ F5 @ p516
    ∧ slowdown(vs(SafePM, Native)) = "reasonable" [vague] | workload=PM-pool-create/open ⊢ F6 @ p517
    ∧ slowdown(vs(partial safety coverage, Native)) decreasing-in unsafe-objects-percentage | index=hashmap ⊢ F7 @ p518

bob:eurosys2022-safepm:C1   scope=product   cea=4
  quote: "We introduce SafePM, a memory safety mechanism that transparently and comprehensively detects both spatial and temporal memory safety violations for PM-based applications. [...] We present the design (§ 4) of SafePM, the first solution for comprehensive spatial and temporal memory safety for PMDK-based PM applications."   ⊢ p506 l20; p507 l23
  atoms:
    safety(SafePM) = "comprehensive" [vague] | kind=spatial+temporal, source-changes=none ⊢ ABS @ p506
    ∧ novelty(SafePM) = "first" [vague] | class=comprehensive-spatial+temporal, target=PMDK-based ⊢ S1 @ p507
    ∧ safety(SafePM) = "probabilistic" [vague] | kind=temporal, quarantine=none, reuse-delay=PMDK-allocator ⊢ S4.3 @ p513
    ∧ count(SafePM) = 0 detections | violation=intra-object-overflow ⊢ S4.3 @ p514
    ∧ count(SafePM) = 0 detections | violation=out-of-bounds-landing-inside-another-object ⊢ S4.3 @ p514
    ∧ size(persistent shadow memory) ≤ 16 GB | limit=PMDK-object ⊢ S4.3 @ p514
    ∧ size(PM pool) ≤ 128 GB | tool=SafePM ⊢ S4.3 @ p514
    ∧ size(persistent red zones) = 16 B | setting=default ⊢ S4.1 @ p511

claim1:eurosys2022-safepm:C2   scope=product   cea=4
  quote: "SafePM offers the same memory safety guarantees for persistent memory as ASan provides for volatile memory. This is proven by experiment (E3) described in Section 6.4 whose results are reported in Table 5."   ⊢ appendix p523 l50
  atoms:
    safety(vs(SafePM, ASan w/ system heap)) = "same guarantees" [vague] | memory=PM-vs-volatile ⊢ A.4.1 @ p523
    ∧ safety(vs(SafePM, ASan w/ system heap)) = 0 attacks | benchmark=RIPE, outcome=always ⊢ T5 @ p518
    ∧ safety(vs(SafePM, ASan w/ system heap)) = 0 attacks | benchmark=RIPE, outcome=sometimes ⊢ T5 @ p518
    ∧ safety(vs(SafePM, ASan w/ system heap)) = 0 attacks | benchmark=RIPE, outcome=never ⊢ T5 @ p518

bob:eurosys2022-safepm:C2   scope=product   cea=4
  quote: "SafePM achieves memory safety effectiveness for the PM heap equivalent to that achieved by ASan for the volatile (system) heap. [...] Finally, we observe that SafePM is able to detect and prevent a higher number of memory vulnerabilities compared to the state-of-the-art memcheck [21]."   ⊢ p518 l70
  atoms:
    safety(Intact) = 306 attacks | benchmark=RIPE, outcome=always, repeats=3, compiler=gcc-9.3.0 ⊢ T5 @ p518
    ∧ safety(ASan w/ system heap) = 27 attacks | benchmark=RIPE, outcome=always, repeats=3, compiler=gcc-9.3.0 ⊢ T5 @ p518
    ∧ safety(ASan w/ system heap) = 1 attacks | benchmark=RIPE, outcome=sometimes, repeats=3 ⊢ T5 @ p518
    ∧ safety(ASan w/ system heap) = 1306 attacks | benchmark=RIPE, outcome=never, repeats=3 ⊢ T5 @ p518
    ∧ safety(ASan w/ PM pool heap) = 119 attacks | benchmark=RIPE, outcome=always, repeats=3 ⊢ T5 @ p518
    ∧ safety(SafePM) = 27 attacks | benchmark=RIPE, outcome=always, repeats=3, compiler=gcc-9.3.0 ⊢ T5 @ p518
    ∧ safety(SafePM) = 1 attacks | benchmark=RIPE, outcome=sometimes, repeats=3 ⊢ T5 @ p518
    ∧ safety(SafePM) = 1306 attacks | benchmark=RIPE, outcome=never, repeats=3 ⊢ T5 @ p518
    ∧ safety(memcheck) = 62 attacks | benchmark=RIPE, outcome=always, repeats=3 ⊢ T5 @ p518
    ∧ safety(vs(SafePM, ASan w/ system heap)) = 0 attacks | benchmark=RIPE, outcome=always, repeats=3 ⊢ T5 @ p518
    ∧ safety(vs(SafePM, ASan w/ system heap)) = 0 attacks | benchmark=RIPE, outcome=sometimes, repeats=3 ⊢ T5 @ p518
    ∧ safety(vs(SafePM, ASan w/ system heap)) = 0 attacks | benchmark=RIPE, outcome=never, repeats=3 ⊢ T5 @ p518
    ∧ safety(vs(SafePM, ASan w/ PM pool heap)) = -92 attacks | benchmark=RIPE, outcome=always, repeats=3 ⊢ T5 @ p518
    ∧ safety(vs(SafePM, memcheck)) = -35 attacks | benchmark=RIPE, outcome=always, repeats=3 ⊢ T5 @ p518
    ∧ safety(vs(SafePM, ASan w/ system heap)) = "same guarantees" [vague] | memory=PM-heap-vs-system-heap ⊢ S6.4 @ p518

claim1:eurosys2022-safepm:C3   scope=product   cea=3
  quote: "SafePM preserves the crash consistency property for both the PM residing data and its memory safety metadata. This is proven by the experiment (E4) described in Section 6.5."   ⊢ appendix p523 l54
  atoms:
    crash-consistency(SafePM) = "preserved" [vague] | scope=PM-data+safety-metadata ⊢ S6.5 @ p518
    ∧ count(SafePM) = 0 errors | tool=pmemcheck+memcheck, workload=§6.5-configurations ⊢ S6.5 @ p518

bob:eurosys2022-safepm:C8   scope=product   cea=3
  quote: "We validate the crash-consistency property for both the application data and SafePM metadata using existing tools, pmemcheck [22] and memcheck [74]. [...] We observe that for the tested indices, neither pmemcheck nor memcheck report any error. For the PM operations benchmark, pmemcheck again reports no error, while memcheck does not report any error beyond the ones also reported for the case of unmodified PMDK."   ⊢ p518 l79; p518 l27
  atoms:
    count(SafePM w/o ASan) = 0 errors | tool=pmemcheck, workload=persistent-indices, ops=10000, ASan=disabled ⊢ S6.5 @ p518
    ∧ count(SafePM w/o ASan) = 0 errors | tool=memcheck, workload=persistent-indices, ops=10000, ASan=disabled ⊢ S6.5 @ p518
    ∧ count(SafePM w/o ASan) = 0 errors | tool=pmemcheck, workload=PM-operations-benchmark, ASan=disabled ⊢ S6.5 @ p518
    ∧ count(vs(SafePM w/o ASan, Native)) = 0 errors | tool=memcheck, workload=PM-operations-benchmark, ASan=disabled ⊢ S6.5 @ p518
    ∧ crash-consistency(SafePM w/o ASan) = "validated" [vague] | scope=application-data+SafePM-metadata, ASan=disabled ⊢ S6.5 @ p518

claim1:eurosys2022-safepm:C4   scope=product   cea=4
  quote: "SafePM has been used to uncover two new bugs in the PMDK software. These can be reproduced by the experiment (E5) described in Section 6.7."   ⊢ appendix p523 l58
  atoms:
    count(SafePM) = 2 bugs | in=PMDK, novelty=new ⊢ S6.7 @ p518

bob:eurosys2022-safepm:C10   scope=product   cea=4
  quote: "Through SafePM we have also identified two memory safety bugs in the widely-used PMDK library. [...] (i) in the btree example of PMDK version 1.9.2, a call to memmove on line 378 of btree_map.c causes an off-by-one overflow on PM residing data objects and (ii) in the transactional operations benchmark, shipped as part of pmembench, a configuration file lacks the configuration setting nestings. This causes the transaction to not be aborted, which triggers invalid frees at line 295 in pmemobj_tx.cpp, that is detected by SafePM, when the benchmark attempts the cleanup."   ⊢ p507 l20; p518 l71
  atoms:
    count(SafePM) = 2 bugs | in=PMDK, kind=memory-safety ⊢ S6.7 @ p518
    ∧ count(SafePM) = 1 bugs | in=btree-example, version=PMDK-1.9.2, kind=spatial-off-by-one-overflow, location=btree_map.c:378 ⊢ S6.7 @ p518
    ∧ count(SafePM) = 1 bugs | in=transactional-operations-benchmark, shipped-with=pmembench, kind=invalid-free, location=pmemobj_tx.cpp:295, cause=missing-nestings-setting ⊢ S6.7 @ p518

bob:eurosys2022-safepm:C3   scope=product   cea=3
  quote: "Our evaluation shows that SafePM offers the same memory safety guarantees for persistent memory as ASan provides for volatile memory with reasonable performance overheads, e.g., 1.20 − 2.62× slowdown for the KV store [...] In general, SafePM is 1.68-2.00×, 1.16-1.50× and 1.68-1.87× slower than the native PMDK for the insert, get and remove operations, respectively. [...] The respective values for SafePM are 1.20-2.55×."   ⊢ p507 l15; p515 l71; p516 l66
  atoms:
    slowdown(vs(SafePM, Native)) ∈ [1.20, 2.62]× | workload=pmemkv ⊢ S1 @ p507
    ∧ slowdown(vs(SafePM, Native)) ∈ [1.20, 2.55]× | workload=pmemkv, engine=cmap, entries=1M, ops=10M, key=16B, value=1024B, threads=1-24, repeats≥3 ⊢ F4 @ p516
    ∧ slowdown(vs(ASan, Native)) ∈ [1.14, 2.36]× | workload=pmemkv, threads=1-24, repeats≥3 ⊢ F4 @ p516
    ∧ slowdown(vs(SafePM, ASan)) = "marginally higher" [vague] | workload=pmemkv ⊢ F4 @ p516
    ∧ slowdown(vs(SafePM, Native)) = "does not affect scalability" [vague] | workload=pmemkv, threads=1-24 ⊢ F4 @ p516
    ∧ slowdown(vs(SafePM, Native)) decreasing-in threads | workload=pmemkv, mix=50/50, threads>8 ⊢ F4 @ p516
    ∧ slowdown(vs(SafePM, Native)) ∈ [1.68, 2.00]× | workload=persistent-indices, op=insert, ops=1M, key=8B, dist=uniform, red-zone=16B, repeats≥3 ⊢ F3 @ p515
    ∧ slowdown(vs(SafePM, Native)) ∈ [1.16, 1.50]× | workload=persistent-indices, op=get, ops=1M, key=8B, dist=uniform, red-zone=16B, repeats≥3 ⊢ F3 @ p515
    ∧ slowdown(vs(SafePM, Native)) ∈ [1.68, 1.87]× | workload=persistent-indices, op=remove, ops=1M, key=8B, dist=uniform, red-zone=16B, repeats≥3 ⊢ F3 @ p515
    ∧ slowdown(vs(SafePM w/o ASan, Native)) = 1.34× | index=rtree, op=insert ⊢ F3 @ p515
    ∧ slowdown(vs(SafePM w/o ASan, Native)) < 1.20× | workload=persistent-indices, except=rtree-insert ⊢ F3 @ p515
    ∧ slowdown(vs(SafePM, ASan)) = "very close" [vague] | workload=persistent-indices, except=hashmap-get ⊢ F3 @ p515

bob:eurosys2022-safepm:C4   scope=product   cea=3
  quote: "For object allocation, we observe that the overhead decreases for both atomic and transactional allocation as the object size grows (2.4-5.8×). The reallocation operation maintains a relatively constant overhead for all the tested data sizes (1.85-2.25×). SafePM incurs a higher performance overhead for the free operation (3.5-7.0×) compared to alloc and realloc for every object size. [...] SafePM poses a higher overhead for the atomic versions of the operations, as it transparently converts them into their transactional counterpart."   ⊢ p516 l64
  atoms:
    slowdown(vs(SafePM, Native)) ∈ [2.4, 5.8]× | workload=PM-operations-benchmark, op=alloc, mode=atomic+transactional, object-size=64B-16KB, ops=100K, repeats=10 ⊢ F5 @ p516
    ∧ slowdown(vs(SafePM, Native)) decreasing-in object-size | workload=PM-operations-benchmark, op=alloc, mode=atomic+transactional ⊢ F5 @ p516
    ∧ slowdown(vs(SafePM, Native)) ∈ [1.85, 2.25]× | workload=PM-operations-benchmark, op=realloc, object-size=64B-16KB, ops=100K, repeats=10 ⊢ F5 @ p516
    ∧ slowdown(vs(SafePM, Native)) ∈ [3.5, 7.0]× | workload=PM-operations-benchmark, op=free, object-size=64B-16KB, ops=100K, repeats=10 ⊢ F5 @ p516
    ∧ slowdown(vs(SafePM, Native)) = "higher than alloc and realloc" [vague] | workload=PM-operations-benchmark, op=free, object-size=each ⊢ F5 @ p516
    ∧ slowdown(vs(SafePM, Native)) = "higher than transactional" [vague] | workload=PM-operations-benchmark, mode=atomic ⊢ F5 @ p516

bob:eurosys2022-safepm:C5   scope=product   cea=3
  quote: "We observe that opening a pool with SafePM takes ∼30ms instead of 10ms with native PMDK, a slowdown of up to 3×. The slowdown appears to be largely caused by the introduced ASan checks because the performance of the SafePM w/o Asan variant is close to that of the native PMDK. Further, during pool creation, SafePM incurs significant slowdown which increases with the pool size, causing the create operation to take a few seconds to complete. [...] pool creation is an one-time operation, hence, the high overhead is largely irrelevant to application performance."   ⊢ p517 l30
  atoms:
    latency(SafePM) ≈ 30 ms | workload=PM-pool-create/open, op=pool-open, pool-size=256MB-128GB, repeats≥3 ⊢ F6 @ p517
    ∧ latency(Native) = 10 ms | workload=PM-pool-create/open, op=pool-open, pool-size=256MB-128GB, repeats≥3 ⊢ F6 @ p517
    ∧ slowdown(vs(SafePM, Native)) ≤ 3× | workload=PM-pool-create/open, op=pool-open ⊢ F6 @ p517
    ∧ latency(vs(SafePM w/o ASan, Native)) = "close" [vague] | op=pool-open ⊢ F6 @ p517
    ∧ slowdown(vs(SafePM, Native)) = "significant" [vague] | op=pool-create ⊢ F6 @ p517
    ∧ latency(SafePM) increasing-in pool-size | op=pool-create, pool-size=256MB-128GB ⊢ F6 @ p517
    ∧ latency(SafePM) = "a few seconds" [vague] | op=pool-create ⊢ F6 @ p517

bob:eurosys2022-safepm:C6   scope=product   cea=2
  quote: "With ASan disabled, SafePM's wrappers introduce insignificant overhead (<300 μs) in the recovery time compared to PMDK. When we enable ASan, the shadow memory checks incur an inevitable, but minor, overhead (approximately 10 ms). Overall, SafePM does not introduce any further delays in the recovery process other than those of ASan."   ⊢ p517 l59
  atoms:
    latency(vs(SafePM w/o ASan, Native)) < +300 µs | workload=recovery, log-size=4KB-4MB, object=1KB, repeats=100 ⊢ T3 @ p517
    ∧ latency(vs(SafePM, Native)) ≈ +10 ms | workload=recovery, log-size=4KB-4MB, repeats=100 ⊢ T3 @ p517
    ∧ latency(vs(ASan, Native)) ≈ +10 ms | workload=recovery, log-size=4KB-4MB, repeats=100 ⊢ T3 @ p517
    ∧ latency(vs(SafePM, ASan)) ∈ [-0.01, +0.34] ms | workload=recovery, log-size=4KB-4MB, repeats=100 ⊢ T3 @ p517
    ∧ latency(Native) ∈ [15.00, 19.13] ms | workload=recovery, log-size=4KB-4MB, repeats=100 ⊢ T3 @ p517
    ∧ latency(SafePM) ∈ [25.44, 29.79] ms | workload=recovery, log-size=4KB-4MB, repeats=100 ⊢ T3 @ p517
    ∧ latency(SafePM) increasing-in log-size | workload=recovery, log-size=4KB-4MB ⊢ T3 @ p517

bob:eurosys2022-safepm:C7   scope=product   cea=2
  quote: "The persistent shadow memory always occupies one eighth of the pool which corresponds to an overhead of 12.5%. For the ctree, rbtree and hashmap_tx, we observe that this is the only considerable space overhead as the persistent object red zones occupy space which is wasted to padding by the native PMDK allocator. For the rtree index the object red zones increase persistent memory usage leading to slightly higher space overheads."   ⊢ p517 l53
  atoms:
    space-overhead(persistent shadow memory) = 12.5% | of=pool-size ⊢ T4 @ p517
    ∧ space-overhead(SafePM) = 12.5% | index=ctree, op=insert+remove+get, measure=peak ⊢ T4 @ p517
    ∧ space-overhead(SafePM) = 12.5% | index=rbtree, op=insert+remove+get, measure=peak ⊢ T4 @ p517
    ∧ space-overhead(SafePM) = 12.5% | index=hashmap, op=insert+remove+get, measure=peak ⊢ T4 @ p517
    ∧ space-overhead(SafePM) = 14.25% | index=rtree, op=insert, measure=peak ⊢ T4 @ p517
    ∧ space-overhead(SafePM) = 13.8% | index=rtree, op=remove+get, measure=peak ⊢ T4 @ p517
    ∧ space-overhead(persistent red zones) ≈ 0% | index=ctree+rbtree+hashmap, cause=allocator-padding ⊢ T4 @ p517
    ∧ space-overhead(persistent red zones) ∈ [1.3, 1.75]% | index=rtree ⊢ T4 @ p517

bob:eurosys2022-safepm:C9   scope=product   cea=3
  quote: "We observe that for all three operations the relative overhead decreases as more objects are excluded from the ASan instrumentation and runtime checks. However, there is still an inevitable overhead that stems from ASan intercepting the volatile heap management functions, which are used by PMDK internally. Note that with get operation there is no overhead as there are no intercepted malloc/free calls."   ⊢ p518 l53
  atoms:
    slowdown(vs(partial safety coverage, Native)) decreasing-in unsafe-objects-percentage | index=hashmap, op=insert, unsafe-objects-percentage=0-100% ⊢ F7 @ p518
    ∧ slowdown(vs(partial safety coverage, Native)) decreasing-in unsafe-objects-percentage | index=hashmap, op=remove, unsafe-objects-percentage=0-100% ⊢ F7 @ p518
    ∧ slowdown(vs(partial safety coverage, Native)) decreasing-in unsafe-objects-percentage | index=hashmap, op=get, unsafe-objects-percentage=0-100% ⊢ F7 @ p518
    ∧ slowdown(vs(partial safety coverage, Native)) > 1.0× | index=hashmap, op=insert+remove, unsafe-objects-percentage=100%, cause=ASan-malloc/free-interception-in-PMDK ⊢ F7 @ p518
    ∧ slowdown(vs(partial safety coverage, Native)) = 1.0× | index=hashmap, op=get ⊢ F7 @ p518
