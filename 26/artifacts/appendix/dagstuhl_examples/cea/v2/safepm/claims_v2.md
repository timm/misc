# eurosys2022-safepm — interesting claims v2 (RUBRIC_INTERESTING v0.1, DISCIPLINE v0.1)
Source ids: claim1 = artifact appendix (claim-maps/eurosys2022-safepm.json); bob = paper-body reader (cea/safepm.json); this file = anjo (third reader). Registry reused: cea/dsl/safepm/registry.json; additions listed per claim under 'new registry entries'. Loci: printed page and pdftotext -layout line; '(right column)' noted where the two-column layout makes the line ambiguous.

eurosys2022-safepm:I1   scope=method   generator=G3(seems-necessary-is-unnecessary)   stated_by_paper=implied   cea=3
  claim: A volatile-memory shadow sanitizer can be extended to a persistent heap without modifying its compiler pass or its runtime library, provided the persistent metadata is kept in the sanitizer's own shadow byte format and mmap-overlaid onto the address the sanitizer's fixed shadow-translation formula already expects.
  default belief denied / prior refuted: Default belief (the paper's own framing): 'the existing approaches are incompatible for PM' (ABS p506 l14-15) and mapping pool addresses to in-pool metadata 'would require changes to ASan's compiler pass' (S4.2 p512 l25-26). Registry: AddressSanitizer; new entry 'overmap'.
  atoms:
    count(modifications, AddressSanitizer) = 0 | component=compiler-pass ⊢ S5 @ p515 l28-29
    count(modifications, AddressSanitizer) = 0 | component=runtime-library, mechanism=overmap ⊢ S4.1 @ p511 l40-42
    safety(vs(SafePM, ASan w/ system heap)) = 0 attacks | outcome=always, workload=RIPE, repeats=3 ⊢ T5 @ p518 l11-13
    slowdown(vs(SafePM, ASan)) < 1.20× | workload=persistent indices, except=hashmap-get ⊢ S6.2 @ p516 l42-45
    size(persistent shadow memory) = 1/8 × pool | format=same-as(AddressSanitizer) ⊢ S4.1 @ p510 l62-64 ∧ p511 l54-55
  warrant: The unmodified ASan checks reach the same RIPE outcome on the PM heap (27/1/1306) as on the volatile heap, so the checks are consulting the overlaid persistent metadata; slowdown within 20% of ASan shows the checks were not degraded by the overlay. Zero-modification is a structural fact checkable in the artifact (ASan is stock gcc 9.3.0; only PMDK is forked).
  rebuttal: Requires (a) a sanitizer whose shadow address is a fixed linear function of the data address (GET_SM, p511 l48) so that a page-aligned mmap can land on it, and (b) the pool mapped at 8×page alignment and padded (p514 l112-117 right column). The paper itself limits applicability to shadow-memory tools (p514 l50-53); pointer-based schemes (SoftBound/CETS [68,70]) keep metadata per pointer and cannot be overlaid.
  instances: This paper: SafePM over ASan (only demonstrated instance). Paper asserts other shadow-memory tools [27,78] could be handled the same way but does not demonstrate it (p514 l52-55) — hence method, not law.
  evidence_strength: Measured (RIPE counts ×3 repeats, slowdowns averaged over ≥3 runs), no variance reported; zero-modification is verifiable structurally in the artifact.
  new registry entries: treatment: overmap (mechanism) — mmap of the PSM onto ASan's shadow address; defined p507 l36, p511 l40; evidence: S5 (§5 Implementation, p514-515); evidence: S4.2 (§4.2 System Operations, p511-513)

eurosys2022-safepm:I2   scope=law   generator=G2(antecedent/consequent)+G3(seems-general-is-local)   stated_by_paper=implied   cea=3
  claim: A heap sanitizer protects only the allocators it intercepts: if an application's objects move to an allocator the sanitizer does not wrap, exploitability rises back toward the unprotected level, and it returns to the protected level only when that allocator's (de)allocations are made to update the sanitizer's metadata.
  default belief denied / prior refuted: Default belief: 'compile with ASan and the heap is protected' — the paper reads Table 5 as 'ASan is able to prevent most attacks' (S6.4 p518 l56-58) and then shows this is local to the system heap. Registry: AddressSanitizer, ASan w/ system heap, ASan w/ PM pool heap, Intact.
  atoms:
    safety(Intact) = 306 attacks | outcome=always, workload=RIPE, repeats=3, compiler=gcc-9.3.0 ⊢ T5 @ p518 l10
    safety(ASan w/ system heap) = 27 attacks | outcome=always, workload=RIPE ⊢ T5 @ p518 l11
    safety(ASan w/ PM pool heap) = 119 attacks | outcome=always, workload=RIPE ⊢ T5 @ p518 l12
    safety(vs(ASan w/ PM pool heap, ASan w/ system heap)) = +92 attacks | outcome=always ⊢ T5 @ p518 l11-12
    safety(vs(ASan w/ PM pool heap, ASan w/ system heap)) = +11 attacks | outcome=sometimes ⊢ T5 @ p518 l11-12
    safety(vs(SafePM, ASan w/ system heap)) = 0 attacks | outcome=always ⊢ T5 @ p518 l11-13 ∧ safety(vs(SafePM, ASan w/ system heap)) = 0 attacks | outcome=sometimes ⊢ T5 @ p518 l11-13
  warrant: Same exploit suite, same compiler and stack protections (p518 l38-40); only the heap the victim allocates from changes. Moving to the un-wrapped PM heap multiplies always-successful attacks 4.4× (27→119); wrapping the PM allocator (Table 1) returns the count exactly to 27. The paper names the mechanism: 'the layout of the persistent heap is not available to ASan' (p518 l60-63).
  rebuttal: Coverage does not drop to the unprotected level (119, not 306) because stack and global instrumentation are allocator-independent; so the law is about heap objects only. For pointer-based bounds checkers the same coupling exists at allocation time (bounds must be recorded when the object is created), but the paper offers no evidence for them.
  instances: This paper: ASan × PM pool heap (Table 5) — 27 → 119 → 27. memcheck on PM [21]: works only through 'instrumentation built into PMDK' (S7 p519 l32-33), i.e. Valgrind also had to be told about the PM allocator to see that heap. KASAN [23] (cited p506 l55): the kernel sanitizer exists precisely because userspace ASan does not intercept the kernel's slab allocator — reader-supplied instance, not argued by the paper.
  evidence_strength: Measured counts, 3 repeats per exploit, suite re-run 'several times' for stability (p518 l48-50), artifact script run_ripe.sh; no per-attack breakdown by heap vs stack.
  new registry entries: treatment: KASAN (tool, ref [23]) — kernel ASan; alias 'Kernel Address Sanitizer'; evidence: S7 (§7 Related work, p518-519)

eurosys2022-safepm:I3   scope=method   generator=G3(seems-expensive-is-cheap)+G2(division)   stated_by_paper=implied   cea=3
  claim: In a persistent shadow-memory sanitizer the crash-consistent metadata bookkeeping (transactions, undo-log snapshots of shadow bytes on every alloc/realloc/free) is a minor cost; the dominant cost is the inline access check the sanitizer already imposed on volatile memory. Persistence of the safety metadata is nearly free relative to sanitization itself.
  default belief denied / prior refuted: Default belief set up by the paper: 'it is imperative to design a crash consistent safety mechanism' (ABS p506 l17-18) and that PM sanitizers carry 'prohibitive' overhead (S3 p508 l36-38). Registry: SafePM w/o ASan (the ablation), ASan, Native.
  atoms:
    slowdown(SafePM w/o ASan) < 1.20× | workload=persistent indices, op∈{insert,get,remove}, except=rtree-insert ⊢ S6.2 @ p515 l73-77 ∧ p516 l42
    slowdown(SafePM w/o ASan) = 1.34× | workload=rtree, op=insert ⊢ S6.2 @ p515 l75-76
    slowdown(SafePM) ∈ [1.68,2.00]× | workload=persistent indices, op=insert ⊢ F3 @ p515 l71-72 ∧ slowdown(SafePM) ∈ [1.16,1.50]× | op=get ⊢ F3 @ p515 l71-72 ∧ slowdown(SafePM) ∈ [1.68,1.87]× | op=remove ⊢ F3 @ p515 l72-73
    latency(vs(SafePM w/o ASan, Native)) < +0.3 ms | workload=recovery process, log∈[4KB,4MB], repeats=100 ⊢ T3 @ p517 l59-61
    latency(vs(ASan, Native)) ≈ +10 ms | workload=recovery process, log∈[4KB,4MB] ⊢ T3 @ p517 l61-63
    latency(vs(SafePM w/o ASan, Native)) ≈ 0 [vague: 'close to'] | workload=PM pool create/open, op=open ⊢ F6 @ p517 l32-35
    slowdown(vs(SafePM, ASan)) ≤ 1.08× | workload=pmemkv, threads∈[1,24], derived from 2.55/2.36 ⊢ F4 @ p516 l64-66
  warrant: Table 2's four variants form a 2×2 ablation (ASan on/off × wrappers on/off). In three independent experiments — indices (Fig 3), recovery (Table 3), pool open (Fig 6) — the wrappers-only term is within a few percent of native while the ASan term accounts for essentially the whole gap; SafePM ≈ ASan + ε.
  rebuttal: Fails for allocation-heavy operations: free costs 3.5-7.0× and atomic alloc/free become transactions with PSM snapshots (F5 p516 l64-71, l75-79); for these the paper attributes cost to both checks and wrappers and reports no ablation, so the wrapper term may dominate there. Also fails where red zones change alignment (hashmap get, p516 l45-47).
  instances: This paper: three experiments (Fig 3, Table 3, Fig 6) on one product — method, not law.
  evidence_strength: Measured with an explicit ablation variant; ≥3 runs (100 for recovery); no variance or CI; pool-open 'close to' is unquantified.
  new registry entries: evidence: S6.2 (§6.2 Performance Overheads, p515-517)

eurosys2022-safepm:I4   scope=method   generator=G2(cause)   stated_by_paper=yes   cea=3
  claim: If sanitizer metadata must stay crash-consistent with a persistent allocator's own heap metadata, the allocator's non-transactional (single-atomic-store) operations cannot be preserved: the two updates cannot be one atomic store, so every 'atomic' allocation or free is silently promoted to a logged transaction and pays more than its already-transactional counterpart.
  default belief denied / prior refuted: Default belief: an allocator's atomic fast path survives instrumentation. The paper names the cause: shadow modification 'cannot be performed with a single atomic operation in conjunction with the actual PM heap metadata modification' (S4.2 p513 l30-33). Registry: PM operations benchmark; cond mode=atomic|transactional.
  atoms:
    slowdown(SafePM) ∈ [2.4,5.8]× | workload=PM operations benchmark, op=alloc, mode∈{atomic,transactional}, decreasing-in object-size∈[64B,16KB], repeats=10 ⊢ F5 @ p516 l64-67
    slowdown(SafePM) ∈ [1.85,2.25]× | workload=PM operations benchmark, op=realloc ⊢ F5 @ p516 l67-69
    slowdown(SafePM) ∈ [3.5,7.0]× | workload=PM operations benchmark, op=free ⊢ F5 @ p516 l69-71
    slowdown(vs(SafePM|mode=atomic, SafePM|mode=transactional)) > 1× | workload=PM operations benchmark, op∈{alloc,realloc,free} ⊢ F5 @ p516 l75-79
    count(non-transactional operations preserved, SafePM) = 0 ⊢ S4.2 @ p513 l26-28
  warrant: The paper states the conversion is 'inevitable' (p513 l30) and reads Fig 5 as the atomic curves lying above the transactional ones 'as it transparently converts them into their transactional counterpart' (p516 l75-79). The per-object cost is a constant (snapshot + log entry), which is why alloc overhead falls with object size while free stays high.
  rebuttal: Would not hold for an allocator whose metadata word and the shadow bits fit in one atomic update (or a log-free design that colocates them), nor for read-only paths (get) that allocate nothing (F7 p518 l64-67). The atomic-vs-transactional gap is shown graphically only; no number is given.
  instances: This paper (Fig 5). Poseidon [31] (p519 l6-9) protects persistent allocator metadata with per-operation MPK domain switches — a different mechanism for the same coupling; not the same relation, so method not law.
  evidence_strength: Measured, 100K ops/experiment, average of 10 runs, no variance; mechanism stated by the paper; atomic-vs-transactional difference not quantified in text.

eurosys2022-safepm:I5   scope=method   generator=G2(division)+G2(contraries)   stated_by_paper=yes   cea=3
  claim: The space cost of per-object guard zones is set by the allocator's size-class padding, not by the guard size: where padding already absorbs two red zones the guards are free and the shadow array (1/8 of the pool) is the entire overhead; where object sizes sit tight against a size-class boundary the guards spill into the next class.
  default belief denied / prior refuted: Default belief: 2×16 B of red zone per object is a per-object space tax. Paper: red zones 'occupy space which is wasted to padding by the native PMDK allocator' (S6.3 p517 l58-61). Registry: persistent red zones, persistent shadow memory.
  atoms:
    space-overhead(SafePM) = 12.5% | workload∈{ctree,rbtree,hashmap}, op∈{insert,remove,get}, at=peak ⊢ T4 @ p517 l37-40
    space-overhead(SafePM) ∈ [13.8,14.25]% | workload=rtree, op∈{insert,remove,get} ⊢ T4 @ p517 l38
    size(persistent shadow memory) = 1/8 × pool ⊢ S6.3 @ p517 l55-57
    size(persistent red zones) = 16 B | count=2 per object ⊢ S6.2 @ p515 l55-57
    space-overhead(vs(SafePM, persistent shadow memory)) = 0% | workload∈{ctree,rbtree,hashmap} ⊢ T4 @ p517 l37-40 ∧ p517 l57-61
  warrant: 12.5% equals exactly the PSM fraction, so in three of four indices red zones added zero bytes at peak; only rtree, whose node sizes do not leave 32 B of padding, shows the extra 1.3-1.75 points.
  rebuttal: Fails for allocators without size-class rounding (bump or exact-fit allocators), which would pay the full 32 B per object; and the same red zones that are free in space are not free in time — for hashmap get they shift object alignment and add cache-line accesses (S6.2 p516 l45-47), a seems-independent-is-coupled effect the paper reports only for that case.
  instances: This paper (Table 4). ASan's own allocator sizes red zones by size class [80] — same design rationale, but the zero-cost relation is not reported there; method not law.
  evidence_strength: Measured at peak usage via artifact utils/pool_overhead.cpp and table_4.sh; single number per cell, no repeats stated.
  new registry entries: evidence: S6.3 (§6.3 Space Overhead, p517)

eurosys2022-safepm:I6   scope=method   generator=G2(cause)+G3(seems-independent-is-coupled)   stated_by_paper=implied   cea=2
  claim: Sanitizer slowdown is not a fixed multiplier of baseline throughput: under write contention, instrumentation slows each thread and thereby relieves contention on the shared structure, so the measured slowdown shrinks as thread count grows beyond the contention knee.
  default belief denied / prior refuted: Default belief: overhead ratios measured single-threaded transfer to multi-threaded runs. Paper: 'a significant drop in the overheads beyond 8 threads in the update-intensive workloads ... attributed to the native application suffering from increasing level of contention while the instrumentation decreases this stress' (S6.2 p516 l75-79). Registry: pmemkv.
  atoms:
    slowdown(ASan) ∈ [1.14,2.36]× | workload=pmemkv, threads∈[1,24], mix∈{50/50,95/5,random-read,seq-read} ⊢ F4 @ p516 l64-65
    slowdown(SafePM) ∈ [1.20,2.55]× | workload=pmemkv, threads∈[1,24] ⊢ F4 @ p516 l66
    slowdown(SafePM) decreasing-in threads | workload=pmemkv, mix=50/50, threads>8 ⊢ F4 @ p516 l75-77
    throughput-scaling(SafePM) = same-as(Native) [vague] | workload=pmemkv, threads∈[1,24] ⊢ F4 @ p516 l72-75
  warrant: The paper names the mechanism and Fig 4 shows the ratio falling with thread count only for the update-intensive mix; read-only mixes show no such knee, which is what the contention explanation predicts.
  rebuttal: No contention measurement (lock wait, cache-line bouncing) is reported; the attribution is inferred from the shape of the curve. Expect the effect to vanish on machines with fewer cores than the knee (8 here on 24 cores) and for read-dominated workloads.
  instances: This paper (Fig 4, 50/50 and 95/5 mixes). No second product; the paper cites none. Method.
  evidence_strength: Measured (10M ops, 1M entries, ≥3 runs) but the drop is not quantified and the cause is asserted, not tested; level 2.
  new registry entries: measure: throughput-scaling [qualitative] — shape of throughput vs threads; only 'similar' tokens, always [vague]

eurosys2022-safepm:I7   scope=method   generator=G2(cause)+G2(contraries)   stated_by_paper=yes   cea=3
  claim: Partial coverage cannot drive a shadow sanitizer's overhead to zero: a residual floor is set by the sanitizer's interception of the runtime library's volatile heap calls (malloc/free inside the PM library), independent of how many persistent objects are excluded; operations that trigger no volatile allocation have no floor.
  default belief denied / prior refuted: Default belief: excluding 100% of objects from checks recovers native speed. Paper: 'there is still an inevitable overhead that stems from ASan intercepting the volatile heap management functions, which are used by PMDK internally' (S6.6 p518 l58-63 right column). Registry: partial safety coverage.
  atoms:
    slowdown(partial safety coverage) decreasing-in unsafe-objects-% | workload=hashmap, op∈{insert,remove,get}, unsafe-objects∈[0,100]% ⊢ F7 @ p518 l53-58
    slowdown(partial safety coverage) > 1× | workload=hashmap, op∈{insert,remove}, unsafe-objects=100% ⊢ F7 @ p518 l58-63
    slowdown(partial safety coverage) ≈ 1× | workload=hashmap, op=get, unsafe-objects=100% ⊢ F7 @ p518 l64-67
  warrant: The floor appears only for operations that call PMDK routines which internally malloc/free (insert/remove) and is absent for get; the paper's mechanism (libc allocator interception by ASan's runtime) predicts exactly that split.
  rebuttal: The floor is a property of ASan's allocator replacement, not of the PM design; running with ASan's allocator interception disabled for the library, or an uninstrumented libc, would remove it. Partial coverage also carries a correctness trap: an 'unsafe' object touched from instrumented code is reported as an error because its PSM bytes stay poisoned (S4.3 p513 l55-59 right column).
  instances: This paper (Fig 7, hashmap only). No other index or product tested. Method.
  evidence_strength: Measured (Fig 7; artifact figure_7.sh), single index, no numbers given in text, no variance.
  new registry entries: evidence: S6.6 (§6.6 Partial Safety Coverage, p518)

eurosys2022-safepm:I8   scope=law   generator=G2(antecedent/consequent)   stated_by_paper=yes   cea=2
  claim: If a sanitizer rebuilds its metadata from scratch at every process start, then accesses on the recovery path to objects allocated in earlier runs are unchecked; only metadata that persists with the data — and is itself updated crash-consistently — can check them.
  default belief denied / prior refuted: Default belief: a heap sanitizer covers 'the heap' wherever it is accessed. Paper: 'Unlike with ASan, where the memory safety metadata is volatile and reconstructed from scratch on each application run, SafePM's memory safety metadata remains consistent and can be retrieved across reboots or failures' (S3.2 p510 l38-46). Registry: AddressSanitizer, memcheck, persistent shadow memory.
  atoms:
    count(detections, AddressSanitizer) = 0 | path=recovery, objects=allocated-in-prior-run [argued, not measured] ⊢ S3.2 @ p510 l39-46
    count(errors, pmemcheck) = 0 | workload∈{persistent indices, PM operations benchmark}, ASan=disabled, ops=10000 ⊢ S6.5 @ p518 l27-31 (right column)
    count(vs(memcheck|SafePM w/o ASan, memcheck|Native)) = 0 errors | workload=PM operations benchmark ⊢ S6.5 @ p518 l31-35 (right column)
    crash-consistency(persistent shadow memory) = validated [vague] | tool∈{pmemcheck,memcheck} ⊢ A.4.1 @ p523 l54-57
  warrant: Definitional: a checker can only consult metadata it holds; after restart a volatile sanitizer holds none for pre-existing objects until they are re-registered, and PMDK recovery touches them before any application allocation. The pmemcheck/memcheck runs show the persistent metadata survives crashes consistently, which is the precondition for the 'only' half.
  rebuttal: A volatile sanitizer could rebuild metadata by walking the persistent heap at open (re-poisoning from allocator metadata); the paper neither measures nor rules out that alternative, and it would cost a full-heap scan per open. The paper also never runs an experiment that plants a violation on the recovery path (only artifact tests do).
  instances: ASan [80]: volatile shadow, reconstructed per run (p510 l39-41). memcheck [16,21]: 'no persistent memory overhead' i.e. volatile metadata (S7 p519 l35-36). SafePM: the persistent contrast instance (this paper).
  evidence_strength: Argument plus crash-consistency validation runs; no measurement of recovery-path detection in the paper; level 2.
  new registry entries: evidence: S3.2 (§3.2 Design Challenges, p509-510)

eurosys2022-safepm:I9   scope=method   generator=G6(enthymeme)+G2(contraries)   stated_by_paper=yes   cea=1
  claim: 'Transparent' here means source-transparent, not data-transparent: because the sanitizer replaces the pool's root object with its own shadow root, pools are not interchangeable between sanitized and unsanitized builds, so adopting or dropping the sanitizer forces pool recreation — which, whatever its runtime overhead, makes it a development-phase tool.
  default belief denied / prior refuted: Unstated premise behind 'no source code modifications' (S1 p507 l26-27): that a drop-in library is drop-in for existing data. Internal tension: 'a persistent pool created by SafePM is a valid PMDK pool' (S1 p507 l50-51) versus 'Persistent pools created by PMDK are not compatible with SafePM, and vice versa' (S4.3 p514 l27-28). Registry: PM pool; new entry 'shadow root object'.
  atoms:
    count(source modifications, SafePM) = 0 ⊢ S1 @ p507 l26-27
    compatibility(vs(PM pool|SafePM, PM pool|PMDK)) = no [vague] ⊢ S4.3 @ p514 l27-28
    count(detections, SafePM w/o ASan) = 0 | ASan=disabled ⊢ S4.3 @ p514 l32-33
    size(PM pool) ≤ 128 GB | cause=PSM≤16GB ⊢ S4.3 @ p514 l11-21
  warrant: The shadow root object is 'from libpmemobj's perspective ... the root object of the PM pool' and the wrappers hide its extra fields (S4.1 p511 l39-48 right column); an unwrapped PMDK sees the wrong root, and a SafePM open of an unwrapped pool finds no PSM and treats creation as torn (S4.2 p512 l42-45). The paper's own usage model is 'during the development phase' (S3 p509 l22-25 right column).
  rebuttal: Data-transparency could be bought by storing the shadow in a side file keyed by pool id; the paper chooses in-pool placement so that the same PMDK transactions give crash consistency for free (S3.2 p510 l27-32). The trade is therefore: free crash consistency ⇔ pool incompatibility.
  instances: This paper only.
  evidence_strength: Stated design facts; no measurement; level 1.
  new registry entries: treatment: shadow root object (system component) — struct shadow_root {psm, app_root, app_root_size}; defined p511 l39-48; measure: compatibility [qualitative] — pool interchangeability between builds; only yes/no tokens, [vague]

eurosys2022-safepm:I10   scope=method   generator=G4(dissoi logoi)   stated_by_paper=yes   cea=3
  claim: pmem-valgrind memcheck's standing as the state of the art for persistent-memory violation detection does not survive on effectiveness: a compile-time shadow sanitizer with persistent metadata stops 35 more RIPE attacks (62→27 always-successful) — though memcheck keeps two advantages the paper concedes and never measures against.
  default belief denied / prior refuted: Prior claim refuted: memcheck [21] as 'the current state-of-the-art for detecting memory violations in persistent memory' (S6.4 p518 l36-38); also the paper's unquantified 'prohibitive ... overheads (e.g., memcheck [16])' (S3 p508 l36-38). Registry: memcheck, Valgrind.
  atoms:
    safety(memcheck) = 62 attacks | outcome=always, workload=RIPE ⊢ T5 @ p518 l14
    safety(vs(SafePM, memcheck)) = -35 attacks | outcome=always ⊢ T5 @ p518 l13-14
    safety(vs(SafePM, memcheck)) = +1 attacks | outcome=sometimes ⊢ T5 @ p518 l13-14
    slowdown(memcheck) = much-larger [vague, never measured] ⊢ S7 @ p519 l36-37
    space-overhead(memcheck) = 0% [stated] ⊢ S7 @ p519 l35-36
    count(compiler support, memcheck) = 0 [binary-only] ⊢ S7 @ p519 l34-35
  warrant: Same RIPE suite, same gcc, memcheck run as variant (v) alongside SafePM; SafePM's 27 equals ASan's volatile-heap figure while memcheck leaves 62 always-exploitable. The paper adds that memcheck's spatial detection 'is not as precise' (p519 l37-38).
  rebuttal: The refutation is on effectiveness only. memcheck needs no compiler support and no persistent space (12.5% for SafePM); the paper never measures memcheck's runtime overhead, so the 'prohibitive' half of the prior belief is not tested. memcheck also scores 0 on 'sometimes' vs SafePM's 1.
  instances: This paper (Table 5).
  evidence_strength: Measured RIPE counts (3 repeats); overhead comparison absent; level 3 for the effectiveness atoms only.

eurosys2022-safepm:I11   scope=method   generator=G3(seems-necessary-is-unnecessary)+G4   stated_by_paper=implied   cea=3
  claim: Neither a memory-safe language nor hardware protection keys are necessary to obtain PM heap memory safety and allocator-metadata protection at test time: a persistent shadow array initialised to 'inaccessible' gives both, without changing the allocator — but only as dynamic detection on executed paths with red-zone granularity, never as a static guarantee.
  default belief denied / prior refuted: Refutes the premise of Corundum [44] that PM memory safety requires a Rust library with static enforcement (S3 p508 l38-39; S7 p519 l24-31), and of Poseidon [31] that persistent-metadata protection requires Intel MPK and allocator changes (S4.3 p513 l38-41 right column; S7 p519 l6-9). New registry entries: Corundum, Poseidon.
  atoms:
    safety(vs(SafePM, ASan w/ system heap)) = 0 attacks | outcome=always, workload=RIPE ⊢ T5 @ p518 l11-13
    count(modifications, PMDK) = 0 | purpose=metadata-protection, mechanism=PSM-initialised-inaccessible ⊢ S4.3 @ p513 l34-41 (right column)
    count(source modifications, SafePM) = 0 ⊢ S1 @ p507 l26-27
    count(bugs, PMDK) = 2 | found-by=SafePM, classes={off-by-one overflow, invalid free} ⊢ S6.7 @ p518 l70-82 (right column)
    count(detections, SafePM) = 0 | class=intra-object-overflow ⊢ S4.3 @ p514 l5-8 ∧ count(detections, SafePM) = 0 | class=OOB-landing-inside-other-object ⊢ S4.3 @ p514 l9-10
    size(persistent red zones) = 16 B | detects overflow ≤ 16 B only ⊢ S4.1 @ p511 l36-38 (right column)
  warrant: PMDK's heap-metadata region is never allocated through the API, so its shadow bytes stay poisoned and any application access is caught (p513 l34-41); RIPE equivalence with ASan on the volatile heap shows the dynamic protection is as good as the field's default tool. Two real PMDK bugs found without any Rust or MPK.
  rebuttal: Explicit limits: intra-object overflows and out-of-bounds accesses that land in another object are missed (p514 l4-10), temporal safety is probabilistic (p513 l10-11), and detection only covers executed paths — Corundum's static guarantee excludes these entirely. Metadata protection also relies on the PSM staying poisoned rather than on mprotect (p514 l57-59 right column), so uninstrumented code (PMDK internals) can still corrupt it.
  instances: This paper. Contrast systems: Corundum [44] (static, Rust), Poseidon [31] (MPK) — cited by the paper, not measured against.
  evidence_strength: Measured RIPE equivalence and two found bugs; metadata-protection claim is argued, not tested; level 3.
  new registry entries: treatment: Corundum (system, ref [44]) — Rust PM library with statically-enforced safety; defined p508 l39; treatment: Poseidon (system, ref [31]) — PM allocator protecting persistent metadata with Intel MPK; defined p519 l6; evidence: S6.7 (§6.7 Discovered Bugs, p518)

eurosys2022-safepm:I12   scope=product   generator=G6(enthymeme)+G2(division)   stated_by_paper=implied   cea=3
  claim: Persistent metadata moves the sanitizer's setup cost from every process start (ASan rebuilds its shadow each run) to once per pool lifetime — a create cost of seconds that grows with pool size because 1/8 of the pool is written as poisoned shadow — plus a fixed ~20 ms per open; 'one-time, hence irrelevant' presumes pools outlive their creation by orders of magnitude, which is false for test suites that create a fresh pool per test.
  default belief denied / prior refuted: Unstated premise behind 'pool creation is an one-time operation, hence, the high overhead is largely irrelevant to application performance' (S6.2 p517 l40-42). Registry: PM pool create/open, persistent shadow memory.
  atoms:
    latency(SafePM) ≈ 30 ms | workload=PM pool create/open, op=open, pool-size∈[256MB,128GB] ⊢ F6 @ p517 l30-32
    latency(Native) ≈ 10 ms | workload=PM pool create/open, op=open ⊢ F6 @ p517 l31-32
    slowdown(SafePM) ≤ 3× | workload=PM pool create/open, op=open ⊢ F6 @ p517 l32
    latency(SafePM) increasing-in pool-size | workload=PM pool create/open, op=create, pool-size∈[256MB,128GB] ⊢ F6 @ p517 l35-38
    latency(SafePM) = a-few-seconds [vague] | op=create ⊢ S6.2 @ p517 l37-38
    size(persistent shadow memory written at create) = 1/8 × pool | initialised=inaccessible ⊢ S4.1 @ p511 l54-57
  warrant: The paper names the create mechanism ('overmap and initialize the PSM object, which grows with the size of the pool', p517 l38-40) and the open mechanism (ASan checks, since w/o-ASan is close to native, p517 l32-35). At 128 GB the create step must write 16 GB of shadow.
  rebuttal: From the paper: create is one-time for a long-lived pool. From the artifact: its own tests (A.5 p524 l50-56) and pmembench runs create pools per experiment, so the create cost is paid per test and dominates short tests; at 128 GB it is tens of seconds.
  instances: This paper (Fig 6).
  evidence_strength: Measured, ≥3 runs, no variance; create times given only as 'a few seconds' in text (Fig 6 log scale); the 10 ms vs 15 ms native-open discrepancy between Fig 6 and Table 3 is unexplained.

eurosys2022-safepm:I13   scope=product   generator=G2(cause)   stated_by_paper=implied   cea=3
  claim: The sanitizer's recovery-time penalty is a fixed per-open cost, not a per-log-entry cost: undo-log replay runs inside uninstrumented library code, so the ASan term stays ≈10 ms across a 1000× range of log sizes while native recovery itself grows with the log.
  default belief denied / prior refuted: Default belief: instrumentation slows recovery in proportion to the work recovered. The paper says only 'approximately 10 ms' (S6.2 p517 l61-63); the constancy across log sizes and its cause are reader-derived from Table 3 and §5. Registry: recovery process.
  atoms:
    latency(Native) = 15.00 ms | workload=recovery process, log=4KB, repeats=100 ⊢ T3 @ p517 l30 ∧ latency(Native) = 19.13 ms | log=4MB ⊢ T3 @ p517 l30
    latency(vs(ASan, Native)) = +10.23 ms | workload=recovery process, log=4KB ⊢ T3 @ p517 l30-32
    latency(vs(ASan, Native)) = +10.32 ms | workload=recovery process, log=4MB ⊢ T3 @ p517 l30-32
    latency(vs(SafePM, ASan)) ∈ [-0.01,+0.34] ms | workload=recovery process, log∈[4KB,4MB] ⊢ T3 @ p517 l32-33
    count(functions compiled with ASan, PMDK) = 0 | reason=internals manipulate PSM ⊢ S5 @ p515 l34-38
  warrant: An additive constant (10.23-10.34 ms) over log sizes 4 KB-4 MB while the native time rises 15.00→19.13 ms means the instrumented part does no per-entry work; PMDK internals, which perform the replay, are deliberately not compiled with ASan (p515 l34-38), so the 10 ms is the instrumented application's open/overmap path.
  rebuttal: If PMDK internals were instrumented, or if the application's own recovery code touched every recovered object, the penalty would scale with log size. The fixed term also disagrees between experiments (≈10 ms here vs ≈20 ms in Fig 6 pool open), which the paper does not reconcile.
  instances: This paper (Table 3).
  evidence_strength: Measured, 100 repetitions per cell, no variance; the recovery microbenchmark is not in the artifact (per the bob reader's inspection); level 3 on the paper's numbers.

eurosys2022-safepm:I14   scope=method   generator=G1(definition)   stated_by_paper=yes   cea=1
  claim: 'Persistent-memory memory safety' is not a new class of bug but the familiar spatial and temporal classes under three changed conditions — a fat persistent-pointer representation, a separate persistent allocator with persistent heap metadata, and a recovery code path — so a PM sanitizer is an allocator-integration and metadata-lifetime problem, not a new-checker problem.
  default belief denied / prior refuted: Default belief: PM needs a new kind of memory-safety checker. Paper: 'although the types of memory safety vulnerabilities on PM remain the same as those on volatile memory ... memory safety needs to be further ensured for the recovery code paths' (S1 p507 l13-18); 'the state-of-the-art memory safety approaches for volatile memory are insufficient for PM. Unlike volatile memory ... persistent pointer representation ... allocators designed for PM' (S1 p507 l7-13).
  atoms:
    count(new vulnerability classes, PM) = 0 ⊢ S1 @ p507 l13-15
    count(bugs, PMDK) = 2 | found-by=SafePM, classes∈{spatial: off-by-one overflow, temporal: invalid free} ⊢ S6.7 @ p518 l70-82 (right column)
    count(modifications, AddressSanitizer) = 0 | component∈{compiler-pass, runtime-library} ⊢ S5 @ p515 l28-29 ∧ S4.1 @ p511 l40-42
  warrant: The two real bugs found are a classic overflow and a classic invalid free; everything SafePM adds (Table 1 wrappers, PSM placement, shadow root) touches the allocator and metadata lifetime, and nothing touches the checker. That is the definitional content of the paper's claim.
  rebuttal: If PM introduced violations with no volatile analogue (e.g. stale persistent pointer after pool relocation, torn-write partial objects), a new checker class would be needed; the paper does not look for such classes and its RIPE suite is volatile-heap-derived.
  instances: This paper. Same diagnosis is the premise of memcheck-for-PM [21] (allocator hooks added to an existing checker, p519 l32-33).
  evidence_strength: Argument, supported by the composition of the design and two found bugs; level 1.

eurosys2022-safepm:I15   scope=method   generator=G6(enthymeme)   stated_by_paper=yes   cea=1
  claim: Without an explicit quarantine, a shadow-memory sanitizer's temporal-safety detection is exactly as strong as the allocator's reuse delay: use-after-free and double-free are caught only if they occur before the region is handed out again, so the temporal guarantee rests on an allocator policy the paper observes ('based on our experience') but never measures.
  default belief denied / prior refuted: Field default (ASan's own design) that a quarantine is needed for temporal safety (S2.3 p508 l52-55); the paper drops it and states the unmeasured premise: 'SafePM has no explicit quarantine ... but based on our experience, libpmemobj delays reallocating a deallocated region of PM' (S4.2 p513 l8-10). Registry: SafePM, PMDK.
  atoms:
    count(quarantine, SafePM) = 0 ⊢ S4.2 @ p513 l8-9
    safety(SafePM) = probabilistic [vague] | class=temporal ⊢ S4.3 @ p513 l10-11 (right column)
    count(detections, SafePM) ∃ | class∈{use-after-free, double-free}, cond=before-region-reallocated ⊢ S4.3 @ p513 l17-21 (right column)
    count(detections, SafePM) = 0 | class=double-free, cond=within-single-transaction, mechanism=libpmemobj-deferred-free (explicit wrapper check added) ⊢ S4.2 @ p513 l4-8
  warrant: The paper's own text bounds the detection window by 'before the PM region is allocated again' (p513 l20-21); Table 5 does not separate temporal from spatial attacks, and no experiment varies allocation pressure after a free.
  rebuttal: An allocator with immediate (LIFO free-list) reuse defeats detection entirely; under allocation pressure PMDK's delay shrinks. Conversely, a persistent quarantine could be added at the cost of persistent space and of a quarantine that itself must be crash-consistent.
  instances: This paper. ASan [80]: the contrast instance that keeps a quarantine (p508 l52-55).
  evidence_strength: No measurement of temporal detection rate or of PMDK's reuse delay; level 1.

## discarded (prior trite claims that failed the filter; reason in five words)
  bob:eurosys2022-safepm:C1 — design announcement; novelty token vague
  bob:eurosys2022-safepm:C2 — bare RIPE equivalence; absorbed I2,I10,I11
  bob:eurosys2022-safepm:C3 — bare slowdown ranges; abstract restatement
  bob:eurosys2022-safepm:C4 — measurement plus cause; absorbed I4
  bob:eurosys2022-safepm:C5 — measurement plus cause; absorbed I12
  bob:eurosys2022-safepm:C6 — bare recovery numbers; absorbed I3,I13
  bob:eurosys2022-safepm:C7 — measurement plus cause; absorbed I5
  bob:eurosys2022-safepm:C8 — zero-error tally; no mechanism
  bob:eurosys2022-safepm:C9 — measurement plus cause; absorbed I7
  bob:eurosys2022-safepm:C10 — bug tally; no general relation
  claim1:eurosys2022-safepm:C1 — abstract restatement; 'reasonable' vague
  claim1:eurosys2022-safepm:C2 — bare equivalence; absorbed I2
  claim1:eurosys2022-safepm:C3 — qualitative 'preserves'; no atom
  claim1:eurosys2022-safepm:C4 — bug tally; no relation

## counts
  scope: law=2, method=11, product=2
  primary generator: G1=1, G2=7, G3=3, G4=1, G6=3
  ids: I1(method), I2(law), I3(method), I4(method), I5(method), I6(method), I7(method), I8(law), I9(method), I10(method), I11(method), I12(product), I13(product), I14(method), I15(method)
