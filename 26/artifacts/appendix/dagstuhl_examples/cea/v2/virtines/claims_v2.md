# Interesting claims v2 — eurosys2022-isolating-at-the-hardware-limit-with-virtines

Sources: DISCIPLINE.md v0.1, RUBRIC_INTERESTING.md v0.1. Registry: cea/dsl/virtines/registry.json (reused; additions listed per claim and collected at the end). Loci are printed proceedings pages 644-662, lines from `pdftotext -layout -f N -l N`.

eurosys2022-isolating-at-the-hardware-limit-with-virtines:I1   scope=law   generator=G3(seems-expensive-is-cheap)+G4   stated_by_paper=yes   cea=3
  claim: Hardware virtualization is not what makes a virtual machine slow to start; the software booted inside it is. With a guest image of kilobytes and no platform emulation, creating and entering a hardware-virtualized context costs on the order of the host's VM-enter syscall (microseconds), three to five orders of magnitude below a Linux VM boot.
  default belief denied / prior refuted: Default belief (paper, S8 @ p656 l27-31): 'the received wisdom is that when using hardware virtualization, creating a new isolated context for every isolation boundary crossing is too expensive.' Prior claim refuted: Faasm [70] (Shillaker & Pietzuch, USENIX ATC 2020) is 'partly based on the premise that hardware virtualization is simply too expensive' (S8 @ p657 l70-73). Registry: Faasm (new entry).
  atoms:
    latency(minimal-runtime) < 30K cycles ≈ 12µs | mode=64-bit, machine=tinker ⊢ T1 @ p648 l29-30
    latency(vs(Wasp+C, vmrun)) ≤ +4% | machine=tinker ⊢ F8 @ p650 l60-62
    latency(vs(Wasp+C, Linux pthread)) < 0 ("much lower") ⊢ F8 @ p650 l52-54  [vague]
    latency(vs(vmrun, Linux process)) < 0 ("far outstrip") ⊢ F2 @ p647 l23-28  [vague]
    latency(Linux-VM-boot) ∈ hundreds of ms | hypervisor=QEMU/KVM ⊢ S4.2 @ p647 l37-38
    fraction(Linux-VM-boot) ≈ 30% | component=ACPI-scan+ACPI-config+PCI-enumeration+rootfs ⊢ S4.2 @ p647 l40-42
    latency(Unikraft) ∈ [10µs, 100µs] | workload=trivial image ⊢ S6.2 @ p653 l15-16
    latency(MirageOS/Solo5-HVT) ≈ 12ms | workload=no-op ⊢ S6.2 @ p653 l21-24
    latency(OSv) ≈ 600ms | workload=no-op, machine=tinker ⊢ S6.2 @ p653 l19-21
  warrant: Table 1 bounds the entire mode-transition boot at <30K cycles and Figure 8 puts a pooled context within 4% of the KVM_RUN ioctl, while the same hypervisor (KVM) takes hundreds of ms to boot Linux and 30% of that time is ACPI/PCI/rootfs work that a function image never needs. The ordering Wasp < Unikraft < Solo5/MirageOS < OSv < Linux VM tracks guest-software size, not the virtualization mechanism, which is constant across them.
  rebuttal: Fails once the image exceeds ~2MB (start-up becomes memory-copy bound, I4) or once per-invocation hypercalls dominate (I6). Under a Type-II VMM the host ioctl and ring transitions remain a floor of ~5µs per crossing (T2 @ p652 l10; S7.2 @ p656 l38-42).
  instances:
    - This paper: Wasp on KVM (F8, T1) and on Hyper-V ('similar', S4.1 @ p647 l41-45); SGX enclave create/ECALL 'similar behavior' (F8 @ p650 l63-68).
    - Unikraft [42] (Kuenzer et al., EuroSys 2021): 10s-100s µs boot for trivial images (cited p653 l15-16).
    - Solo5 HVT [12] / MirageOS [54] ~12ms no-op vs OSv [40] ~600ms on the same testbed (p653 l19-24): larger runtime, longer boot, same KVM.
    - Firecracker [13] (Agache et al., NSDI 2020): omits PCI/ACPI/network features to cut boot (p647 l45-47).
  evidence_strength: Strong for the product instance (artifact-reproduced F8, T1; E1/E4). The cross-system ordering rests on the authors' own OSv/MirageOS measurements plus Unikraft's published numbers; Figure 2 numbers are not stated in the text, so the process/pthread comparisons are qualitative.
  new_registry_entries: Faasm (prior-work, [70]); Linux-VM-boot (baseline: stock Linux VM booted under QEMU/KVM, p647 l37-38); Unikraft (prior-work, [42]); MirageOS/Solo5-HVT (prior-work, [54][12]); OSv (prior-work, [40]); Firecracker (prior-work, [13]); measure fraction [%] (share of a total cost attributed to a component); evidence S8 (§8 Related Work, p656-657); evidence S7.2 (§7.2 Limitations, p655-656)

eurosys2022-isolating-at-the-hardware-limit-with-virtines:I2   scope=method   generator=G2(definition/division; cause)+G8   stated_by_paper=yes   cea=3
  claim: The cost of bringing up a hardware-virtualized context is dominated by one component, page-table construction for the identity map (28K cycles; Table 1 minima sum to ~36K, the paper quotes the whole boot at <30K), so an isolated function that can run without paging (real or protected mode) skips most of the boot cost; mode selection is a performance knob for isolated-function toolchains.
  default belief denied / prior refuted: Denies the implicit belief that VM boot cost is diffuse and mechanism-bound; it is one avoidable software step (paging setup) plus a surprisingly costly PE-bit flip.
  atoms:
    latency(minimal-runtime) = 28109 cycles | component=Paging identity mapping ⊢ T1 @ p648 l5
    latency(minimal-runtime) = 4118 cycles | component=Load 32-bit GDT (lgdt) ⊢ T1 @ p648 l10
    latency(minimal-runtime) = 3217 cycles | component=Protected transition ⊢ T1 @ p648 l6
    latency(minimal-runtime) = 681 cycles | component=Long transition (lgdt) ⊢ T1 @ p648 l7
    latency(minimal-runtime) = 74 cycles | component=First Instruction ⊢ T1 @ p648 l11
    latency(vs(16-bit mode, 64-bit mode)) ≈ -10K cycles | workload=fib(20), machine=tinker ⊢ F3 @ p648 l24-27
    latency(vs(32-bit mode, 64-bit mode)) ≈ 0 ("essentially the same") | workload=fib(20) ⊢ F3 @ p648 l22-24  [vague]
  warrant: Table 1 gives per-component minima; paging is 28109 of the sum (~77%), and the paper states the most significant Table 1 costs 'are not incurred when executing in 16-bit mode' (p648 l21-22), which is why 16-bit fib(20) is ~10K cycles cheaper while 32- and 64-bit are equal (both pay paging + protected setup). The paging cost is explained mechanistically: three levels of page tables (12KB of references), control-register writes, and EPT construction in KVM (p648 l31-33).
  rebuttal: Only if 'the virtine is short-lived (on the order of microseconds) and can feasibly execute in real-mode' (p648 l24-27); the artifact warns that 'on some [machines] there is little difference' between modes (E2 @ p662 l36-38). The saving is bounded by ~10K cycles ≈ 4µs, so it matters only against a µs-scale budget.
  instances:
    - This paper: T1, F3 (E1, E2 reproduce on 9 machines per artifact).
    - Echo server keeps the context in protected mode without paging and reaches C main in ~10K cycles (F4 @ p648 l48-50).
  evidence_strength: Moderate-strong: minima rather than distributions; the 10K-cycle mode saving is read from Figure 3 with a false origin, and E2 concedes machine dependence.

eurosys2022-isolating-at-the-hardware-limit-with-virtines:I3   scope=law   generator=G2(antecedent/consequent)+G8   stated_by_paper=implied   cea=3
  claim: Per-invocation hardware isolation adds a fixed cost c that is independent of the work w done inside the isolated unit, so slowdown = 1 + c/w; for compute-bound functions the overhead becomes negligible (<3%) once w is roughly ten times c, which with snapshot-restored contexts of tens of kilobytes is about 100µs of work.
  default belief denied / prior refuted: Denies the belief that hardware isolation imposes a proportional (multiplicative) tax on execution; the tax is additive and amortizable. Rebuts the appendix's own 'about 10×' amortization-point claim (C5 @ p661 l49-52), which the body's 2.5× (F11) does not support.
  atoms:
    slowdown(vs(virtine+snap-fib, native-fib)) = 6.6× | n=0, machine=tinker ⊢ F11 @ p652 l26-27
    slowdown(vs(virtine+snap-fib, native-fib)) = 1.03× | n=25 ⊢ F11 @ p652 l30-31
    slowdown(vs(virtine+snap-fib, native-fib)) = 1.01× | n=30 ⊢ F11 @ p652 l31
    amortization-work(virtine+snap-fib) ≈ 100µs ⊢ F11 @ p652 l33-34
    speedup(vs(virtine+snap-fib, virtine-fib)) = 2.5× | n=0 ⊢ F11 @ p652 l47-50
    latency(virtine+snap-openssl) ≈ 16µs | image-size=21KB (per invocation, read off F12) ⊢ S6.4 @ p654 l8-10
  warrant: Slowdown falls monotonically from 6.6× at zero work to 1.01× at fib(30) while c (shell provisioning + snapshot restore + marshalling) is unchanged across n; that is exactly the 1 + c/w curve. With c ≈ 5-16µs (T2 @ p652 l10; p654 l8-10), c/w < 0.03 at w = 100µs matches the reported crossover.
  rebuttal: Fails when the isolated unit's cost is not fixed per invocation: every host interaction adds ~5µs of exits that scale with I/O count, not with w (I6); and when invocations are 'many thousands of times per second' with tiny w (OpenSSL AES blocks) the fixed cost is 'amplified' to 17× (S6.4 @ p653 l53-55, p654 l6-8). Snapshot bars in F11 include the initial snapshot, so steady-state c is smaller than shown (p652 l50-53).
  instances:
    - This paper: F11 (E5), corroborated by S6.4 OpenSSL (17× at 16KB blocks, i.e. w ≪ c).
    - Table 2 systems (T2 @ p652 l5-10): fixed crossing costs of 0.1µs (Hodor [32]), 0.5µs (SeCage [51]), 0.9µs (Enclosures [27]), 2.01µs (LwC [48]), ~60µs (Wedge [20]) each define their own amortization point under the same law.
    - Enclosures [27] observed the same amortization for connection sandboxing (cited p653 l22-24).
  evidence_strength: Strong within the paper (E5 reproducible, monotone series over n = 0..30); the general law is the reader's fit of the additive model, which the paper states only as 'as expected' amortization.
  new_registry_entries: Hodor (baseline-published, [32], T2); SeCage (baseline-published, [51], T2); Enclosures (baseline-published, [27], T2); LwC (baseline-published, [48], T2); Wedge (baseline-published, [20], T2)

eurosys2022-isolating-at-the-hardware-limit-with-virtines:I4   scope=method   generator=G2(cause)+G8   stated_by_paper=yes   cea=3
  claim: Snapshot-restore by memory copy makes isolated-context start-up latency linear in image size once the image exceeds a few MB, with slope 1/memcpy-bandwidth; beyond that knee the hypervisor is irrelevant and only copy-on-write (or a smaller image) can lower start-up cost.
  default belief denied / prior refuted: Denies the belief that start-up latency is a hypervisor property; above the knee it is a memory-system property, and the 'tailor the image to the function' design rule is a performance requirement, not only an isolation nicety.
  atoms:
    latency(virtine-halt) = 2.3ms | image-size=16MB, machine=tinker ⊢ F12 @ p653 l4-5
    throughput(virtine-halt) ≈ 6.8GB/s | image-size=16MB ⊢ F12 @ p653 l5
    throughput(memcpy) = 6.7GB/s | machine=tinker ⊢ S6.2 @ p653 l5-7
    knee-image-size(virtine-halt) ≈ 2MB ⊢ F12 @ p661 l55-56
    knee-image-size(virtine-halt) ∈ [1MB, 2MB] ⊢ E6 @ p662 l22-23
    latency(virtine+snap-openssl) ≈ 16µs | image-size=21KB ⊢ F12 @ p654 l8-10
    size(virtine) ≈ 16KB | typical image ⊢ S2 @ p645 l55-57
  warrant: At 16MB the measured start-up throughput (6.8GB/s) equals the machine's memcpy bandwidth (6.7GB/s) within 2%, and the paper's mechanism statement is explicit: 'Wasp's snapshotting mechanism currently uses memcpy to populate a virtine's memory image with the snapshot' (S7.2 @ p656 l26-30). The OpenSSL case is diagnosed the same way: 'virtine creation in this example is memory bound, since copying the snapshot comprises the dominant cost' (p654 l10-12).
  rebuttal: 'Where exactly the knee occurs depends on the memory copy bandwidth of the machine' (E6 @ p662 l24-25). Below the knee, fixed provisioning cost dominates and image size is nearly free. Copy-on-write as in SEUSS [21] is expected to 'reduce [this cost] drastically' (p653 l9-11), which would flatten the slope.
  instances:
    - This paper: F12 (E6), S6.4 (21KB → 16µs), S6.5 Duktape (~578KB image, p655 l53-54).
    - SEUSS [21] (Cadden et al., EuroSys 2020) uses copy-on-write precisely to escape this bound (cited p653 l9-11, p656 l33-36).
  evidence_strength: Strong: two independent measurements (start-up throughput vs memcpy bandwidth) agree; memcpy method not described; only one machine reported for the knee.
  new_registry_entries: SEUSS (prior-work, [21]); evidence S2 (§2 Virtines, p645)

eurosys2022-isolating-at-the-hardware-limit-with-virtines:I5   scope=law   generator=G2(contraries)+G3(seems-necessary-is-unnecessary)+G8   stated_by_paper=yes   cea=3
  claim: Snapshotting an initialized isolated context pays off only when the initialization work it skips exceeds the cost of restoring the snapshot image; when in-context initialization is trivial or memory bandwidth is scarce, snapshotting is neutral or harmful.
  default belief denied / prior refuted: Denies the belief that checkpoint/snapshot is an unconditional win for cold starts (the serverless literature's default: SEUSS [21], Catalyzer [26], SOCK [60]). The paper's own appendix supplies the contrary case.
  atoms:
    speedup(vs(virtine+snap-fib, virtine-fib)) = 2.5× | n=0 ⊢ F11 @ p652 l47-50
    overhead(vs(virtine+snap-js, virtine-js)) ≈ -50% ("roughly 2×" reduction) ⊢ F14 @ p654 l21-25
    throughput(vs(virtine+snap-http, native-http)) = -12% ⊢ F13 @ p653 l56-58
    throughput(vs(virtine+snap-http, virtine-http)) < 0 | memory-bandwidth=limited ⊢ E7 @ p662 l36-38  [vague]
    latency(virtine-halt) ∝ image-size | image-size > 2MB ⊢ F12 @ p653 l4-7
  warrant: Snapshot gain scales with skipped initialization: 2.5× for a libc-only fib image, ~2× for Duktape whose init 'avoids many calls to malloc and other expensive functions' (p654 l21-22), and the appendix generalizes: 'Snapshotting improves performance when environment setup in the virtual context is non-trivial' (C8 @ p661 l72-73). Snapshot cost scales with image size at memcpy bandwidth (I4). The sign of the net effect is therefore the sign of (init skipped) − (image/bandwidth).
  rebuttal: The harmful case is stated only as an expectation for evaluators ('may actually reduce performance ... on machines with limited memory bandwidth', E7 @ p662 l36-38) and is not measured in the body; F11 snapshot bars include the initial snapshot cost, so steady-state gains are understated (p652 l50-53).
  instances:
    - This paper: F11 (fib), F14 (Duktape), F13 (HTTP), E7 contrary condition.
    - SEUSS [21], SOCK [60], Catalyzer [26] achieve sub-20ms cold starts by caching initialized runtime state (p655 l15-18; p657 l4-10), i.e. the high-init regime where the law predicts a win.
  evidence_strength: Moderate: the positive branch is measured three times; the negative branch is asserted, not measured.
  new_registry_entries: Catalyzer (prior-work, [26]); SOCK (prior-work, [60])

eurosys2022-isolating-at-the-hardware-limit-with-virtines:I6   scope=method   generator=G2(division; cause)+G1(policy)+G8   stated_by_paper=yes   cea=3
  claim: For I/O-bound functions under a hosted (Type-II) hypervisor, the overhead of hardware isolation is set by the number of host interactions, not by context creation: each hypercall costs a VM exit plus two ring transitions, so the design rule is to expose few, high-level hypercalls rather than emulated devices.
  default belief denied / prior refuted: Denies the belief that once creation is cheap the isolation problem is solved; the residual cost moves to the boundary. Also rebuts the appendix headline C7 ('less than 20% drop', p661 l62-66): that holds only with snapshotting; without it the appendix itself expects ~2× (E7 @ p662 l34-35).
  atoms:
    count(virtine-http) = 7 hypercalls/request ⊢ S6.3 @ p653 l46-50
    throughput(vs(virtine+snap-http, native-http)) = -12% | machine=tinker ⊢ F13 @ p653 l56-58
    throughput(vs(virtine-http, native-http)) ≈ -50% ("2× drop") ⊢ E7 @ p662 l34-35
    latency(vs(virtine-http, native-http)) ≈ +100% ("a little more than 2×") ⊢ E7 @ p662 l34-35
    latency(virtine) = 5µs | measure=boundary-cross, mechanism=syscall+VMRUN ⊢ T2 @ p652 l10
    latency(Hodor) = 0.1µs | measure=boundary-cross, mechanism=VMFUNC-no-exit ⊢ T2 @ p652 l9
    latency(SeCage) = 0.5µs | measure=boundary-cross, mechanism=VMFUNC-no-exit ⊢ T2 @ p652 l8
    latency(echo-server) < 300µs | workload=HTTP echo, optimizations=none ⊢ F4 @ p649 l34-38
  warrant: Mechanism is stated: 'The exits generated by these hypercalls are doubly expensive due to the ring transitions necessitated by KVM' (p653 l54-55) and 'Most of the performance drop is caused by hypercall interactions' (E7 @ p662 l37-38). Design insight (3): host interactions 'must be limited to keep costs low' (p649 l52-54); hypercalls are 'high-level hypervisor services with as few exits as possible' (p649 l38-41). The 50× gap between virtines (5µs) and Hodor (0.1µs) in T2 is attributed to the user-space KVM_RUN path (p652 l43-45).
  rebuttal: Costs 'would be reduced in a more realistic HTTP server, as more work unrelated to I/O would be involved' (p653 l59, l22-24); a Type-I VMM 'can mitigate some software latencies' (S7.2 @ p656 l42-44). The 12% figure is a harmonic mean over a single-file localhost workload on one machine.
  instances:
    - This paper: F13 (E7), T2, F4.
    - Enclosures [27] report the same effect for connection sandboxing (p653 l23-24).
    - Solo5/ukvm [12][75] use hypercall-based I/O 'in a similar way to virtines' (p653 l22-24; p657 l56-60).
  evidence_strength: Strong on direction and mechanism; the per-hypercall cost is not isolated experimentally (no hypercall-count sweep), and the 2× no-snapshot figure comes only from the appendix expectation.
  new_registry_entries: Hodor, SeCage (see I3)

eurosys2022-isolating-at-the-hardware-limit-with-virtines:I7   scope=law   generator=G3(seems-expensive-is-cheap)+G2(cause)   stated_by_paper=implied   cea=3
  claim: When an isolated context can retain initialized runtime state across invocations, the isolated path can be faster end-to-end than the native path that must initialize and tear down that state on every call; the gain equals the init+teardown cost minus the fixed isolation cost, and comes from executing less code, not faster code.
  default belief denied / prior refuted: Denies the belief that isolation always costs latency relative to native. The paper never says 'faster than native', but its numbers do: 137µs isolated vs 419µs native.
  atoms:
    latency(native-js) = 419µs | workload=Duktape base64, machine=tinker ⊢ F14 @ p654 l16
    latency(vs(virtine-js, native-js)) = +125µs ⊢ F14 @ p654 l49-50
    latency(virtine+snap-js-NT) = 137µs ⊢ F14 @ p654 l36-38
    slowdown(vs(virtine+snap-js-NT, native-js)) = 0.33× (derived: 137/419) ⊢ F14 @ p654 l16, l37
    overhead(vs(virtine+snap-js, virtine-js)) ≈ -50% ⊢ F14 @ p654 l21-25
    count(virtine-js) = 3 hypercalls ⊢ S6.5 @ p654 l35-36
  warrant: The authors give the cause: retaining the Duktape context is 'something that cannot be done when executing in the client environment' (p654 l29-31) and 'the virtine is not executing code any faster than native, but ... executing less code' (p654 l33-36); 137µs 'effectively constitutes the parsing and execution of the JavaScript code' (p654 l37-38).
  rebuttal: Requires that retained state be safe to share across invocations; a snapshot's private state 'is exposed to all future virtines that are created using that reset state' (S5.2 @ p650 l47-52). Requires a runtime whose init is heavy relative to the work (Duktape, no JIT); production engines (V8) differ and are untested (S7.2 @ p655 l47-53). The native baseline is chosen to tear down the engine each call; a native design that pooled engines would remove the gap.
  instances:
    - This paper: F14 (E8).
    - SEUSS [21] applies 'similar optimizations' with V8 and 'avoids even more initialization overhead' (p654 l39-41).
    - Cloudflare V8 isolates [23] reuse runtime state to cut cold start (p657 l73-74).
  evidence_strength: Moderate: single workload, single machine, and the comparison hinges on an unpooled native baseline; the 0.33× ratio is the reader's arithmetic from stated numbers.
  new_registry_entries: Cloudflare-isolates (prior-work, [23]); evidence S5.2 already present; S6.5 present

eurosys2022-isolating-at-the-hardware-limit-with-virtines:I8   scope=law   generator=G7(scene: VT-x/SVM -> SGX)+G2(cause)   stated_by_paper=yes   cea=2
  claim: Hardware isolation mechanisms share a create-once/enter-many cost structure: allocating the hardware-managed context (VMCS/VMCB, enclave) is expensive because the kernel must allocate and validate it, while entering an existing one is cheap; therefore pooling and recycling contexts, not a faster mechanism, is what brings per-invocation isolation to the hardware floor.
  default belief denied / prior refuted: Denies the belief that the Figure 8 result is a KVM artefact; the same shape appears on Intel SGX (enclave create ≫ ECALL) and on a different vendor/OS (Hyper-V).
  atoms:
    latency(vs(Wasp+C, vmrun)) ≤ +4% ⊢ F8 @ p650 l60-62
    latency(vs(Wasp, Wasp+C)) > 0 | cause=KVM_CREATE_VM host allocation of VMCS/VMCB ⊢ F8 @ p650 l38-47
    latency(vs(SGX Create, ECALL)) > 0 ("similar behavior") | machine=Dell XPS 9500 ⊢ F8 @ p650 l63-68  [vague]
    latency(Wasp | host=Hyper-V) ≈ same-as(KVM) ("similar") ⊢ S4.1 @ p647 l41-45  [vague]
  warrant: The paper names the cause of the create/enter gap ('the host kernel's internal allocation of the VM state (VMCS on Intel/VMCB on AMD)', p650 l40-43) and shows that recycling removes it (within 4% of vmrun). It then reports the same behaviour on SGX and Hyper-V, two independent mechanisms/hosts.
  rebuttal: SGX and Hyper-V numbers are not given in the text (only in the bottom half of F8 and as 'similar'); the artifact does not reproduce the SGX panel (hardware list omits SGX, A.2.2 @ p661 l25-29). Recycling adds a clean step whose cost is hidden in Wasp+CA (p650 l56-60) and a state-leak risk (p650 l43-45).
  instances:
    - This paper: KVM/AMD (F8 top), SGX/Intel (F8 bottom), Hyper-V (text only).
    - SOCK [60] and SEUSS [21] pool/reuse containers or runtime state for the same reason (p655 l14-18).
  evidence_strength: Weak-moderate: one quantified instance (KVM); SGX and Hyper-V instances are qualitative in the text.

eurosys2022-isolating-at-the-hardware-limit-with-virtines:I9   scope=method   generator=G3(seems-necessary-is-unnecessary)+G5(kairos)   stated_by_paper=yes   cea=2
  claim: Serverless cold-start latency is an artefact of using the container (a process-granularity abstraction) for function-granularity isolation; a hardware-virtualized context purpose-built for one function starts faster than a process on the same host, so the container is unnecessary for isolation and is the wrong unit for it.
  default belief denied / prior refuted: Denies the default belief that containers are the natural isolation unit for serverless functions (Amazon Lambda 'constructs a container to achieve the desired level of isolation [73]', p655 l35-38). Kairos: serverless made function-granularity isolation 'particularly salient today' (S1 @ p644 l63-69).
  atoms:
    latency(vs(vmrun, Linux process)) < 0 ("far outstrip any start-up performance that processes (and by proxy, containers) will achieve") ⊢ F2 @ p647 l23-28  [vague]
    latency(vs(Wasp+C, Linux pthread)) < 0 ("much lower") ⊢ F8 @ p650 l52-54  [vague]
    latency(Vespid) < latency(OpenWhisk) | load=bursty, engine=Duktape vs V8 ("low-latency responses") ⊢ F15 @ p655 l8-11  [vague]
    latency(SOCK|SEUSS|Faasm|Catalyzer) < 20ms | measure=cold-start ⊢ S7.1 @ p655 l14-18
  warrant: Cold-start challenges 'stem from contorting the container abstraction to fit an unintended usage model' (p644 l67-69); Figures 2 and 8 order creation costs vmrun < Wasp+C < pthread < process; Figure 15 shows a virtine-based platform beating vanilla OpenWhisk under burst.
  rebuttal: Vespid 'is a prototype that lacks many features offered by OpenWhisk, including the high-performance V8 engine', and OpenWhisk lacks reuse/snapshot optimizations that SOCK/SEUSS/Faasm/Catalyzer have (p655 l12-18); Figure 15 therefore compares an optimized prototype to an unoptimized baseline. No process/container creation number is stated in the text.
  instances:
    - This paper: F2, F8, F15.
    - Firecracker [13] already replaces containers with µVMs for Lambda isolation (p647 l45-47; p657 l53-56).
  evidence_strength: Weak: all atoms are qualitative orderings; Figure 15 is unreproduced by the artifact.
  new_registry_entries: evidence S7.1 (§7.1 Implications, p654-655)

eurosys2022-isolating-at-the-hardware-limit-with-virtines:I10   scope=method   generator=G6(enthymeme)+G1(policy)   stated_by_paper=implied   cea=3
  claim: Whether a hardware-isolation slowdown is 'acceptable' is a property of where the isolation boundary is cut in the call graph, not of the mechanism: the unstated premise behind calling 17× (AES block) and 1.3× (JS function) acceptable is that the practitioner will move the cut outward until each isolated invocation carries ≥100µs of work and few host interactions.
  default belief denied / prior refuted: Surfaces the enthymeme behind the abstract's 'acceptable slowdowns' (p644 l48) and the appendix's 'acceptable (< 1.5×)' (C8 @ p661 l70-72): acceptability presupposes re-cutting, which the paper states only as an expectation.
  atoms:
    slowdown(vs(virtine+snap-openssl, native-openssl)) = 17× | block-size=16KB, tool=openssl speed -evp aes-128-cbc ⊢ S6.4 @ p654 l6-8
    time-to-port(OpenSSL) ≈ 1 hour | developer=experienced ⊢ S6.4 @ p653 l45-46
    slowdown(vs(virtine-js, native-js)) = 1.30× (derived: (419+125)/419) ⊢ F14 @ p654 l16, l49-50
    amortization-work(virtine+snap-fib) ≈ 100µs ⊢ F11 @ p652 l33-34
    count(virtine-http) = 7 hypercalls/request ⊢ S6.3 @ p653 l46-50
  warrant: The paper concedes the AES cut 'would not be a good candidate for running in virtine context from a performance perspective' (p653 l35-37) and that 'in a realistic scenario, the developer would likely include more functionality in virtine context, amortizing those overheads' (p654 l4-5); the cut is currently 'made by the programmer' (S2 @ p645 l49-51). Together with I3 and I6 this yields the policy: choose the cut so that work ≥ ~100µs and hypercalls are few.
  rebuttal: Moving the cut outward enlarges the trusted-code surface inside the virtine and the image (raising snapshot cost, I4); the C extension cannot cross compilation units (S7.2 @ p655 l65-71), which limits where the cut can be placed today.
  instances:
    - This paper: S6.4 (17×), S6.5 (1.3×), F11 (100µs), F13 (7 hypercalls, 12%).
    - Enclosures [27] and SeCage [51] make the same cut-placement decision at package/secret granularity (S8 @ p656 l44-63).
  evidence_strength: Moderate: numbers are the paper's; the policy is the reader's synthesis of three separate results and the authors' stated expectation.

eurosys2022-isolating-at-the-hardware-limit-with-virtines:I11   scope=method   generator=G7(agency: Type-II -> Type-I VMM)+G2(cause)   stated_by_paper=yes   cea=2
  claim: The ~5µs floor on a hardware-isolated function call is a cost of hosting the hypervisor in user space (ioctl + ring transitions per exit), not of the VMRUN instruction; published in-kernel or exit-free crossings (0.1-0.5µs) bound what a Type-I virtine hypervisor could reach, roughly a 10× reduction.
  default belief denied / prior refuted: Denies reading Table 2 as 'virtines are 10-50× slower than VMFUNC-based isolation'; the gap is attributable to measurement scope and hosting, which the paper states.
  atoms:
    latency(virtine) = 5µs | measure=boundary-cross ⊢ T2 @ p652 l10
    latency(Hodor) = 0.1µs | measure=boundary-cross ⊢ T2 @ p652 l9
    latency(SeCage) = 0.5µs | measure=boundary-cross ⊢ T2 @ p652 l8
    latency(Enclosures) = 0.9µs | measure=boundary-cross ⊢ T2 @ p652 l7
    latency(LwC) = 2.01µs | measure=boundary-cross ⊢ T2 @ p652 l6
    latency(Wedge) ≈ 60µs | measure=boundary-cross ⊢ T2 @ p652 l5
    latency(vs(Wasp+C, vmrun)) ≤ +4% ⊢ F8 @ p650 l60-62
  warrant: 'SeCage and Hodor measure only the latency of the VMFUNC instruction without a VMEXIT event. Virtine latency is measured from userspace on the host, surrounding the KVM_RUN ioctl, thus incurring system call and ring-switch overheads' (p652 l41-45); 'Some of these costs are unavoidable because they maintain userspace control over the VM. However, a Type-I VMM like Palacios or Xen can mitigate some software latencies' (S7.2 @ p656 l38-44). Wasp+C is already within 4% of vmrun, so the remaining cost is in the ioctl path.
  rebuttal: Table 2 mixes systems with different isolation guarantees ('the types of isolation these systems provide is slightly different', p652 l37-38) and quotes published numbers on other hardware; the Type-I projection is untested. Giving up user-space control loses the embeddable-library deployment model that motivates Wasp (S5.1 @ p649 l7-11).
  instances:
    - This paper: T2, F8, S7.2.
    - Hodor [32] and SeCage [51] (VMFUNC, no exit) as the exit-free instances of the same crossing.
  evidence_strength: Weak-moderate: T2 numbers for other systems are quoted, not measured; the attribution is the authors' explanation, not an ablation.
  new_registry_entries: Hodor, SeCage, Enclosures, LwC, Wedge (see I3); evidence S5.1 (§5.1 Wasp, p649)

## Vague atoms (flagged [vague] above)
- I1: latency(vs(Wasp+C, Linux pthread)) < 0 ("much lower") ⊢ F8 @ p650 l52-54  [vague]
- I1: latency(vs(vmrun, Linux process)) < 0 ("far outstrip") ⊢ F2 @ p647 l23-28  [vague]
- I2: latency(vs(32-bit mode, 64-bit mode)) ≈ 0 ("essentially the same") | workload=fib(20) ⊢ F3 @ p648 l22-24  [vague]
- I5: throughput(vs(virtine+snap-http, virtine-http)) < 0 | memory-bandwidth=limited ⊢ E7 @ p662 l36-38  [vague]
- I8: latency(vs(SGX Create, ECALL)) > 0 ("similar behavior") | machine=Dell XPS 9500 ⊢ F8 @ p650 l63-68  [vague]
- I8: latency(Wasp | host=Hyper-V) ≈ same-as(KVM) ("similar") ⊢ S4.1 @ p647 l41-45  [vague]
- I9: latency(vs(vmrun, Linux process)) < 0 ("far outstrip any start-up performance that processes (and by proxy, containers) will achieve") ⊢ F2 @ p647 l23-28  [vague]
- I9: latency(vs(Wasp+C, Linux pthread)) < 0 ("much lower") ⊢ F8 @ p650 l52-54  [vague]
- I9: latency(Vespid) < latency(OpenWhisk) | load=bursty, engine=Duktape vs V8 ("low-latency responses") ⊢ F15 @ p655 l8-11  [vague]

## Registry additions needed (cea/dsl/virtines/registry.json)
treatments: Faasm [70]; SEUSS [21]; Catalyzer [26]; SOCK [60]; Unikraft [42]; OSv [40]; MirageOS/Solo5-HVT [54][12]; Firecracker [13]; Cloudflare-isolates [23]; Linux-VM-boot (stock Linux VM under QEMU/KVM); Hodor [32], SeCage [51], Enclosures [27], LwC [48], Wedge [20] (Table 2 published baselines).
measures: fraction [%] (share of a total attributed to a component); latency gains a condition key measure=boundary-cross for Table 2 rows.
evidence: S2 (§2, p645), S5.1 (§5.1, p649), S7.1 (§7.1, p654-655), S7.2 (§7.2, p655-656), S8 (§8, p656-657).

## Discarded (trite claims from cea/virtines.json [bob] and claim-maps [claim1])
- bob:C1 / claim1:C1 — few tens of thousands of cycles — bare measurement; kept as I2 atom
- bob:C2 / claim1:C2 — 16-bit saves 10K cycles — absorbed into I2 with rebuttal
- bob:C3 / claim1:C3 — sub-ms HTTP echo (<300µs) — bare measurement; absorbed into I6
- bob:C4 / claim1:C4 — within 4% of vmrun — bare measurement; absorbed into I1/I8
- bob:C5 / claim1:C5 — amortize with ~100µs; 10× point — restated as law I3; 10× unsupported
- bob:C6 / claim1:C6 — 16MB = 2.3ms; 2MB knee — bare measurement; mechanism kept I4
- bob:C7 / claim1:C7 — 12% / <20% throughput drop — bare measurement; contradiction kept I6
- bob:C8 — OpenSSL one hour, 17× — design announcement; premise kept I10
- bob:C9 / claim1:C8 — JS 125µs longer; 137µs — bare measurement; reversal kept I7
- bob:C10 — we built Wasp on Linux/Windows — design announcement, no relation

## Counts
scope: law=5, method=6
generator (a claim may count under several): G1=2, G2=8, G3=4, G4=1, G5=1, G6=1, G7=2, G8=5
stated_by_paper: implied=3, yes=8
