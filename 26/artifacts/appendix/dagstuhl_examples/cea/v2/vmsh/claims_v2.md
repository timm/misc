# eurosys2022-vmsh — interesting claims (v2, RUBRIC_INTERESTING v0.1 under DISCIPLINE v0.1)

Source: third reader ("anjo") over the paper body + appendix. Loci are `⊢ <locus> @ p<printed page> l<line>` from `pdftotext -layout -f N -l N` (page N = printed 677+N); two-column pages share line numbers across columns, the quote disambiguates. Registry: cea/dsl/vmsh/registry.json; additions listed at the end.

Summary: 16 claims. scope: law 4 (I2, I5, I12, I13), method 11 (I1, I4, I6, I7, I8, I9, I10, I11, I14, I15, I16), product 1 (I3).

---

eurosys2022-vmsh:I1   scope=method   generator=G3(seems-necessary-is-unnecessary)   stated_by_paper=yes   cea=2
  claim: Run-time attachment of tools to a running VM needs neither a cooperative in-guest agent nor a hypervisor-specific API; access to the hypervisor process's KVM file descriptors (via debugger-style syscall injection) is sufficient to side-load kernel code and VirtIO devices into any KVM guest that uses the MMIO transport.
  default belief denied / prior refuted: "Side-loading code into the guest VM would traditionally require a cooperative guest agent running inside the VM or hypervisor-specific APIs." (S3.3 @ p682 l44-46); the cloud-agent ecosystem [8,40,41,82] and the debugger/hot-plug route via QEMU (p682 l48-50).
  atoms:
    support(VMSH) = yes | hypervisor∈{QEMU,kvmtool,Firecracker,crosvm}, guest-agent=none, hypervisor-api=none ⊢ T1 @ p686 l4
    count(VMSH) = 4 of 5 hypervisors ⊢ S6.2 @ p686 l58
    support(VMSH) = yes | guest-kernel∈{v5.10,v5.4,v4.19,v4.14,v4.9,v4.4}, hypervisor=QEMU ⊢ T1 @ p686 l6
    support(VMSH) = no | hypervisor=Cloud Hypervisor, transport=PCIe-MSI-X ⊢ S6.2 @ p686 l59-61
    support(VMSH) = yes | hypervisor=Firecracker, seccomp=disabled ⊢ S6.2 @ p687 l8-10
  warrant: Four hypervisors with no shared management API (Firecracker and kvmtool expose none, p682 l50-51) all accept the same attach path, so the path cannot depend on hypervisor-specific APIs; the guest side is a side-loaded library, not an agent (p683 l36-37 "injecting system calls into the hypervisor process").
  rebuttal: Fails when the hypervisor does not use MMIO as VirtIO transport (Cloud Hypervisor, PCIe MSI-X) or sandboxes its own syscalls (Firecracker seccomp must be disabled — a form of cooperation), or when the guest is memory-encrypted/attested (AMD SEV, p683 l10-12). Linux/x86_64/KVM only (p686 l40-49).
  instances: this paper (QEMU, kvmtool, Firecracker, crosvm); prior kernel-module injection systems [88,103,124] show the guest-side half is old, the hypervisor-agnostic host side is new (p690 l9 "akin to VMSH's sideloader").
  evidence_strength: moderate — pass/fail attach tests (E2/E3), no versions of the hypervisors in the paper; 3 of 6 Table-1 kernels have no shipped test (bob C4).

eurosys2022-vmsh:I2   scope=law   generator=G2(cause)+G8   stated_by_paper=yes   cea=3
  claim: Interposing on a guest's VM exits from outside the hypervisor with a debugger (ptrace on KVM_RUN) charges every exit, not only the ones addressed to the interposer, so the guest's own devices slow down in proportion to their exit rate: small-block IO (IOPS) suffers several times more than large-block IO (bandwidth); an in-kernel filter that forwards only the interposer's MMIO range removes the charge.
  default belief denied / prior refuted: none stated; the paper names the cause (p688 l69-70, l42-46 right col.) and the rebuttal (ioregionfd).
  atoms:
    slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 1.5× | mode=wrap_syscall, metric=throughput, op=read, workload=fio, bs=256KiB ⊢ F6 @ p688 l68-69
    slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 6× | mode=wrap_syscall, metric=iops, workload=fio, bs=4KiB ⊢ F6 @ p688 l69
    slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 1× | mode=ioregionfd, metric∈{throughput,iops} ⊢ F6 @ p688 l63-66
    iops(vs(native, qemu-blk)) ≥ 2× | workload=fio, bs=4KiB, io=direct ⊢ F6 @ p688 l63-65 (right col.)
    throughput(vs(native, qemu-blk)) ≈ 1× | workload=fio, bs=256KiB, io=direct ⊢ F6 @ p688 l62-63 (right col.)
  warrant: Same device, same workload, only the trap mechanism differs: 6× (IOPS) vs 1.5× (bandwidth) under wrap_syscall collapses to 1× under ioregionfd; paper's stated cause "overhead added to every system call performed by QEMU [...] For every VMEXIT triggered by an MMIO access, VMSH has to check if it is related to a vmsh-blk device" (p688 l69-70, l42-45). The native-vs-virtualised pair shows the same shape one layer down: per-operation interposition (hypervisor exits) costs IOPS ≥2× while bandwidth is preserved.
  rebuttal: Holds for exit-heavy IO; a CPU-bound or page-cache-resident guest workload that rarely exits would show little wrap_syscall penalty (not measured). The in-kernel filter is an out-of-tree patch (p686 l4-5).
  instances: VMSH wrap_syscall vs ioregionfd on qemu-blk (this paper, F6 † rows); KVM/QEMU vs native on the same fio (this paper, F6, second product); general virtio rationale the paper cites — "Emulating physical hardware is slow and causes significant overheads" [99,118] (p679 l46-48 right col.).
  evidence_strength: moderate — two products, one machine, one workload family (fio libaio), no repetition count, error bars only.

eurosys2022-vmsh:I3   scope=product   generator=G3(seems-general-is-local)+G8   stated_by_paper=implied   cea=3
  claim: VMSH's headline "no overhead for the applications running in the VM" is local to the ioregionfd build, which needs an out-of-tree kernel patch the appendix calls optional; on a stock kernel (wrap_syscall) the guest's own block device loses 1.5× read bandwidth and 6× IOPS while VMSH is attached.
  default belief denied / prior refuted: the paper's own unconditional statements — Abs @ p678 l26-27 "(i) VMSH adds no overhead for the applications running in the VM"; S1 @ p679 l52-54 "find no slowdown of the guest while VMSH is attached"; A.4.1 @ p695 l53-55 (right col.) "The VM and devices not connected to VMSH experience no slowdown".
  atoms:
    overhead(vs(qemu-blk+VMSH, qemu-blk)) = "no overhead" | mode=unstated ⊢ Abs @ p678 l26-27   [vague]
    slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 1× | mode=ioregionfd ⊢ F6 @ p688 l63-66
    slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 1.5× | mode=wrap_syscall, metric=throughput, op=read ⊢ F6 @ p688 l68-69
    slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 6× | mode=wrap_syscall, metric=iops ⊢ F6 @ p688 l69
    support(ioregionfd) = "under review for inclusion into the Linux kernel" ⊢ S5 @ p686 l4-5   [vague]
    support(ioregionfd) = "optionally" ⊢ A.2.3 @ p695 l55-56   [vague]
  warrant: The only zero-overhead row in F6 is the ioregionfd row; the paper itself says "The overheads of the ptrace implementation violate the goal of non-invasiveness" (p688 l47-48 right col.). Policy consequence (G1): attach to production guests only with ioregionfd; wrap_syscall is a development mode.
  rebuttal: If ioregionfd is merged upstream the locality disappears; if the guest workload is not IO-exit-bound the wrap_syscall penalty may be small (unmeasured).
  instances: this paper only (product claim).
  evidence_strength: moderate — the disaggregated numbers are in the paper; the headline omits the condition (claim-map M-1).

eurosys2022-vmsh:I4   scope=method   generator=G2(cause)   stated_by_paper=yes   cea=3
  claim: When a VirtIO device is served from a process other than the hypervisor, its per-request cost is context switches between the guest driver, the hypervisor process and the device process, not data copying: with copy time held equal the device does about twice the context switches and runs at about half the speed of the in-hypervisor device, and moving the copy into the host kernel (process_vm_readv/writev) recovers a factor of two.
  default belief denied / prior refuted: implicit expectation that the extra copy across a process boundary is the cost (paper: "the time spent copying data [...] is identical for qemu-blk and vmsh-blk, thus leaving the number of context switches as the main reason" p689 l33-36).
  atoms:
    count(vs(vmsh-blk, qemu-blk)) = 2× | metric=context-switches, workload=fio, io=direct ⊢ S6.3C @ p689 l36-38
    time(vs(vmsh-blk, qemu-blk)) = same-as(qemu-blk) | phase=guest-to-host-page-cache-copy ⊢ S6.3C @ p689 l33-34   [vague]
    slowdown(vs(vmsh-blk, qemu-blk)) = 2× | metric∈{throughput,iops}, mode∈{wrap_syscall,ioregionfd}, io=direct ⊢ F6 @ p688 l68-70 (right col.)
    speedup(vmsh-blk) = 2× | change=in-kernel-copy(process_vm_readv/writev), workload=Phoronix Test Suite ⊢ S5 @ p685 l44-48 (right col.)
    overhead(vs(vmsh-blk, qemu-blk)) = 14% | metric=iops ⊢ S6.3C @ p689 l51   [conflicts with the 2× atom above; paper-internal]
  warrant: Two direct measurements (copy time equal; context-switch count 2×) plus the 2× performance gap; the implementation change that removed one user-space copy doubled Phoronix performance, which is what a per-request-boundary-cost model predicts.
  rebuttal: The paper gives two magnitudes for the same gap ("halved" p688 l68-70 vs 7% read / 14% IOPS p689 l48-51) without saying which implementation each refers to; the context-switch count is reported once, without method. Fails for page-cache-resident workloads where no request crosses the boundary (I5).
  instances: this paper (vmsh-blk vs qemu-blk); vhost-user devices [78,108,128] are the same architecture with hypervisor cooperation, not measured here.
  evidence_strength: moderate — mechanism backed by a direct count, magnitudes inconsistent in the text.

eurosys2022-vmsh:I5   scope=law   generator=G2(antecedent)+G8   stated_by_paper=implied   cea=3
  claim: If a block-level interposer adds a fixed per-request cost, then a workload's slowdown falls with the fraction of its IO served from the guest page cache: direct-IO workloads see the full cost (up to 3.7×), metadata- and read-heavy cached workloads see little or none; and a cache on the path with zero reuse (sequential, never re-read) only adds cost.
  default belief denied / prior refuted: none stated; the paper states the mechanism per benchmark (p687 l50-59, l62-66) but not the law.
  atoms:
    slowdown(vs(vmsh-blk, qemu-blk)) = 3.7× | workload=fio-2MB, io=direct ⊢ F5 @ p687 l48-50 (right col.)
    slowdown(vs(vmsh-blk, qemu-blk)) = 1.5× ±0.6 | workload=Phoronix Test Suite, statistic=mean ⊢ F5 @ p687 l47-48 (right col.)
    slowdown(vs(vmsh-blk, qemu-blk)) = "less or no overhead" | workload∈{Compile Bench,PostMark,FS-Mark,DBENCH,Sqlite}, io=page-cache ⊢ F5 @ p687 l53-59 (right col.)   [vague]
    page-cache-hit-rate(IOR) = 20% ⊢ S6.3A @ p687 l62-64 (right col.)
    slowdown(vs(vmsh-blk, qemu-blk)) decreasing-in page-cache-hit-rate | workload=IOR ⊢ S6.3A @ p687 l64-66 (right col.)
    throughput(vs(qemu-9p, qemu-blk)) < 1× | op=read, io=file, workload=fio-sequential-no-reuse ⊢ F6 @ p689 l39-43   [vague: "significantly drops"]
  warrant: Within one suite the only direct-IO benchmark is the worst case and the cached ones the best; IOR with a stated 20% hit rate sits between; the 9p file-IO case shows the contrary condition (cache present, reuse absent) as a pure loss. Same relation across two products (vmsh-blk, qemu-9p).
  rebuttal: The ±0.6 is undefined and no per-benchmark hit rates except IOR are given; Sqlite is called "unexpectedly" not write-heavy, i.e. the classification is post hoc.
  instances: vmsh-blk over Phoronix (this paper, F5); qemu-9p file IO under fio (this paper, F6 ‡ rows); the 9p stacked-cache explanation (p689 l44-47).
  evidence_strength: moderate — consistent direction across benchmarks; hit rates mostly unmeasured.

eurosys2022-vmsh:I6   scope=method   generator=G3(seems-expensive-is-cheap)   stated_by_paper=yes   cea=2
  claim: Side-loading against Linux's unstable internal kernel API is cheap to keep portable if the loaded code touches a minimal function set: with about a dozen kernel functions, five years of LTS kernels cost one person-week, only 2 of 10 functions and 2 of 4 structures need version variants, and the two symbol-layout changes are absorbed by trying all layouts with consistency checks.
  default belief denied / prior refuted: "there is no stable internal kernel API or ABI" hence "it is not trivial to build a side-loadable library that would work for all kernel versions" (S3.3 @ p682 l68-71; S6.2 @ p687 l21-25).
  atoms:
    time-to-port(VMSH) = 1 person-week | kernels=v4.4..v5.10, span=5 years ⊢ S6.2 @ p687 l55-56
    count(VMSH) = 12 kernel functions | split=2 driver-registration + 4 file-IO + 5 process/threads ⊢ S5 @ p686 l19-21
    count(VMSH) = 2 of 10 kernel functions needing variants | functions={kernel_read,kernel_write} ⊢ S6.2 @ p687 l49-51
    count(VMSH) = 2 of 4 kernel structures conditioned on version ⊢ S6.2 @ p687 l53-55
    count(VMSH) = 2 symbol-layout changes | span=5 years ⊢ S6.2 @ p687 l44-46
    support(VMSH) = yes | guest-kernel∈{v5.10,v5.4,v4.19,v4.14,v4.9,v4.4} ⊢ T1 @ p686 l6
  warrant: Churn is bounded by the API surface; the paper's counts show a small surface and a small churn, and the effort number is the cost of covering that churn.
  rebuttal: The function count is stated as 12 (p686 l19) and 10 (p687 l49); structures are "more brittle"; forward compatibility is extrapolated ("we conclude that we can also support newer kernel versions [...] with a reasonable amount of effort", p687 l56-58) not measured; half the Table-1 kernels have no shipped test (bob C4).
  instances: this paper; kernel-module-injection introspection systems [88,103,124] are the prior class but the paper reports no effort numbers for them.
  evidence_strength: weak-to-moderate — a single effort figure, self-reported.

eurosys2022-vmsh:I7   scope=method   generator=G6(enthymeme)+G8   stated_by_paper=implied   cea=3
  claim: For an on-demand tooling overlay, acceptability of performance is two-tiered: the guest's own devices must show zero slowdown, while the overlay's device need only be "usable"; the paper's judgment that a 1.5× tool slowdown is acceptable rests on the unstated premise that attached-tool workloads are interactive/developer workloads insensitive to a ~2× IOPS loss — a premise in tension with its own statement that IOPS is the metric that matters most for attached devices.
  default belief denied / prior refuted: implicit premise surfaced, not a prior result. Stated design goal: "no degradation in performance of applications running in a guest [...] Performance of the attached tools and services is secondary, but they need to be usable" (S3.1 @ p681 l48-51); judgment: "acceptable overheads [...] should not impact developers' productivity significantly" (S6.3A @ p687 l67-74).
  atoms:
    slowdown(vs(vmsh-blk, qemu-blk)) = 1.5× ±0.6 | workload=Phoronix Test Suite ⊢ F5 @ p687 l47-48 (right col.)
    slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 1× | mode=ioregionfd ⊢ F6 @ p688 l63-66
    slowdown(vs(vmsh-blk, qemu-blk)) = 2× | metric=iops, io=direct ⊢ F6 @ p688 l68-70 (right col.)
    overhead(vs(vmsh-blk, qemu-blk)) = 14% | metric=iops ⊢ S6.3C @ p689 l51
    quality(vmsh-blk) = "acceptable" | judge=authors ⊢ S6.3A @ p687 l67-68   [vague]
    quality(iops) = "the most important metric for VMSH because attached devices would be more prone to small sized IOs" ⊢ S6.3C @ p689 l52-54   [vague]
  warrant: The acceptability judgment is licensed only if tier 1 holds (it does, under ioregionfd) and tier-2 users tolerate the measured loss; the paper asserts the tolerance without a user or task measurement.
  rebuttal: An attached tool that is IOPS-bound (security scanner walking many small files, use-case #3) pays the loss the paper itself calls most important; if the 2× figure (p688) rather than the 14% figure (p689) is the right one, "usable" is asserted on the weaker number.
  instances: this paper; the console tier uses the same two-tier logic with a perception threshold (I13).
  evidence_strength: moderate for the tier-1 atom, weak for the tolerance premise (no user/task data).

eurosys2022-vmsh:I8   scope=method   generator=G4   stated_by_paper=yes   cea=2
  claim: Password/rescue recovery for a locked-out VM does not require a pre-installed guest agent, a reboot into a recovery system, or a recovery VM with disk access; a rescue image containing chpasswd can be attached to the VM while it keeps running.
  default belief denied / prior refuted: rescue-via-reboot — "Existing implementations of such services require rebooting into a recovery system [26, 47]" (S2.3 @ p680 l12-15); "this usually requires a user-installed agent in the VM image, a reboot to access the file system directly, or booting a recovery virtual machine" (S6.5-2 @ p690 l23-26). Registry: rescue-via-reboot (DigitalOcean Recovery Console [26], Hetzner Rescue System [47]).
  atoms:
    support(VM rescue system) = yes | agent=none, reboot=no, vm-state=running, tool=chpasswd ⊢ S6.5-2 @ p690 l27-29
    support(rescue-via-reboot) = yes | reboot=required ⊢ S2.3 @ p680 l14-15   [prior, qualitative]
  warrant: E9 is a unit test that resets a guest password through VMSH (p696 l15-17); existence of one working agent-less, reboot-less path refutes "requires".
  rebuttal: Only for KVM/Linux/x86_64 guests the attach path supports (I1); the provider must run VMSH with elevated host privileges (p684 l48-52 right col.); the guest's own state is not measured during the rescue.
  instances: this paper (use-case #2); dual-VM inspection shells [36,88] reach guest state without reboot but through a separate VM, not the running guest's userspace (p690 l12-17 right col.).
  evidence_strength: weak-to-moderate — one pass/fail unit test, no numbers in the paper.

eurosys2022-vmsh:I9   scope=method   generator=G4+G3(seems-necessary-is-unnecessary)   stated_by_paper=yes   cea=3
  claim: Serving a VirtIO device from a process outside the hypervisor does not require hypervisor modification (the vhost-user premise): a trap on the hypervisor's KVM_RUN (ptrace) or an in-kernel MMIO forward (ioregionfd) plus cross-process memory access suffices to run a block device that passes the same conformance suite as the hypervisor's own device, at roughly half its direct-IO performance.
  default belief denied / prior refuted: vhost-user [78,108,128] — "While vhost still requires modifications on the hypervisor side, VMSH does not and operates non-cooperatively" (S7 @ p690 l49-50 right col.); "the devices have to run outside the hypervisor process, without its cooperation" (S3.3 @ p682 l29-30 right col.).
  atoms:
    support(vmsh-blk) = yes | hypervisor∈{QEMU,kvmtool,Firecracker,crosvm}, hypervisor-modified=no ⊢ T1 @ p686 l4
    correctness(vs(vmsh-blk, qemu-blk)) = same-as(qemu-blk) | workload=xfstests, group=quick, tests=619, failures=3 ⊢ S6.1 @ p686 l40-48 (right col.)
    slowdown(vs(vmsh-blk, qemu-blk)) = 2× | io=direct, metric∈{throughput,iops} ⊢ F6 @ p688 l68-70 (right col.)
    count(vs(vmsh-blk, qemu-blk)) = 2× | metric=context-switches ⊢ S6.3C @ p689 l36-38
  warrant: Four unmodified hypervisors, the standard xfstests conformance criterion ("failure [...] as vmsh-blk failing any test that succeeds on native or qemu-blk", p686 l35-36 right col.), and a measured cost; the cost (I4) is the price of non-cooperation.
  rebuttal: Non-cooperation is conditional: Firecracker's seccomp filter must be disabled (p687 l8-10), PCI-transport hypervisors are unsupported (p686 l59-61 right col.), and the zero-guest-overhead variant needs the ioregionfd kernel patch (I3).
  instances: this paper (vmsh-blk on 4 hypervisors); vhost-user/SPDK vhost [78,108,128] as the cooperative counterpart.
  evidence_strength: moderate — conformance criterion explicit; failing tests unnamed and retry policy undisclosed (bob C5).

eurosys2022-vmsh:I10   scope=method   generator=G2(division)+G7(agency)   stated_by_paper=yes   cea=3
  claim: The MMIO-trap mechanism decides the overhead the guest's own devices pay, but not the overhead the attached device pays: switching from ptrace to ioregionfd takes the guest's block device from 6× IOPS loss to none, while the attached device stays at about half the hypervisor device's speed under both — the two costs have different causes (exit interposition vs. cross-process request handling) and must be engineered separately.
  default belief denied / prior refuted: seems-coupled-is-independent: one might expect a faster trap path to speed up the device it serves; the paper reports "indifferent to the used implementation" (S6.3C @ p688 l68-70 right col.).
  atoms:
    slowdown(vs(vmsh-blk, qemu-blk)) = 2× | mode=wrap_syscall, io=direct ⊢ F6 @ p688 l68-70 (right col.)
    slowdown(vs(vmsh-blk, qemu-blk)) = 2× | mode=ioregionfd, io=direct ⊢ F6 @ p688 l68-70 (right col.)
    slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 6× | mode=wrap_syscall, metric=iops ⊢ F6 @ p688 l69
    slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 1× | mode=ioregionfd ⊢ F6 @ p688 l63-66
  warrant: A 2×2 of {device ∈ guest's, attached} × {mode ∈ wrap_syscall, ioregionfd} in F6: mode moves one row pair and not the other.
  rebuttal: If the attached device's cost were dominated by MMIO notifications rather than virtqueue data handling the independence would break; the paper does not vary notification frequency.
  instances: this paper only (mechanism-level, two modes × two devices).
  evidence_strength: moderate — one figure, directions clear, magnitudes textually inconsistent (I4).

eurosys2022-vmsh:I11   scope=method   generator=G5(kairos)+G2(antecedent)   stated_by_paper=implied   cea=1
  claim: The value of a below-hypervisor (KVM-level) attach mechanism rises as hypervisors shed management APIs: the microVM generation removed the debugger and hot-plug interfaces QEMU had, and orchestration layers hide the ones that remain, so run-time extension of a VM now has to go beneath the hypervisor to be portable.
  default belief denied / prior refuted: none; kairos claim (why now). Evidence: "QEMU provides a debugger interface [...] while also allowing one to attach disks at run time. Crosvm only has the former whereas Firecracker and kvmtool lack both. [...] obscured by orchestration frameworks, such as OpenStack or Containerd" (S3.3 @ p682 l48-54); "APIs for interacting with hypervisors are therefore sparse, heterogeneous and incomplete" (p682 l55-56).
  atoms:
    count(QEMU) = 2 management APIs | api∈{debugger-sideload, runtime-disk-attach} ⊢ S3.3 @ p682 l48-50
    count(crosvm) = 1 management API | api=debugger-sideload ⊢ S3.3 @ p682 l50
    count(Firecracker) = 0 management APIs ⊢ S3.3 @ p682 l51
    count(kvmtool) = 0 management APIs ⊢ S3.3 @ p682 l51
    support(VMSH) = yes | hypervisor∈{Firecracker,kvmtool} ⊢ T1 @ p686 l4
  warrant: The hypervisors with zero APIs are exactly the ones the KVM-level path still reaches; the if-then is that the fewer APIs, the fewer alternatives to going below the hypervisor.
  rebuttal: If microVMs adopt a common management API (the paper itself hopes for "new virtualisation standards", p680 l46-48) the antecedent stops holding; going below the hypervisor costs host privileges (eBPF, p684 l48-52 right col.).
  instances: this paper's API inventory (four products); no measurement.
  evidence_strength: weak — an inventory, not an experiment.

eurosys2022-vmsh:I12   scope=law   generator=G2(division)+G8   stated_by_paper=implied   cea=3
  claim: Trace-based pruning of an image removes mostly the distribution userland (package managers, coreutils, shells), so the gain is a property of how much the image depends on an OS userland, not of the application: images that ship a distro userland shrink by half or more, images that are a single static binary shrink by under 10%; and because VM images carry more such tooling than containers, container results are a lower bound for VMs.
  default belief denied / prior refuted: none stated; division of the reduction into "what was removed" is the paper's own observation (S6.4 @ p689 l50-56 right col.); the a fortiori is stated (p689 l57-62 right col.).
  atoms:
    size(vs(lightweight VM image, top-40 Docker images)) ∈ [-97%, -50%] ⊢ F8 @ p689 l49-50 (right col.)
    size(vs(lightweight VM image, top-40 Docker images)) = -60% | statistic=mean ⊢ F8 @ p689 l50 (right col.)
    count(top-40 Docker images) = 3 of 40 | size-reduction<10%, app=single-static-Go-binary ⊢ S6.4 @ p689 l53-56 (right col.)
    count(top-40 Docker images) = "a number of tools [...] package managers, coreutils and shells" | role=removed ⊢ S6.4 @ p689 l50-53 (right col.)   [vague]
    size(vs(lightweight VM image, VM image)) ≤ size(vs(lightweight VM image, container image)) | reason="VM images package a higher number of tools" ⊢ S6.4 @ p689 l57-62 (right col.)   [vague, a fortiori]
  warrant: The 37 distro-based images and the 3 static-binary images differ in the one variable (userland dependence) and split cleanly on the outcome; the removed-file inventory names the mechanism.
  rebuttal: Paper-internal conflict: "between 50% and 97%" vs "3 of the 40 [...] less than 10%" (claim-map M-4) — the range must exclude the three; correctness after pruning is checked only by "the application still works" (port probes, bob C2), so untraced code paths may break; the dataset is the live Docker Hub top-40 (claim-map M-5).
  instances: 37 vs 3 images across independent vendors on Docker Hub (this paper, F8); a fortiori for VM images asserted, not measured; lightweight-VM literature the paper cites as motivation [14,97,120,123].
  evidence_strength: moderate — 40 real images with pinned digests in the artifact; the static-binary split is the paper's explanation, not a controlled test.

eurosys2022-vmsh:I13   scope=law   generator=G8+G1(quality)   stated_by_paper=yes   cea=4
  claim: For an interactive console the acceptability bound is human perception, not the transport: once the echo round-trip is an order of magnitude below the visual-comprehension threshold (~13 ms per Potter et al. [91]), a console served through a side-loaded VirtIO device is indistinguishable in use from SSH, so console throughput is irrelevant to interactive usability.
  default belief denied / prior refuted: none; the paper states the quality judgment and its bound: "throughput is less relevant than latency" (S6.3D @ p689 l55-56); "an order of magnitude faster than the capabilities of the human eye [91], making it sufficient for real life use cases" (p689 l66-68).
  atoms:
    latency(vmsh-console) ≈ 0.9 ms | workload=echo-round-trip, samples=32 (artifact) ⊢ F7 @ p689 l64
    latency(vs(vmsh-console, ssh)) ≈ 1× | workload=echo-round-trip ⊢ F7 @ p689 l64-66
    latency(vs(vmsh-console, human-eye)) ≤ 0.1× ⊢ S6.3D @ p689 l66-68
    latency(human-eye) = 13 ms | source=[91] title "Detecting meaning in RSVP at 13 ms per picture" ⊢ Refs @ p693   [reader-supplied value]
  warrant: Two consoles with different transports (VirtIO console via VMSH; TCP/SSH) land at the same ~0.9 ms, both ≥10× under the perception bound; usability is bounded by perception, so the transport difference cannot be perceived.
  rebuttal: Bulk output (e.g. streaming a large log) is throughput-bound and was not measured; a loaded host or a wrap_syscall-mode guest with heavy exits could raise console latency (not measured); the perception figure is for image comprehension, not keystroke echo.
  instances: vmsh-console and ssh (this paper, F7); threshold from Potter et al. 2014 [91].
  evidence_strength: adequate for the narrow relation — one VM, 32 samples per the artifact, sd bars only.

eurosys2022-vmsh:I14   scope=method   generator=G2(cause)+G8   stated_by_paper=yes   cea=3
  claim: Sharing host files into a guest at block level through an external device beats file-protocol sharing (9p) by about 7× in IOPS but not in bandwidth, because a file protocol stacks two file systems and two page caches on every operation (per-op cost), whereas large sequential transfers amortise that stack.
  default belief denied / prior refuted: none stated; cause named: "qemu-9p has poor IOPS compared to qemu-blk (7.8× lower) because of the use of two stacked file systems. Every operation goes through the guest file system and page cache, as well as through the host's file system and page cache" (S6.3C @ p689 l43-47).
  atoms:
    slowdown(vs(qemu-9p, qemu-blk)) = 7.8× | metric=iops, io=file ⊢ F6 @ p689 l43-44
    speedup(vs(vmsh-blk, qemu-9p)) = 7× | metric=iops ⊢ F6 @ p689 l51-52
    overhead(vs(vmsh-blk, qemu-9p)) = 40% | metric=throughput, op=write ⊢ F6 @ p689 l49-50
    overhead(vs(vmsh-blk, qemu-9p)) = 2.3% | metric=throughput, op=read ⊢ F6 @ p689 l49-50
    count(qemu-9p) = 2 stacked file systems + page caches | per-operation ⊢ S6.3C @ p689 l44-47
  warrant: IOPS (4 KiB) maximises per-operation software overhead by construction (p688 l51-53); the stacked-cache path pays per operation, so the gap appears in IOPS and vanishes (or reverses, write bandwidth) in the 256 KiB case.
  rebuttal: On write bandwidth vmsh-blk is 40% behind 9p, so block-level sharing is not a dominant choice; the comparison is one fio configuration on one host; vmsh-blk's own 94% write-bandwidth overhead vs qemu-blk (p689 l48-49) is unexplained.
  instances: qemu-9p vs qemu-blk and vmsh-blk vs qemu-9p (this paper, F6 ‡ rows and vmsh-blk file-IO rows); two products (qemu-9p, vmsh-blk).
  evidence_strength: moderate — clear mechanism, single configuration, no repetition count.

eurosys2022-vmsh:I15   scope=method   generator=G3(seems-necessary-is-unnecessary)+G8   stated_by_paper=yes   cea=2
  claim: KASLR does not stop host-side code injection into a guest kernel: because the kernel is placed in a fixed number of slots within a known range, a host with access to the guest's page tables (through KVM) locates the kernel and its exported symbol tables by walking page-table entries; only memory encryption with attestation (AMD SEV) prevents such injection.
  default belief denied / prior refuted: KASLR as a barrier to locating the kernel ("Because of KASLR, mapping the kernel library into the correct location is challenging", S4.2 @ p683 l27-29 right col.); prior host-independent KASLR breaks needed side channels (Jang et al. [53], p683 l35).
  atoms:
    support(VMSH) = yes | guest-kernel∈{v5.10,v5.4,v4.19,v4.14,v4.9,v4.4}, kaslr=default ⊢ T1 @ p686 l6   [kaslr state not stated by the paper]
    count(KASLR) = "a fixed number of slots [...] in a fixed address range [53]" ⊢ S4.2 @ p683 l33-35 (right col.)   [vague]
    ∃ prevention(host-side injection) = {memory encryption + attestation (AMD SEV)} ⊢ S4.1 @ p683 l10-12 (right col.)
  warrant: Attach succeeds on six kernels without disabling KASLR being mentioned; the located-symbol mechanism (.ksymtab_strings, p683 l38-49 right col.) is the one the paper ships.
  rebuttal: Fails under SEV/attested guests; fails if the guest kernel is not Linux or lacks an exported symbol table (p686 l36-39: Linux only); the paper does not state KASLR was enabled in the tested guests.
  instances: this paper; Lares/kernel-module injection [88,103,124] as the prior class that assumed a cooperative or hypervisor-integrated loader.
  evidence_strength: weak — mechanism described, KASLR condition not explicitly verified in the evaluation.

eurosys2022-vmsh:I16   scope=method   generator=G6(enthymeme)+G1(quality)   stated_by_paper=yes   cea=1
  claim: Replacing a network-facing guest agent with an agent-less, host-side attach moves the attack surface from the guest's network (authentication, key management, remote-code-execution bugs) to two host-local channels (a backing file and a terminal); the paper's "does not increase the TCB" rests on the unstated premise that an attacker who already controls the guest kernel gains nothing from side-loaded kernel code, and on trusting the provider — which it names as an assumption rather than a result.
  default belief denied / prior refuted: adding functionality to the hypervisor side increases attack surface (paper concedes: "it increases the hypervisor's attack surface by adding more functionality to it", S4.5 @ p684 l20-22 right col.); network agents as the default (S7 @ p690 l44-50).
  atoms:
    tcb(vs(VMSH, guest-agent)) = "does not increase" | premise=no-guest-network-access ⊢ S4.5 @ p685 l29-32   [vague]
    count(VMSH) = 2 host channels | channels={block-backing-file, terminal} ⊢ S4.5 @ p684 l36-40 (right col.)
    privilege(attached service) = same-as(guest kernel) ⊢ S4.5 @ p684 l27-32 (right col.)   [vague]
    privilege(VMSH host process) > unprivileged | reason=eBPF, dropped-after-setup ⊢ S4.5 @ p684 l48-52 (right col.)   [vague]
  warrant: The two-channel inventory and the privilege-domain argument are the paper's; the claim is that the security judgment is a relocation of surface, not a reduction, and is conditional on the trust assumptions of §3.2 (p681 l40-52 right col.).
  rebuttal: If a colocated tenant can reach the VMSH process (host privilege before drop), or if the rust-vmm device code shared with Firecracker/crosvm has an exploitable bug (p684 l42-44 right col.), the host-local channel is worse than a network agent; no measurement or audit is reported.
  instances: this paper's argument; dual-VM inspection [36,88] as the alternative that keeps the tool out of the guest (p690 l12-17 right col.).
  evidence_strength: weak — argument only, no atoms beyond inventories.

---

## Registry additions needed (cea/dsl/vmsh/registry.json)

treatments:
- `vhost-user` kind=prior-work, aliases ["vhost"], defined_at p690 l48-50 (right col.), cites [78,108,128]; used by I4, I9.
- `rescue-via-reboot` kind=prior-work, aliases ["recovery system", "DigitalOcean Recovery Console [26]", "Hetzner Rescue System [47]"], defined_at p680 l12-15; used by I8.
- `AMD SEV` kind=prior-work, aliases ["memory encryption and attestation"], defined_at p683 l10-12, cites [1]; used by I1, I15.
- `dual-VM inspection` kind=prior-work, aliases ["Exterior [36]", "Lares [88]"], defined_at p690 l12-13 (right col.); used by I8, I16.
- `KASLR` kind=mechanism, defined_at p683 l14-15 (right col.); used by I15.
- `guest-agent` kind=baseline, aliases ["VM agents", "management agents [8,40,41,82]"], defined_at p679 l7-9; used by I1, I16.
- `human-eye`: add note "value 13 ms from [91] title (Potter et al. 2014), reader-supplied".

measures:
- `time` units [qualitative, s] — "time spent copying data" (p689 l33-34); used by I4.
- `page-cache-hit-rate` units [%] — IOR 20% (p687 l64); used by I5.
- `tcb` units [qualitative] — attack surface / trusted computing base; used by I16.
- `privilege` units [qualitative] — privilege domain of a component; used by I16.
- `quality` units [qualitative] — authors' acceptability judgments ("acceptable", "most important metric"); used by I7.
- `count`: add units "management APIs", "kernel functions", "kernel structures", "symbol-layout changes", "host channels", "context-switches (×)".

---

## Discarded (prior trite claims that failed the filter; five-word reasons)

From cea/vmsh.json (bob):
- bob:C1 "VMSH adds no overhead" — bare headline; condition absorbed I3.
- bob:C2 "de-bloating saves 60% on average" — bare measurement; mechanism absorbed I12.
- bob:C3 "enables providers to offer services" — design announcement; part absorbed I8.
- bob:C4 "4 hypervisors, all LTS kernels" — bare count; absorbed I1, I6.
- bob:C5 "619 xfstests, 3 fail, no regressions" — bare measurement; atom in I9.
- bob:C6 "1.5× ±0.6 slower than qemu-blk" — bare measurement; absorbed I5, I7.
- bob:C7 "94%/7%/14%/7× vs qemu-blk/9p" — bare measurements; cause absorbed I4, I14.
- bob:C8 "0.9 ms console ≈ SSH" — bare measurement; absorbed I13.
- bob:C9 "we design a system that..." — design announcement, no atom.

From claim-maps/eurosys2022-vmsh.json (claim1):
- claim1:C1 Generality — restates Table 1; absorbed I1.
- claim1:C2 Performance — restates abstract; condition absorbed I3.
- claim1:C3 Functionality — "correct and functional", vague.
