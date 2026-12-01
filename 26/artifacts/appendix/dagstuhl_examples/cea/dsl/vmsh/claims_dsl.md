# eurosys2022-vmsh — claims under DISCIPLINE.md v0.1

Sources: `claim1` = Appendix A.4.1 (p695), `bob` = cea/vmsh.json (paper-body reader). Page/line from `pdftotext -layout -f N -l N`.
Conditions common to all performance atoms unless stated: machine=testbed (i9-9900K, P4600 NVMe, host Linux 5.12.14), hypervisor=QEMU/KVM, vm=8GiB/4vCPU (p686 l55-61).

## Generality

```
claim1:eurosys2022-vmsh:C1   scope=product   cea=2
  quote: "VMSH supports a wide range of KVM-based hypervisors and guest kernel versions (see Section 6.2) listed in Table 1. This claim is confirmed by the unit tests of experiments (E2) and (E3)."   ⊢ appendix p695 l40-43
  atoms:
    count(VMSH) = "wide range" hypervisors [vague] ⊢ A.4.1 @ p695 l40
  ∧ count(VMSH) = 4 hypervisors | set={QEMU, kvmtool, Firecracker, crosvm} ⊢ T1 @ p686 l4
  ∧ count(VMSH) = 6 LTS kernels | set={v5.10, v5.4, v4.19, v4.14, v4.9, v4.4}, hypervisor=QEMU ⊢ T1 @ p686 l6
bob:eurosys2022-vmsh:C4   scope=product   cea=2
  quote: "We demonstrate VMSH approaches its goal of generality by successfully testing 4 industry leading KVM-based hypervisors and all current long-term support versions of the Linux kernel (§ 6.2)."   ⊢ p679 l49-52
  atoms:
    count(VMSH) = 4 hypervisors | set={QEMU, kvmtool, Firecracker, crosvm}, tested=5 ⊢ S6.2 @ p686 l58
  ∧ support(VMSH) = no | hypervisor=Cloud Hypervisor, reason=MSI-X-interrupts ⊢ S6.2 @ p686 l58-61
  ∧ support(VMSH) = yes | hypervisor=Firecracker, seccomp=disabled ⊢ S6.2 @ p687 l8-10
  ∧ count(VMSH) = "all current LTS" kernels [vague] ⊢ S1 @ p679 l51
  ∧ count(VMSH) = 6 LTS kernels | set={v5.10, v5.4, v4.19, v4.14, v4.9, v4.4}, hypervisor=QEMU, dev-kernel=5.12 ⊢ T1 @ p686 l6
  ∧ time-to-port(VMSH) = 1 person-week | kernel-span=5 years ⊢ S6.2 @ p687 l55-56
```

## Performance

```
claim1:eurosys2022-vmsh:C2   scope=product   cea=3
  quote: "We claim that attached tools running through VMSH are on average 1.5× slower (see Figure 5, Section 6.3). The VM and devices not connected to VMSH experience no slowdown (see Figure 6, Section 6.3)."   ⊢ appendix p695 l50-55
  atoms:
    slowdown(vs(vmsh-blk, qemu-blk)) = 1.5× | workload=Phoronix Test Suite, stat=mean ⊢ F5 @ p687
  ∧ slowdown(vs(qemu-blk+VMSH, qemu-blk)) = "no slowdown" [vague] | workload=fio ⊢ F6 @ p688
bob:eurosys2022-vmsh:C1   scope=product   cea=3
  quote: "(i) VMSH adds no overhead for the applications running in the VM"   ⊢ p678 l26-27
  quote: "when VMSH is attached to a VM, the throughput and IOPS of qemu-blk devices on the VM are the same as without VMSH when using the ioregionfd implementation. However, with the wrap_syscall implementation, both throughput and IOPS on the qemu-blk device are negatively impacted. Read throughput is reduced by 1.5× and IOPS by 6×."   ⊢ p688 l63-69
  atoms:
    overhead(vs(qemu-blk+VMSH, qemu-blk)) = "no overhead" [vague] ⊢ Abs @ p678 l27
  ∧ throughput(vs(qemu-blk+VMSH, qemu-blk)) = "same-as(qemu-blk)" [vague] | workload=fio, mode=ioregionfd, bs=256KiB, access=sequential, iotype=direct ⊢ F6 @ p688 l63-66
  ∧ iops(vs(qemu-blk+VMSH, qemu-blk)) = "same-as(qemu-blk)" [vague] | workload=fio, mode=ioregionfd, bs=4KiB, access=sequential, iotype=direct ⊢ F6 @ p688 l63-66
  ∧ slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 1.5× | workload=fio, mode=wrap_syscall, metric=throughput, op=read, bs=256KiB, iotype=direct ⊢ F6 @ p688 l68-69
  ∧ slowdown(vs(qemu-blk+VMSH, qemu-blk)) = 6× | workload=fio, mode=wrap_syscall, metric=iops, bs=4KiB, iotype=direct ⊢ F6 @ p688 l69
bob:eurosys2022-vmsh:C6   scope=product   cea=3
  quote: "On average, VMSH is 1.5 × ±0.6 slower than qemu-blk. The fio tests accessing large chunks of data (2 MB) are the slowest benchmarks, being up to 3.7× slower than qemu-blk."   ⊢ p687 l47-50
  atoms:
    slowdown(vs(vmsh-blk, qemu-blk)) = 1.5× ±0.6 | workload=Phoronix Test Suite, stat=mean, vcpus=4 ⊢ F5 @ p687 l47-48
  ∧ slowdown(vs(vmsh-blk, qemu-blk)) ≤ 3.7× | workload=Phoronix Test Suite, benchmark=fio, bs=2MB, iotype=direct ⊢ F5 @ p687 l48-50
bob:eurosys2022-vmsh:C7   scope=product   cea=3
  quote: "As for vmsh-blk, throughput and IOPS are halved compared to qemu-blk, indifferent to the used implementation [...] Finally, vmsh-blk suffers a 94% write and 7% read overhead in throughput compared to qemu-blk (40% write/2.3% read overhead compared to qemu-9p), but still has good IOPS (14% degradation compared to qemu-blk and is 7× better than qemu-9p)."   ⊢ p688 l68-69, p689 l48-52
  atoms:
    slowdown(vs(vmsh-blk, qemu-blk)) = 2× | workload=fio, metric=throughput, mode∈{wrap_syscall, ioregionfd}, iotype=direct ⊢ F6 @ p688 l68-69
  ∧ slowdown(vs(vmsh-blk, qemu-blk)) = 2× | workload=fio, metric=iops, mode∈{wrap_syscall, ioregionfd}, iotype=direct ⊢ F6 @ p688 l68-69
  ∧ overhead(vs(vmsh-blk, qemu-blk)) = 94% | workload=fio, metric=throughput, op=write, bs=256KiB, iotype=direct ⊢ F6 @ p689 l48-49
  ∧ overhead(vs(vmsh-blk, qemu-blk)) = 7% | workload=fio, metric=throughput, op=read, bs=256KiB, iotype=direct ⊢ F6 @ p689 l48-49
  ∧ overhead(vs(vmsh-blk, qemu-9p)) = 40% | workload=fio, metric=throughput, op=write, iotype=file ⊢ F6 @ p689 l49-50
  ∧ overhead(vs(vmsh-blk, qemu-9p)) = 2.3% | workload=fio, metric=throughput, op=read, iotype=file ⊢ F6 @ p689 l49-50
  ∧ overhead(vs(vmsh-blk, qemu-blk)) = 14% | workload=fio, metric=iops, bs=4KiB, iotype=direct ⊢ F6 @ p689 l51
  ∧ speedup(vs(vmsh-blk, qemu-9p)) = 7× | workload=fio, metric=iops, bs=4KiB ⊢ F6 @ p689 l51-52
  ∧ count(vs(vmsh-blk, qemu-blk)) = 2× | metric=context-switches, sampling=same-period ⊢ S6.3C @ p689 l36-38
  note: the two "halved" atoms (= 50% overhead) and the 7% read / 14% IOPS atoms are on the same measure/subject pair and disagree; the paper does not reconcile them.
bob:eurosys2022-vmsh:C8   scope=product   cea=4
  quote: "Our measurements show that, with around 0.9ms, the latency of the VMSH console is very similar to the one of SSH (see Figure 7). The latency of the VMSH console is an order of magnitude faster than the capabilities of the human eye [91], making it sufficient for real life use cases."   ⊢ p689 l64-68
  atoms:
    latency(vmsh-console) ≈ 0.9 ms | workload=echo-round-trip-via-pts ⊢ F7 @ p689 l64
  ∧ latency(vs(vmsh-console, ssh)) = "very similar" [vague] | workload=echo-round-trip-via-pts ⊢ F7 @ p689 l64-66
  ∧ latency(vs(vmsh-console, human-eye)) ≈ 0.1× ⊢ S6.3D @ p689 l66-68
```

## Functionality

```
claim1:eurosys2022-vmsh:C3   scope=product   cea=2-3
  quote: "VMSH has a correct and functional implementation. We evaluate its robustness in Section 6.1 (E1), measure the potential of VMSH to reduce the size of boot images in Section 6.4 (E7) and test the use-cases from Section 6.5 in (E8-10)."   ⊢ appendix p695 l58-62
  quote: "(E7) Figure 8: VM size reduction for the top-40 Docker images (average reduction: 60%)."   ⊢ appendix p696 l9-10
  atoms:
    correctness(VMSH) = "correct and functional" [vague] ⊢ A.4.1 @ p695 l58-59
  ∧ correctness(vmsh-blk) = "robust" [vague] | workload=xfstests ⊢ S6.1 @ p686
  ∧ size(vs(lightweight VM image, top-40 Docker images)) = -60% | stat=mean, n=40 ⊢ F8 @ p689
  ∧ count(VMSH) = 3 use-cases | set={serverless debug shell, VM rescue system, package security scanner}, outcome=tested ⊢ S6.5 @ p690
bob:eurosys2022-vmsh:C5   scope=product   cea=3
  quote: "Out of the 619 tests, all succeed natively. For both qemu-blk and vmsh-blk, three tests (0.5%) fail. [...] since vmsh-blk passes all tests that are passed by known-good devices, we conclude that the vmsh-blk device has no regressions w.r.t. qemu-blk."   ⊢ p686 l40-41, l46-48
  atoms:
    count(native) = 0 failed tests | workload=xfstests, group=quick, of=619, fs=XFS ⊢ S6.1 @ p686 l40
  ∧ count(qemu-blk) = 3 failed tests | workload=xfstests, group=quick, of=619, fs=XFS, cause=quota-reporting ⊢ S6.1 @ p686 l40-42
  ∧ count(vmsh-blk) = 3 failed tests | workload=xfstests, group=quick, of=619, fs=XFS, cause=quota-reporting ⊢ S6.1 @ p686 l40-42
  ∧ count(vs(vmsh-blk, qemu-blk, native)) = 0 regressions | workload=xfstests, group=quick ⊢ S6.1 @ p686 l46-48
bob:eurosys2022-vmsh:C2   scope=method   cea=3
  quote: "(ii) de-bloating images from the Docker registry can save up to 60% of their size on average"   ⊢ p678 l28-29
  quote: "Image sizes are reduced by between 50% and 97%, on average by 60%. [...] Only 3 of the 40 containers are reduced by less than 10%."   ⊢ p689 l49-54
  atoms:
    size(vs(lightweight VM image, top-40 Docker images)) ≥ -60% | stat=mean ⊢ Abs @ p678 l28-29
  ∧ size(vs(lightweight VM image, top-40 Docker images)) = -60% | stat=mean, n=40, method=sysdig-trace-of-opened-files, hypervisor=runq ⊢ F8 @ p689 l49-50
  ∧ size(vs(lightweight VM image, top-40 Docker images)) ∈ [-97%, -50%] | per-image ⊢ S6.4 @ p689 l49-50
  ∧ count(lightweight VM image) = 3 images | reduction<10%, of=40, cause=static-Go-binary ⊢ S6.4 @ p689 l53-54
  note: the range atom [-97%, -50%] and the "3 images < 10%" atom cannot both hold; the paper does not reconcile them.
bob:eurosys2022-vmsh:C3   scope=product   cea=2
  quote: "(iii) VMSH enables cloud providers to offer services to customers, such as recovery shells, without interfering with their VM’s execution."   ⊢ p678 l29-31
  atoms:
    count(VMSH) = 3 use-cases | set={serverless debug shell, VM rescue system, package security scanner} ⊢ S6.5 @ p689 l68-69
  ∧ support(VMSH) = yes | use-case=serverless debug shell, platform=vHive, hypervisor=Firecracker, interactive=yes ⊢ S6.5-1 @ p690 l6-13
  ∧ support(VMSH) = yes | use-case=VM rescue system, agent=none, attached-while-running=yes ⊢ S6.5-2 @ p690 l27-29
  ∧ support(VMSH) = yes | use-case=package security scanner, guest=Alpine Linux ⊢ S6.5-3 @ p690 l37-40
  ∧ overhead(VMSH) = "without interfering with VM execution" [vague] | context=use-cases ⊢ Abs @ p678 l31
```

## Design (bob only)

```
bob:eurosys2022-vmsh:C9   scope=product   cea=1
  quote: "We design a system for hypervisor-independent side-loading into a VM of a generic guest-overlay that does not impose limitations on both the original guest application or the spawned service, and a device that can be attached to hypervisors non-cooperatively (§ 4)."   ⊢ p679 l12-16
  atoms:
    support(VMSH) = "hypervisor-independent" [vague] | hypervisor=KVM ⊢ S1 @ p679 l12-13
  ∧ overhead(VMSH) = "no limitations on guest application or spawned service" [vague] ⊢ S1 @ p679 l13-15
  ∧ support(VMSH) = "non-cooperative attach" [vague] | hypervisor=KVM ⊢ S1 @ p679 l15-16
```
