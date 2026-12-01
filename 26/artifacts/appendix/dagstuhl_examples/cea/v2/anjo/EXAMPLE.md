# Worked example: prose claims (CLAIMS.md) → claim-lineage DSL (anjo/language/SPEC.md v1.0)

Input is the claim sentence as written in `cea/v2/CLAIMS.md`. Output is DSL, written from the SPEC alone. After each pair, the decisions made.

Translation rules used throughout:
1. A law (product-free) becomes a **system-free statement**. It may carry a relation (`decreasing-in`, `∝`, `<`) but no `Name`; that is what lets it merge across papers (§8).
2. The verb goal above it is the paper's direction (`reduce`, `bound`, `explain`, `provide`, `preserve`).
3. The product evidence goes **under** the law as quantified children with the system as last argument and `@` loci.
4. A denied default belief or refuted prior result becomes a sibling line prefixed `!`, with the prior system as subject or as `vs` baseline, plus a `note:`.
5. A rebuttal condition becomes a child with the condition as `key=value` and, where the paper gives no number, `?`.
6. Words a reader cannot guess get a `name:` line.

---

## 1. virtines:I1 (law)

**Input.**
> Hardware virtualization is not what makes a virtual machine slow to start; the software booted inside it is. With a guest image of kilobytes and no platform emulation, creating and entering a hardware-virtualized context costs on the order of the host's VM-enter syscall (microseconds), three to five orders of magnitude below a Linux VM boot.

**Output.**
```
explain(performance)
  explain(latency(vm, start))
    latency(vm, start) depends-on guest-software @ §4.2 p647 l37-42 -- not on the virtualization hardware
      latency(vm, start, cold, image=KB) ∈ [1, 40] µs @ table1 fig8 p648 p650 -- context create + enter ≈ one host VM-enter syscall
        latency(vm, start, cold, image=KB, Wasp) < 12 µs @ C1 E1 table1 p648 l29-30 -- 30K cycles, 64-bit mode
        latency(vm, start, cold, image=KB, Wasp[cache]) ≤ 1.04× vs vmrun @ C4 E4 fig8 p650 l60-62 -- warm pool, same image
      latency(vm, start, cold, image=GB, Linux) ∈ [100, 1000] ms @ §4.2 p647 l37-38 -- the denied default: QEMU/KVM full boot; ACPI + PCI + rootfs ≈ 30% of it
      latency(vm, start, cold, image>2MB) increasing-in image-size @ fig12 p653 -- rebuttal: past the copy knee the image, not the hardware, is the cost
```
Decisions: the law line carries only the arguments every child repeats (`vm, start`); the checker (§5 rule 2) rejects a parent argument any child drops, so `cold` and `image=KB` live on the children. The Linux number is the denied default belief; it needs no `!` because a `depends-on` parent has no direction to contradict. The rebuttal is the last child, quantified by the trend the paper measured.

---

## 2. virtines:I3 (law)

**Input.**
> Per-invocation hardware isolation adds a fixed cost c that is independent of the work w done inside the isolated unit, so slowdown = 1 + c/w; for compute-bound functions the overhead becomes negligible (<3%) once w is roughly ten times c, which with snapshot-restored contexts of tens of kilobytes is about 100µs of work.

**Output.**
```
bound(overhead)
  bound(overhead(isolation, call))
    slowdown(isolation, call) decreasing-in work @ §6.1 fig11 p652 -- fixed cost c per call; slowdown = 1 + c/w
      slowdown(isolation, call, fib, n=0, Wasp[snapshot]) = 6.6× vs Native @ C5 E5 fig11 p652 l26-27
      slowdown(isolation, call, fib, n=25, Wasp[snapshot]) = 1.03× vs Native @ fig11 p652 l30-31 -- w ≈ 10c: negligible
      slowdown(isolation, call, fib, n=30, Wasp[snapshot]) = 1.01× vs Native @ fig11 p652 l31
      ! slowdown(isolation, call, openssl, Wasp[snapshot]) = 17× vs Native @ §6.4 p654 l3-6 -- rebuttal: w ≪ c (16 KB AES blocks, thousands of calls per second)
    ! slowdown(isolation, call, io-bound) increasing-in exits @ §6.3 p653 -- rebuttal: host exits add ≈5 µs each and scale with I/O count, not with w
explain(performance)
  explain(amortization(isolation, call))
    amortization(isolation, call, Wasp[snapshot]) ≈ 100 µs @ C5 p652 l33-34 -- work after which a call costs about what a native call costs
```
Decisions: the formula itself is prose (`-- slowdown = 1 + c/w`); the DSL carries the trend. The threshold `w ≈ 10c` is a gloss on the n=25 point, not an argument, because a condition on the law line would have to be repeated by every child. The 17× OpenSSL result is `!` because it breaks the parent's direction. `amortization` is not in the `overhead` family, so it gets its own `explain(performance)` branch rather than sitting under `slowdown`. The I/O rebuttal is a `!` sibling of the law, not a child: it asserts the opposite trend.

---

## 3. virtines:I5 (law)

**Input.**
> Snapshotting an initialized isolated context pays off only when the initialization work it skips exceeds the cost of restoring the snapshot image; when in-context initialization is trivial or memory bandwidth is scarce, snapshotting is neutral or harmful.

**Output.**
```
explain(performance)
  explain(speedup(isolation, snapshot))
    speedup(isolation, snapshot) increasing-in init-work @ §6.1 §6.5 p652 p654 -- pays only when skipped init exceeds image restore
      speedup(isolation, snapshot, fib, n=0, Wasp) = 2.5× vs Wasp @ fig11 p652 l47-50
      speedup(isolation, snapshot, js, Wasp) ≈ 2× vs Wasp @ fig14 p654 l21-25 -- Duktape init skipped
      speedup(isolation, snapshot, image>2MB) decreasing-in image-size @ fig12 p653 l4-7 -- restore cost grows with the image
      speedup(isolation, snapshot, memory-bandwidth=limited) ? @ E7 p662 l36-38 -- appendix warns it "may actually reduce performance"; never measured
```
Decisions: baseline for a snapshot speedup is the same system without the config, so `vs Wasp` after a `Wasp[snapshot]`-free subject reads "snapshot on vs off"; simpler than inventing a `Wasp[nosnapshot]` name. The harmful case is `?`: asserted by the appendix, quantified by nobody.

---

## 4. virtines:I7 (law)

**Input.**
> When an isolated context can retain initialized runtime state across invocations, the isolated path can be faster end-to-end than the native path that must initialize and tear down that state on every call; the gain equals the init+teardown cost minus the fixed isolation cost, and comes from executing less code, not faster code.

**Output.**
```
improve(performance)
  improve(performance(isolation))
    latency(isolation, call) < 1× vs Native @ §6.5 fig14 p654 -- with retained runtime state the isolated path beats native by skipping init + teardown
      latency(isolation, call, js, Wasp[snapshot,noteardown]) = 137 µs @ fig14 p654 l36-38
      latency(isolation, call, js, Native) = 419 µs @ fig14 p654 l16
      latency(isolation, call, js, Wasp[snapshot,noteardown]) = 0.33× vs Native @ fig14 p654 -- derived 137/419
    ! safety(isolation, call, state=shared) ? @ §5.2 p650 l47-52 -- rebuttal: retained state is exposed to every later virtine; not measured
```
Decisions: "faster than native" is `< 1× vs Native` on a system-free line; `state=retained` is a gloss, not an argument, for the same §5 reason. All children stay `latency` (a measure parent admits only the same measure), so the 0.33× ratio is written as a latency `vs Native` line. The safety rebuttal has a different measure and contradicts the parent, so it is a `!` sibling under the goal.

---

## 5. safepm:I2 (law)

**Input.**
> A heap sanitizer protects only the allocators it intercepts: if an application's objects move to an allocator the sanitizer does not wrap, exploitability rises back toward the unprotected level, and it returns to the protected level only when that allocator's (de)allocations are made to update the sanitizer's metadata.

**Output.**
```
provide(safety)
  provide(safety(memory, heap))
    attacks(memory, heap) depends-on allocator-interception @ §6.4 table5 p518 -- a sanitizer covers only the allocators it wraps
      attacks(memory, heap, ripe, outcome=always, Native) = 306 @ table5 p518 l10
      attacks(memory, heap, ripe, outcome=always, ASan) = 27 @ table5 p518 l11 -- system heap
      ! attacks(memory, heap, ripe, outcome=always, ASan[pmheap]) = 119 @ table5 p518 l12 -- same sanitizer, objects moved to the PM pool allocator: +92 attacks
      attacks(memory, heap, ripe, outcome=always, SafePM) = 27 @ C2 E3 table5 p518 l13 -- PM allocator made to update the metadata: back to ASan's level
  provide(safety(memory, stack))
    attacks(memory, stack, ripe, ASan[pmheap]) < 306 @ table5 p518 -- rebuttal: stack and global checks are allocator-independent, so heap coverage loss never reaches the unprotected level
```
Decisions: the law is a `depends-on` with only `memory, heap` as arguments. `ASan[pmheap]` is a config bracket on a baseline (the SPEC allows configs on any Name). The `!` marks the row that breaks the pattern of the row above. The stack rebuttal changes an argument (`stack` for `heap`), so it cannot be a child of the heap law; it gets its own goal `provide(safety(memory, stack))`. One `name:` line needed: `name: config pmheap — objects allocated from the PM pool allocator instead of the system heap`.

---

## 6. vmsh:I2 (law)

**Input.**
> Interposing on a guest's VM exits from outside the hypervisor with a debugger (ptrace on KVM_RUN) charges every exit, not only the ones addressed to the interposer, so the guest's own devices slow down in proportion to their exit rate: small-block IO (IOPS) suffers several times more than large-block IO (bandwidth); an in-kernel filter that forwards only the interposer's MMIO range removes the charge.

**Output.**
```
explain(overhead)
  explain(overhead(vm, interposition))
    slowdown(vm, interposition) increasing-in exit-rate @ §6.3 fig6 p688 -- every exit is charged, not only the interposer's
      slowdown(vm, interposition, fio, bs=256KiB, VMSH[wrapsyscall]) = 1.5× vs Qemu @ fig6 p688 l68-69 -- bandwidth
      slowdown(vm, interposition, fio, bs=4KiB, VMSH[wrapsyscall]) = 6× vs Qemu @ fig6 p688 l69 -- IOPS: four times the bandwidth penalty
      slowdown(vm, interposition, fio, VMSH[ioregionfd]) = 1× vs Qemu @ C2 E5 fig6 p688 l63-66 -- in-kernel MMIO filter removes the charge
      slowdown(vm, interposition, cpu-bound) ? @ §6.3 -- rebuttal: few exits, penalty expected small, not measured
```
Decisions: the law is a trend on a system-free line. Two configs of the same system give the contrast; the second is the mechanism claim ("filter removes the charge") and needs no `!` because it agrees with the parent's direction (fewer forwarded exits, lower slowdown).

---

## 7. vmsh:I12 (law)

**Input.**
> Trace-based pruning of an image removes mostly the distribution userland (package managers, coreutils, shells), so the gain is a property of how much the image depends on an OS userland, not of the application: images that ship a distro userland shrink by half or more, images that are a single static binary shrink by under 10%; and because VM images carry more such tooling than containers, container results are a lower bound for VMs.

**Output.**
```
reduce(footprint)
  reduce(footprint(image, pruned))
    size(image, pruned) depends-on userland-share @ §6.4 fig8 p689 l50-56 -- what is removed is the distro userland, not the application
      size(image, pruned, docker, VMSH) = -60% vs Docker @ C3 E7 fig8 p689 l50 -- mean over the top-40 Docker Hub images
      size(image, pruned, docker, userland=distro, VMSH) ∈ [-97, -50]% vs Docker @ fig8 p689 l49-50
      ! size(image, pruned, docker, userland=static-go, VMSH) > -10% vs Docker @ §6.4 p689 l53-56 -- 3 of 40 images; outside the sibling's range
      size(image, pruned, vm) ≤ size(image, pruned, container) ? @ §6.4 p689 l57-62 -- a fortiori: VM images carry more tooling; asserted, not measured
```
Decisions: the paper's own range and its own exception are both kept; the exception is `!` against the range, which is exactly the internal inconsistency the earlier coverage pass flagged. The a-fortiori step is `?` because no VM image was pruned.

---

## 8. safepm:I8 (law)

**Input.**
> If a sanitizer rebuilds its metadata from scratch at every process start, then accesses on the recovery path to objects allocated in earlier runs are unchecked; only metadata that persists with the data — and is itself updated crash-consistently — can check them.

**Output.**
```
provide(safety)
  provide(safety(memory, persistent))
    detections(memory, persistent, recovery) depends-on metadata-persistence @ §3.2 p510 l39-46 -- metadata rebuilt per run cannot see objects from earlier runs
      detections(memory, persistent, recovery, ASan) = 0 @ §3.2 p510 l39-41 -- argued, not measured
      detections(memory, persistent, recovery, SafePM) ? @ §6.5 -- rebuttal: no experiment plants a violation on the recovery path
      detections(memory, persistent, recovery, metadata=rebuilt-at-open) ? -- rebuttal: a heap walk at open could rebuild volatile metadata; not ruled out
preserve(correctness)
  preserve(correctness(memory, persistent))
    crash-consistency(memory, persistent, metadata, SafePM[noasan]) = preserved @ C3 E4 §6.5 p518 l27-35 -- the precondition the paper does measure: pmemcheck + memcheck, 10K ops, 0 errors beyond PMDK
```
Decisions: the antecedent (`metadata=volatile`) cannot sit on the law line without every child repeating it, so the law is `depends-on metadata-persistence` and the volatile case is the ASan child. The positive half (persistent metadata *can* check) has no direct measurement, only the crash-consistency test of the metadata itself; that test is a different measure family, so it goes under a separate root `preserve(correctness)`, and the SafePM detection line is `?`. Honest reading: the paper argues the law and measures only its precondition.

---

## What the translation loses and keeps

Kept: every number, every locus, direction, condition, and the rebuttals as `?`/`!` children.
Lost: the causal prose ("comes from executing less code, not faster code", "charges every exit"). The DSL's `explain` verb and `--` gloss hold it as text; nothing checks it. That is the SPEC's CEA3 bias: it traces evidence well and reasons only in comments.
Gained: the laws now sit on system-free lines, so a fourth paper writing `slowdown(isolation, call) decreasing-in work` merges onto Virtines' node in the viewer.

## What the checker taught (three rules the SPEC states, all three bit on the first draft)

1. **A parent's arguments must appear in every child.** So a law line carries only the arguments every instance shares (`latency(vm, start)`), and conditions (`cold`, `image=KB`, `work≥10c`, `metadata=volatile`) live on the children. Put a condition on the law and the checker rejects every child that lacks it.
2. **A rebuttal that contradicts the parent is a sibling, not a child.** `state=shared` under `state=retained`, `io-bound increasing-in exits` under `decreasing-in work`: both are `!` lines beside the law, under the same goal.
3. **Children keep the parent's measure, or its family if the parent is a family word.** `amortization` cannot sit under `slowdown`; `crash-consistency` cannot sit under `detections`; `speedup` cannot sit under `latency`. Different measure, different branch, sometimes a different root.

Result: 65 statements across three files, 39 quantified, 5 `!`, 5 `?`, checker exit 0. Files: `claims/{virtines,safepm,vmsh}.example.dsl`. No `artifact:` lines, by design: this example is claim text → DSL only.
