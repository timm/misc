# Claims DSL — eurosys2022-isolating-at-the-hardware-limit-with-virtines

Sources: `claim1` = Artifact Appendix A.4.1 Major Claims (p661) plus the matching A.4.2 experiment expectation (p662, locus `En`); `bob` = paper-body reader (cea/virtines.json). Loci are printed proceedings pages, lines from `pdftotext -layout`. Registry names only (registry.json). Qualitative values are quoted and tagged `[vague]`. Atoms derived by arithmetic from stated numbers carry `derived=...` in their conditions.

```
claim1:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C1   scope=product   cea=3
  quote: "The core components of virtual context creation comprise only a few tens of thousands of cycles. We show this in experiment (E1) [...] whose results are shown in Table 1."   ⊢ appendix p661 l20
  atoms:
    latency(minimal-runtime) = "a few tens of thousands" cycles | statistic=per-component-min, host=KVM [vague] ⊢ T1 @ p648
    ∧ latency(minimal-runtime) < 100K cycles | statistic=mean-total, exclude=first-run ⊢ E1 @ p662 l25
    ∧ latency(minimal-runtime) = "most expensive components" | component∈{Paging identity mapping, Protected transition} [vague] ⊢ E1 @ p662 l27
bob:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C1   scope=product   cea=3
  quote: "The row labeled “Paging/ident. map” is by far the most expensive at ∼28K cycles."   ⊢ p647 l59
  quote: "a minimal long-mode boot sequence costs less than 30K cycles (∼12 𝜇s)"   ⊢ p648 l30
  atoms:
    latency(minimal-runtime) = 28109 cycles | component=Paging identity mapping, statistic=min, machine=tinker, repeats=1000 ⊢ T1 @ p648 l5
    ∧ latency(minimal-runtime) = 3217 cycles | component=Protected transition, statistic=min ⊢ T1 @ p648 l6
    ∧ latency(minimal-runtime) < 30K cycles | mode=long, statistic=sum-of-component-minima ⊢ S4.2 @ p648 l30
    ∧ latency(minimal-runtime) ≈ 12 µs | mode=long, machine=tinker ⊢ S4.2 @ p648 l30
    ∧ latency(minimal-runtime) = 36564 cycles | statistic=sum-of-T1-rows, derived=28109+3217+681+175+190+4118+74 ⊢ T1 @ p648 l5

claim1:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C2   scope=method   cea=4
  quote: "The latency to run a function in different processor modes can vary (e.g., 16-bit mode is cheaper on some microarchitectures), presenting an opportunity for optimization when building virtual contexts."   ⊢ appendix p661 l26
  atoms:
    latency(vs(16-bit mode, 32-bit mode, 64-bit mode)) < 0% | workload=fib(20), machine="some microarchitectures" [vague] ⊢ F3 @ p648
    ∧ latency(vs(16-bit mode, 32-bit mode, 64-bit mode)) ≈ 0% | machine="some machines", value="little difference" [vague] ⊢ E2 @ p662 l37
bob:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C2   scope=method   cea=4
  quote: "These results suggest—provided that the virtine is short-lived (on the order of microseconds) and can feasibly execute in real-mode—that 10K cycles may potentially be saved."   ⊢ p648 l24
  atoms:
    latency(vs(16-bit mode, 64-bit mode)) ≈ -10K cycles | workload=fib(20), machine=tinker, repeats=1000, outliers=Tukey-1.5IQR-removed, hedge="may potentially" ⊢ F3 @ p648 l26
    ∧ latency(vs(32-bit mode, 64-bit mode)) ≈ 0% | workload=fib(20), machine=tinker, value="essentially the same" [vague] ⊢ F3 @ p648 l22

claim1:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C3   scope=product   cea=4
  quote: "A runtime system that boots a basic server in a minimal execution environment can achieve response times <1ms, even without optimizations."   ⊢ appendix p661 l34
  atoms:
    latency(echo-server) < 1 ms | optimizations=none, measure=HTTP-response ⊢ F4 @ p648
    ∧ latency(echo-server) ∈ [100K, 500K] cycles | measure=HTTP-response ⊢ E3 @ p662 l48
bob:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C3   scope=product   cea=4
  quote: "Even when leveraging the underlying host OS, and when adding the from-scratch virtual context creation time from Figure 2, we can achieve sub-millisecond HTTP response latencies (<300 𝜇s) without optimizations (§5.2)."   ⊢ p649 l34
  atoms:
    latency(echo-server) < 300 µs | optimizations=none, includes=F2-context-creation+F4-milestones, machine=tinker ⊢ F4 @ p649 l37
    ∧ latency(echo-server) ≈ 10K cycles | milestone=C-entry-point, mode=protected-no-paging, statistic=mean ⊢ F4 @ p648 l48

claim1:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C4   scope=product   cea=3
  quote: "Virtual context creation latencies with Wasp approach the hardware limit of the vmrun/vmcall instruction by employing optimizations."   ⊢ appendix p661 l43
  atoms:
    latency(vs(Wasp+C, vmrun)) = "relatively close" | optimizations=caching [vague] ⊢ F8 @ p662 l57
    ∧ latency(vs(Wasp+CA, vmrun)) = "relatively close" | optimizations=caching+async-clean [vague] ⊢ F8 @ p662 l57
    ∧ latency(vs(Wasp+C, Linux pthread)) < 0% ⊢ F8 @ p662 l4
    ∧ latency(vs(Wasp+CA, Linux pthread)) < 0% ⊢ F8 @ p662 l4
bob:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C4   scope=product   cea=3
  quote: "By recycling virtines, we can reach latencies much lower than Linux thread creation and much closer to the hardware limit, i.e., the vmrun instruction. [...] This measurement shows that the caching mechanism brings the cost of provisioning a virtine shell to within 4% of a bare vmrun."   ⊢ p650 l52
  atoms:
    latency(vs(Wasp+CA, vmrun)) ≤ +4% | machine=tinker, repeats=1000, clean-cost=excluded, variant-attribution=inferred-from-sentence-order ⊢ F8 @ p650 l61
    ∧ latency(vs(Wasp+C, Linux pthread)) < 0% | value="much lower", machine=tinker [vague] ⊢ F8 @ p650 l52
    ∧ latency(vs(Wasp+C, Wasp)) < 0% | pooling=on ⊢ F8 @ p650 l49

claim1:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C5   scope=product   cea=4
  quote: "Virtine creation overheads can be amortized with roughly 100𝜇s of work. In finer-grained scenarios, snapshotting can reduce overheads significantly, pushing the amortization point down by about 10×."   ⊢ appendix p661 l49
  atoms:
    amortization-work(virtine-fib) ≈ 100 µs | workload=fib ⊢ F11 @ p661 l50
    ∧ amortization-work(vs(virtine+snap-fib, virtine-fib)) ≈ 0.1× | workload=fib ⊢ F11 @ p661 l52
    ∧ latency(vs(virtine+snap-fib, virtine-fib)) < 0% | image-size=small, value="significantly" [vague] ⊢ E5 @ p662 l14
bob:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C5   scope=product   cea=4
  quote: "At first, the relative slowdown between native function invocation and virtines with snapshotting is 6.6×. [...] the slowdown drops to 1.03× for 𝑛 = 25 and 1.01× for 𝑛 = 30. [...] Here we can amortize start-up overheads with ∼100𝜇s of work. [...] producing an overall speedup of 2.5× relative to virtines without snapshotting for 𝑓 𝑖𝑏 (0)."   ⊢ p652 l26
  atoms:
    slowdown(vs(virtine+snap-fib, native-fib)) = 6.6× | n=0, machine=tinker, repeats=1000, steady-state=no ⊢ F11 @ p652 l27
    ∧ slowdown(vs(virtine+snap-fib, native-fib)) = 1.03× | n=25 ⊢ F11 @ p652 l31
    ∧ slowdown(vs(virtine+snap-fib, native-fib)) = 1.01× | n=30 ⊢ F11 @ p652 l31
    ∧ slowdown(vs(virtine+snap-fib, native-fib)) decreasing-in n | workload=fib ⊢ F11 @ p652 l30
    ∧ amortization-work(virtine+snap-fib) ≈ 100 µs | workload=fib ⊢ S6.1 @ p652 l34
    ∧ speedup(vs(virtine+snap-fib, virtine-fib)) = 2.5× | n=0, includes=initial-snapshot-cost ⊢ F11 @ p652 l49

claim1:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C6   scope=product   cea=2
  quote: "Once virtine image size reaches around 2MB, start-up latency becomes bottlenecked by memory bandwidth."   ⊢ appendix p661 l55
  atoms:
    knee-image-size(virtine-halt) ≈ 2 MB ⊢ F12 @ p661 l55
    ∧ throughput(vs(virtine-halt, memcpy)) ≈ 0% | image-size≥2MB, meaning=memory-bandwidth-bound ⊢ F12 @ p661 l56
    ∧ knee-image-size(virtine-halt) ∈ [1, 2] MB | machine-dependent=memory-copy-bandwidth ⊢ E6 @ p662 l22
bob:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C6   scope=product   cea=2
  quote: "With a 16MB image size, the start-up cost is 2.3ms. This amounts to roughly 6.8GB/s, which is in line with our measurement of the memcpy bandwidth on our tinker machine, 6.7GB/s."   ⊢ p653 l4
  atoms:
    latency(virtine-halt) = 2.3 ms | image-size=16MB, padding=zeroes, machine=tinker ⊢ F12 @ p653 l4
    ∧ throughput(virtine-halt) ≈ 6.8 GB/s | image-size=16MB, derived=16MB/2.3ms ⊢ S6.2 @ p653 l5
    ∧ throughput(memcpy) = 6.7 GB/s | machine=tinker, method=unstated ⊢ S6.2 @ p653 l6
    ∧ throughput(vs(virtine-halt, memcpy)) ≈ 0% | image-size=16MB, derived=+1.5% ⊢ S6.2 @ p653 l5
    ∧ latency(virtine-halt) ∝ image-size | image-size≤16MB, snapshot=simple-copy ⊢ F12 @ p652 l50

claim1:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C7   scope=product   cea=3
  quote: "An HTTP server using our virtine compiler extensions experiences a less than 20% drop in throughput relative to a native environment."   ⊢ appendix p661 l62
  atoms:
    throughput(vs(virtine-http, native-http)) > -20% | variant=unspecified ⊢ F13 @ p653
    ∧ throughput(vs(virtine-http, native-http)) ≈ -50% | value="2× drop" ⊢ E7 @ p662 l35
    ∧ latency(vs(virtine-http, native-http)) ≈ +100% | value="a little more than 2× increase" ⊢ E7 @ p662 l34
    ∧ throughput(vs(virtine+snap-http, virtine-http)) < 0% | machine="limited memory bandwidth", hedge=may [vague] ⊢ E7 @ p662 l36
    ∧ overhead(virtine-http) = "mostly hypercall interactions" [vague] ⊢ E7 @ p662 l37
bob:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C7   scope=product   cea=3
  quote: "However, despite the cost of these host interactions, virtines with snapshots incur only a 12% decrease in throughput relative to the baseline."   ⊢ p653 l56
  atoms:
    throughput(vs(virtine+snap-http, native-http)) = -12% | snapshots=on, workload=single-static-file, client=localhost, threads=1, machine=tinker ⊢ F13 @ p653 l57
    ∧ count(virtine-http) = 7 n | unit=hypercalls-per-request ⊢ S6.3 @ p653 l47

claim1:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C8   scope=product   cea=3
  quote: "Virtines can be integrated with an off-the-shelf Javascript engine, with acceptable (< 1.5×) slow-downs (∼2×). Snapshotting improves performance when environment setup in the virtual context is non-trival."   ⊢ appendix p661 l68
  atoms:
    slowdown(vs(virtine-js, native-js)) < 1.5× | engine=Duktape ⊢ F14 @ p661 l70
    ∧ slowdown(vs(virtine-js, native-js)) ≈ 2× | engine=Duktape ⊢ F14 @ p661 l72
    ∧ slowdown(vs(virtine-js, native-js)) = "acceptable" [vague] ⊢ F14 @ p661 l70
    ∧ latency(vs(virtine+snap-js, virtine-js)) < 0% | setup=non-trivial ⊢ F14 @ p661 l72
    ∧ slowdown(vs(virtine-js, native-js)) ∈ [1.5, 2]× | optimizations=none ⊢ E8 @ p662 l48
    ∧ latency(vs(virtine+snap-js, virtine-js)) < 0% | value="a real effect" [vague] ⊢ E8 @ p662 l45
bob:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C9   scope=product   cea=3
  quote: "The virtine trial without snapshotting takes 125𝜇s longer to execute than the baseline. [...] virtines can enjoy a significant reduction in overhead–roughly 2×. [...] These optimizations cause the overall latency to drop to 137𝜇s [...]"   ⊢ p654 l49
  quote: "The baseline latency is 419𝜇s."   ⊢ p654 l16
  atoms:
    latency(native-js) = 419 µs | engine=Duktape, workload=base64, machine=tinker ⊢ F14 @ p654 l16
    ∧ latency(vs(virtine-js, native-js)) = +125 µs | snapshot=off, teardown=on ⊢ F14 @ p654 l49
    ∧ slowdown(vs(virtine-js, native-js)) = 1.30× | derived=(419+125)/419 ⊢ F14 @ p654 l49
    ∧ overhead(vs(virtine+snap-js, virtine-js)) ≈ -50% | overhead=latency-excess-over-native, value="roughly 2×" ⊢ F14 @ p654 l24
    ∧ latency(virtine+snap-js-NT) = 137 µs | snapshot=on, teardown=off ⊢ F14 @ p654 l37
    ∧ slowdown(vs(virtine+snap-js-NT, native-js)) = 0.33× | derived=137/419, reason=executes-less-code ⊢ F14 @ p654 l37

bob:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C8   scope=product   cea=2
  quote: "Compiling OpenSSL using virtines was straightforward. [...] In all, the change took roughly one hour for an experienced developer. [...] with our optimizations and a 16KB cipher block size, virtines only incur a 17× slowdown relative to native execution with snapshotting."   ⊢ p653 l40
  atoms:
    time-to-port(OpenSSL) ≈ 1 hour | developer=experienced, change=annotate-block-cipher+swap-compiler ⊢ S6.4 @ p653 l45
    ∧ slowdown(vs(virtine+snap-openssl, native-openssl)) = 17× | block-size=16KB, benchmark="openssl speed -elapsed -evp aes-128-cbc", cipher=AES-128-CBC ⊢ S6.4 @ p654 l6
    ∧ size(virtine+snap-openssl) ≈ 21 KB | unit=image ⊢ S6.4 @ p654 l8
    ∧ latency(virtine+snap-openssl) ≈ 16 µs | per=invocation, derived-from=F12 ⊢ S6.4 @ p654 l9

bob:eurosys2022-isolating-at-the-hardware-limit-with-virtines:C10   scope=product   cea=2
  quote: "We present a prototype embeddable hypervisor framework, Wasp, that implements the virtine abstraction. Wasp runs as a Type-II micro-hypervisor on both Linux and Windows."   ⊢ p645 l38
  quote: "[...] for brevity we only show KVM’s performance on Linux, as Hyper-V performance was similar for our experiments."   ⊢ p647 l43
  atoms:
    portability(Wasp) = {Linux/KVM, Windows/Hyper-V} platforms | windows-status=prototype ⊢ S1 @ p645 l42
    ∧ latency(Wasp) = "similar" | host=Hyper-V, baseline-host=KVM [vague] ⊢ S4.1 @ p647 l44
```
