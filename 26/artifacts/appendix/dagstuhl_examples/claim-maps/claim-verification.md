# Claim verification worksheet

Every major claim from the artifact appendices in `appendix-paper-examples/claim-maps`, for a person to check against the papers. 15 claims across 3 papers. Generated on 2026-09-15 by `claim_map.py checklist`; regenerating refuses to overwrite a filled-in copy unless `--force` is given.

## How to verify a claim

1. Open the paper PDF at the appendix page shown and confirm the quoted claim matches the printed text.
2. Confirm the experiments and paper evidence listed are the ones the appendix names; note any the map missed.
3. Read the cited figures, tables and sections in the paper body, and the points to check.
4. Tick one verdict and write the reason with page numbers. Judge the paper's evidence only; running the artifact is a separate step.

Verdicts:

- **Supported**: the paper's evidence backs the claim as worded.
- **Partly supported**: it holds only under a condition, variant or configuration the claim leaves out.
- **Unsupported**: the paper's evidence does not back the claim, or contradicts it.
- **Can't verify**: the evidence the claim relies on is not in the paper (e.g. an unresolved citation).

Verifier: ______________________  Date: ____________

## Papers

| Paper | Venue | Claims | PDF | Appendix |
|---|---|---|---|---|
| [Virtines](#virtines) | EuroSys 2022 | 8 | `appendix-paper-examples/3492321.3519553.pdf` | pp. 661–662 |
| [SafePM](#safepm) | EuroSys 2022 | 4 | `appendix-paper-examples/3492321.3519574.pdf` | pp. 523–524 |
| [VMSH](#vmsh) | EuroSys 2022 | 3 | `appendix-paper-examples/3492321.3519589.pdf` | pp. 695–696 |

---

## Virtines

**Isolating Functions at the Hardware Limit with Virtines**  
Nicholas C. Wanninger, Joshua J. Bowden, Kirtankumar Shetty, Ayush Garg, Kyle C. Hale  
EuroSys 2022 · paper DOI `10.1145/3492321.3519553` · artifact DOI `10.5281/zenodo.6350453` · appendix pp. 661–662

Paper-level points to check:

- [ ] Table 2 (p. 652) is a result in the paper that no claim's experiment reproduces. Confirm, or note which claim it belongs to.
- [ ] §6.4 Integration with Library Code (p. 653) is a result in the paper that no claim's experiment reproduces. Confirm, or note which claim it belongs to.
- [ ] Figure 15 (p. 655) is a result in the paper that no claim's experiment reproduces. Confirm, or note which claim it belongs to.
- [ ] Figure 2 (p. 647) is left out by the authors: “Note that we see Figure 2 as a subset of the results in Figure 8, so we elide it in the artifact.” (p. 661). Confirm the justification holds.
- [ ] Note V-8: Toolchain versions are open-ended (“version 10 or newer”), while §4.1 records gcc 10.2.1, clang 10.0.1, NASM v2.14 and Linux 5.9.12.

### Virtines C1 · Boot components

Appendix p. 661

> The core components of virtual context creation comprise only a few tens of thousands of cycles. We show this in experiment (E1) described in Section 4.2, whose results are shown in Table 1.

**Tested by**

- **E1 Boot Breakdown** (1 sec., appendix p. 662)
  - Run: `make figure1_data`
  - Expected result, as stated: “The results will appear in data/figure1_data.csv. You should see that the total average cycle counts less than ∼100K cycles (ignoring the first run). The transition to protected mode (prot) and the identity mapping (id map) will be the most expensive components of the boot process.”

**Evidence in the paper**

- Table 1, §4.2, p. 648 (cited by the claim; produced by E1): Boot time breakdown for our minimal runtime environment on KVM. These are minimum latencies observed per component, measured in cycles.

**Points to check** (from the claim map's findings)

- Note V-7 (E1, T1): E1's make target and output are named figure1_data, but they reproduce Table 1. See p. 662.

**Verification**

- [ ] Quoted claim matches the appendix (p. 661)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### Virtines C2 · Processor modes

Appendix p. 661

> The latency to run a function in different processor modes can vary (e.g., 16-bit mode is cheaper on some microarchitectures), presenting an opportunity for optimization when building virtual contexts. We show this in experiment (E2) in Section 4.2 of the paper, whose results are depicted in Figure 3.

**Tested by**

- **E2 Mode latency** (5 sec., appendix p. 662)
  - Run: `make fig3.pdf`
  - Expected result, as stated: “You can see the results in fig3.pdf. In most machines the time to run the function will vary with processor modes, but on some there is little difference. The point here is that there is room for a virtine compiler to leverage hardware knowledge to optimize code generated for virtine context.”

**Evidence in the paper**

- Figure 3, §4.2, p. 648 (cited by the claim; produced by E2): Latency to run a function in the three classic operating modes on x86. Note the use of a false origin to highlight relative differences.

**Verification**

- [ ] Quoted claim matches the appendix (p. 661)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### Virtines C3 · Sub-millisecond server

Appendix p. 661

> A runtime system that boots a basic server in a minimal execution environment can achieve response times <1ms, even without optimizations. We show this in experiment (E3) in Section 4.2 of the paper, whose results are shown in Figure 4.

**Tested by**

- **E3 Echo server** (5 sec., appendix p. 662)
  - Run: `make fig4.pdf`
  - Expected result, as stated: “You can see the results in fig4.pdf. You should see that the time to get an HTTP response should be somewhere between 100K and 500K cycles.”

**Evidence in the paper**

- Figure 4, §4.2, p. 648 (cited by the claim; produced by E3): Latency for echo server startup milestones in protected mode (no paging).

**Points to check** (from the claim map's findings)

- Note V-6 (C3, E3): C3 is stated in milliseconds; E3's pass range is stated in cycles (100K–500K), with no conversion for the evaluator's CPU. See p. 662.

**Verification**

- [ ] Quoted claim matches the appendix (p. 661)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### Virtines C4 · Hardware limit

Appendix p. 661

> Virtual context creation latencies with Wasp approach the hardware limit of the vmrun/vmcall instruction by employing optimizations. We show this in experiment (E4) in Section 5.2 of the paper (Figure 8). Note that we see Figure 2 as a subset of the results in Figure 8, so we elide it in the artifact.

**Tested by**

- **E4 Context creation** (5 sec., appendix p. 662)
  - Run: `make fig8.pdf`
  - Expected result, as stated: “You can see the results in fig8.pdf. You should see that the “Wasp+C” and “Wasp+CA” bars appear relatively close to the vmrun bar and outperform pthreads.”

**Evidence in the paper**

- Figure 8, §5.2, p. 651 (cited by the claim; produced by E4): Creation latencies for execution contexts on modern AMD and Intel platforms, including Wasp virtines and SGX where available. Note the log scale on the horizontal axis.

**Points to check** (from the claim map's findings)

- Warning V-5 (E4, F8): Half of Figure 8 is measured on an SGX-enabled Intel laptop, but A.2.2 lists only x64 with SVM or VT-x. See p. 650.

**Verification**

- [ ] Quoted claim matches the appendix (p. 661)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### Virtines C5 · Amortization

Appendix p. 661

> Virtine creation overheads can be amortized with roughly 100μs of work. In finer-grained scenarios, snapshotting can reduce overheads significantly, pushing the amortization point down by about 10×. We show this in experiment (E5) in Section 6.1 of the paper (Figure 11).

**Tested by**

- **E5 Virtine overheads** (30 sec., appendix p. 662)
  - Run: `make fig11.pdf`
  - Expected result, as stated: “You can see the results in fig11.pdf. You should see the bars even out in the 100μs range, indicating that 100μs of computation are necessary to amortize creation overheads. Snapshotting should significantly improve call latency for smaller image sizes.”

**Evidence in the paper**

- Figure 11, §6.1, p. 652 (cited by the claim; produced by E5): Latency of virtines as computational intensity increases. Note the log scale on the vertical axis.

**Points to check** (from the claim map's findings)

- Warning V-2 (C5, F11): The “about 10×” snapshotting gain in C5 does not appear in §6.1, which reports 2.5×. See pp. 652, 661.

**Verification**

- [ ] Quoted claim matches the appendix (p. 661)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### Virtines C6 · Image size

Appendix p. 661

> Once virtine image size reaches around 2MB, start-up latency becomes bottlenecked by memory bandwidth. We show this in experiment (E6) in Section 6.2 of the paper (Figure 12).

**Tested by**

- **E6 Image size impact** (3 sec., appendix p. 662)
  - Run: `make fig12.pdf`
  - Expected result, as stated: “You can see the results in fig12.pdf. You should see a knee in the curve somewhere around 1-2MB. This is where virtine creation is becoming memory bandwidth bound. Where exactly the knee occurs depends on the memory copy bandwidth of the machine.”

**Evidence in the paper**

- Figure 12, §6.2, p. 652 (cited by the claim; produced by E6): Impact of image size on start-up latency.

**Verification**

- [ ] Quoted claim matches the appendix (p. 661)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### Virtines C7 · HTTP throughput

Appendix p. 661

> An HTTP server using our virtine compiler extensions experiences a less than 20% drop in throughput relative to a native environment. We show this in experiment (E7) in Section 6.3 of the paper (Figure 13).

**Tested by**

- **E7 HTTP server** (1 min., appendix p. 662)
  - Run: `make fig13_lat.pdf`, `make fig13_tput.pdf`
  - Expected result, as stated: “You can see the results in fig13_lat.pdf and fig13_tput.pdf. Expect to see a little more than 2× increase in latency and 2× drop in throughput relative to native. Snapshotting may actually reduce performance on this experiment on machines with limited memory bandwidth. Most of the performance drop is caused by hypercall interactions.”

**Evidence in the paper**

- Figure 13, §6.3, p. 653 (cited by the claim; produced by E7): Mean response latency (a) and harmonic mean of throughput (b) for a simple HTTP server written in C, with each request handled natively and in a virtine (with and without snapshotting).

**Points to check** (from the claim map's findings)

- Critical V-1 (C7, E7, F13): The claim promises a throughput drop under 20%; the experiment tells evaluators to expect a 2× drop. See pp. 653, 661, 662.

**Verification**

- [ ] Quoted claim matches the appendix (p. 661)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### Virtines C8 · JavaScript engine

Appendix p. 661

> Virtines can be integrated with an off-the-shelf Javascript engine, with acceptable (< 1.5×) slow-downs (∼2×). Snapshotting improves performance when environment setup in the virtual context is non-trival. We show this in experiment (E8) in Section 6.5 of the paper (Figure 14).

**Tested by**

- **E8 Javascript virtines** (3 sec., appendix p. 662)
  - Run: `make fig14.pdf`
  - Expected result, as stated: “You can see the results in fig14.pdf. You should see that snapshotting has a real effect given the amount of runtime initialization that takes place in the Duktape JavaScript engine. The slowdown for virtines without optimizations (the leftmost bar) should be in the 1.5–2× range.”

**Evidence in the paper**

- Figure 14, §6.5, p. 654 (cited by the claim; produced by E8): Slowdown of JavaScript virtines relative to native. The baseline latency is 419μs.

**Points to check** (from the claim map's findings)

- Warning V-3 (C8, E8, F14): C8 gives two slowdown bounds at once (< 1.5× and ∼2×); E8 expects 1.5–2×; Figure 14 labels the unoptimized bar 543μs against a 419μs baseline. See pp. 654, 661, 662.

**Verification**

- [ ] Quoted claim matches the appendix (p. 661)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:


---

## SafePM

**SafePM: A Sanitizer for Persistent Memory**  
Kartal Kaan Bozdoğan, Dimitrios Stavrakakis, Shady Issa, Pramod Bhatotia  
EuroSys 2022 · paper DOI `10.1145/3492321.3519574` · artifact DOI `10.5281/zenodo.6338745` · appendix pp. 523–524

Paper-level points to check:

- [ ] Table 3 (p. 517) is a result in the paper that no claim's experiment reproduces. Confirm, or note which claim it belongs to.
- [ ] Table 4 (p. 517) is a result in the paper that no claim's experiment reproduces. Confirm, or note which claim it belongs to.
- [ ] Note S-9: Set-up makes the persistent-memory mount world-writable and clones the default branch without naming the evaluated ref.
- [ ] Note S-10: DRAM emulation via /dev/shm is offered as a fallback without saying how performance results should then be judged.

### SafePM C1 · Performance

Appendix p. 523

> SafePM provides comprehensive memory safety, both temporal and spatial, while incurring reasonable performance overheads. This is proven by the experiments (E1 & E2) described in Section 6.2 whose results are illustrated in Figure 3, Figure 4, Figure 5 and Figure 6. These overheads can be further reduced via SafePM’s partial coverage approach as shown in Figure 7.

**Tested by**

- **E1 pmembench** (5 human-minutes + 2 compute-hours, appendix p. 524)
  - Run: `./run_pmembench.sh /mnt/pmem0`, `./figure_3.sh`, `./figure_5.sh`, `./figure_6.sh`, `./figure_7.sh`
  - Expected result: *not stated in the appendix.*
- **E2 pmemkv** (5 human-minutes + 6 compute-hours, appendix p. 524)
  - Run: `./run_pmemkv.sh /mnt/pmem0`, `./figure_4.sh`
  - Expected result: *not stated in the appendix.*

**Evidence in the paper**

- Figure 3, §6.2, p. 515 (cited by the claim; produced by E1): Performance overheads of persistent indices for PMDK w/ ASan, SafePM w/o ASan and SafePM versions.
- Figure 4, §6.2, p. 516 (cited by the claim; produced by E2): Performance overheads w.r.t. to native PDMK of pmemkv under different workloads and thread count.
- Figure 5, §6.2, p. 516 (cited by the claim; produced by E1): Performance overhead of SafePM’s wrappers for selected memory operations across different object sizes.
- Figure 6, §6.2, p. 517 (cited by the claim; produced by E1): Performance overheads for creating and opening pool of various sizes.
- Figure 7, §6.6, p. 518 (cited by the claim; produced by E1): Performance overheads of persistent hashmap index with varying percentage of unsafe PM objects.

**Points to check** (from the claim map's findings)

- Warning S-2 (E1, E2): No experiment states the values or tolerances an evaluator should see; [Results] only says where outputs are written. See p. 524.
- Warning S-3 (C1, F4): The key-value store slowdown differs between the introduction (1.20–2.62×) and §6.2 (1.20–2.55×). See pp. 507, 516.
- Warning S-5 (E1, F6): Figure 6 creates pools of up to 128 GB, but the hardware requirement asks for at least 64 GB of persistent memory. See pp. 517, 523.

**Verification**

- [ ] Quoted claim matches the appendix (p. 523)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### SafePM C2 · Efficiency

Appendix p. 523

> SafePM offers the same memory safety guarantees for persistent memory as ASan provides for volatile memory. This is proven by experiment (E3) described in Section 6.4 whose results are reported in Table 5.

**Tested by**

- **E3 RIPE** (5 human-minutes + 2.5 compute-hours, appendix p. 524)
  - Run: `./run_ripe.sh /mnt/pmem0`, `./table_4.sh`
  - Expected result, as stated: “The following script prints in the standard output the RIPE benchmark results in a table format similar to Table 5 in the paper.”

**Evidence in the paper**

- Table 5, §6.4, p. 518 (cited by the claim; produced by E3): Number of RIPE attacks that always, sometimes or never succeed with different protection mechanisms.

**Points to check** (from the claim map's findings)

- Warning S-2 (E3): No experiment states the values or tolerances an evaluator should see; [Results] only says where outputs are written. See p. 524.
- Note S-6 (E3, T5): The script that prints Table 5 is named table_4.sh. See p. 524.
- Note S-7 (C2): C2 is labelled “Efficiency”, but the section it cites is titled “Effectiveness” and measures attack prevention, not cost. See p. 518.

**Verification**

- [ ] Quoted claim matches the appendix (p. 523)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### SafePM C3 · Crash consistency

Appendix p. 523

> SafePM preserves the crash consistency property for both the PM residing data and its memory safety metadata. This is proven by the experiment (E4) described in Section 6.5.

**Tested by**

- **E4 Crash consistency check** (5 human-minutes + 1.5 compute-hours, appendix p. 524)
  - Run: `./run_crash_consistency.sh /mnt/pmem0`, `./valgrind_summary.sh`
  - Expected result, as stated: “This script prints in the standard output the valgrind summaries to prove our claims in Section 6.5.”

**Evidence in the paper**

- §6.5 Crash Consistency, §6.5, p. 518 (cited by the claim; produced by E4): pmemcheck and memcheck run over the persistent indices and PM operations benchmarks; “neither pmemcheck nor memcheck report any error.”

**Points to check** (from the claim map's findings)

- Warning S-2 (E4): No experiment states the values or tolerances an evaluator should see; [Results] only says where outputs are written. See p. 524.
- Note S-8 (C3, E4): The crash-consistency check runs with ASan disabled, so it exercises SafePM's wrappers without the instrumentation used elsewhere. See p. 515.

**Verification**

- [ ] Quoted claim matches the appendix (p. 523)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### SafePM C4 · Bug discovery

Appendix p. 523

> SafePM has been used to uncover two new bugs in the PMDK software. These can be reproduced by the experiment (E5) described in Section 6.7.

**Tested by**

- **E5 Bug reproduction** (5 human-minutes + 10 compute-minutes, appendix p. 524)
  - Run: `./run_reproduce_bugs.sh /mnt/pmem0`
  - Expected result, as stated: “The executed script reproduces the bugs that SafePM discovered in PMDK. It reports the bugs on standard output with the appropriate error messages (error message report from ASan for the first bug and a failed assertion for an invalid free for the second one).”

**Evidence in the paper**

- §6.7 Discovered Bugs and Anomalies, §6.7, p. 518 (cited by the claim; produced by E5): An off-by-one overflow in PMDK 1.9.2's btree example and invalid frees in the pmembench transactional operations benchmark.

**Points to check** (from the claim map's findings)

- Warning S-4 (C4, S6.7): The two bug reports that back C4 are cited as GitHub issues whose URLs were never filled in. See p. 520.

**Verification**

- [ ] Quoted claim matches the appendix (p. 523)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:


---

## VMSH

**VMSH: Hypervisor-agnostic Guest Overlays for VMs**  
Jörg Thalheim, Peter Okelmann, Harshavardhan Unnibhavi, Redha Gouicem, Pramod Bhatotia  
EuroSys 2022 · paper DOI `10.1145/3492321.3519589` · artifact DOI `10.5281/zenodo.6337102` · appendix pp. 695–696

Paper-level points to check:

- [ ] Note M-8: The appendix has no A.5 Notes on Reusability section.

### VMSH C1 · Generality

Appendix p. 695

> VMSH supports a wide range of KVM-based hypervisors and guest kernel versions (see Section 6.2) listed in Table 1. This claim is confirmed by the unit tests of experiments (E2) and (E3).

**Tested by**

- **E2 Generality, hypervisors** (5min, appendix p. 696)
  - Run: `python ./tests/reproduce.py`
  - Expected result: *not stated in the appendix.*
- **E3 Generality, kernels** (5min, appendix p. 696)
  - Run: `python ./tests/reproduce.py`
  - Expected result: *not stated in the appendix.*

**Evidence in the paper**

- Table 1, §6.2, p. 686 (cited by the claim; produced by E2, E3): Hypervisor and kernel support.

**Points to check** (from the claim map's findings)

- Warning M-2 (E2, E3): No experiment states an expected outcome, output location or tolerance; all ten run through one script. See p. 686.
- Warning M-3 (C1, E2, T1): Firecracker support in Table 1 depends on disabling its seccomp filter, a step the appendix never mentions. See p. 687.

**Verification**

- [ ] Quoted claim matches the appendix (p. 695)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### VMSH C2 · Performance

Appendix p. 695

> Our main goal is to not affect the performance of applications running in a guest to which VMSH is connected. The performance of attached tools and services is secondary, but they must be usable. We claim that attached tools running through VMSH are on average 1.5× slower (see Figure 5, Section 6.3). The VM and devices not connected to VMSH experience no slowdown (see Figure 6, Section 6.3). Our performance claims are confirmed by the benchmarks and graphs generated by the experiments (E4-6).

**Tested by**

- **E4 Phoronix vs. qemu-blk** (~5h, appendix p. 696)
  - Run: `python ./tests/reproduce.py`
  - Expected result: *not stated in the appendix.*
- **E5 fio configurations** (~2h, appendix p. 696)
  - Run: `python ./tests/reproduce.py`
  - Expected result: *not stated in the appendix.*
- **E6 Console responsiveness** (5min, appendix p. 696)
  - Run: `python ./tests/reproduce.py`
  - Expected result: *not stated in the appendix.*

**Evidence in the paper**

- Figure 5, §6.3, p. 687 (cited by the claim; produced by E4): Relative performance of vmsh-blk for the Phoronix Test Suite compared to qemu-blk.
- Figure 6, §6.3, p. 688 (cited by the claim; produced by E5): fio with different configurations featuring qemu-blk and vmsh-blk with direct IO, and file IO with qemu-9p.
- Figure 7, §6.3, p. 689 (produced by E6): VMSH-console responsiveness compared to SSH.

**Points to check** (from the claim map's findings)

- Critical M-1 (C2, E5, F6): “No slowdown” for devices not connected to VMSH holds only with the ioregionfd kernel patch, which the appendix calls optional. See pp. 678, 688, 695.
- Warning M-2 (E4, E5, E6): No experiment states an expected outcome, output location or tolerance; all ten run through one script. See p. 686.
- Warning M-7 (E4, E5): Disk measurements reset and reformat a dedicated NVMe drive, but the appendix does not name the device or how to configure it. See p. 695.

**Verification**

- [ ] Quoted claim matches the appendix (p. 695)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:

### VMSH C3 · Functionality

Appendix p. 695

> VMSH has a correct and functional implementation. We evaluate its robustness in Section 6.1 (E1), measure the potential of VMSH to reduce the size of boot images in Section 6.4 (E7) and test the use-cases from Section 6.5 in (E8-10).

**Tested by**

- **E1 Robustness (xfstests)** (~2h, appendix p. 696)
  - Run: `python ./tests/reproduce.py`
  - Expected result: *not stated in the appendix.*
- **E7 VM size reduction** (1h with Gigabit Ethernet, appendix p. 696)
  - Run: `python ./tests/reproduce.py`
  - Expected result: *not stated in the appendix.*
- **E8 Serverless debug shell** (2min, appendix p. 696) — interactive
  - Expected result: *not stated in the appendix.*
- **E9 VM rescue system** (1min, appendix p. 696)
  - Run: `python ./tests/reproduce.py`
  - Expected result: *not stated in the appendix.*
- **E10 Package security scanner** (1min, appendix p. 696)
  - Run: `python ./tests/reproduce.py`
  - Expected result: *not stated in the appendix.*

**Evidence in the paper**

- §6.1 Robustness, §6.1, p. 686 (cited by the claim; produced by E1): xfstests “quick” group on vmsh-blk vs. qemu-blk: “Out of the 619 tests, all succeed natively. For both qemu-blk and vmsh-blk, three tests (0.5%) fail.”
- Figure 8, §6.4, p. 689 (cited by the claim; produced by E7): VM size reduction for the top-40 Docker images (average reduction: 60%).
- §6.5 Use-case #1, §6.5, p. 690 (cited by the claim; produced by E8): Serverless debug shell: VMSH integrated into vHive to attach an interactive shell to a faulty lambda's Firecracker VM.
- §6.5 Use-case #2, §6.5, p. 690 (cited by the claim; produced by E9): VM rescue system: an agent-less recovery image containing chpasswd, attached while the VM is running.
- §6.5 Use-case #3, §6.5, p. 690 (cited by the claim; produced by E10): Package security scanner: checks installed packages in Alpine Linux VMs against a vulnerability database.

**Points to check** (from the claim map's findings)

- Warning M-2 (E1, E7, E8, E9, E10): No experiment states an expected outcome, output location or tolerance; all ten run through one script. See p. 686.
- Warning M-4 (E7, F8): §6.4 says every image shrinks by at least 50%, then says three images shrink by less than 10%. See p. 689.
- Warning M-5 (E7, F8): E7 rebuilds its dataset from the current top-40 Docker Hub images, which change over time; no frozen image list is named. See p. 689.
- Warning M-6 (E8, S6.5-1): E8 is interactive and needs a vHive instance on NixOS; set-up defers to machines the authors provided. See p. 695.

**Verification**

- [ ] Quoted claim matches the appendix (p. 695)
- [ ] Linked experiments and evidence match what the appendix names
- Verdict (tick one):
  - [ ] Supported
  - [ ] Partly supported
  - [ ] Unsupported
  - [ ] Can't verify
- Pages checked:
- Reason:
