# Claim–evidence map: SafePM: A Sanitizer for Persistent Memory

Paper: 10.1145/3492321.3519574 (`appendix-paper-examples/3492321.3519574.pdf`)  Artifact: Zenodo 10.5281/zenodo.6338745, unpacked as `zenodo-extracted/TUM-DSE-safepm-9197f68` (GitHub `TUM-DSE/safepm`, branch `artifact_evaluation`)  Appendix: in-paper §A

Reviewed 2026-09-15 with skill `claim-evidence-map` on top of `claim_evidence.py` v0.2. Static inspection only; nothing was executed (needs Optane PM or `/dev/shm` emulation, Docker, ~12 compute-hours).

## Appendix claims

| Claim | Verbatim text (trimmed) | Experiments | Paper location | Evidence in A | Verdict |
|---|---|---|---|---|---|
| C1 | "Performance: SafePM provides comprehensive memory safety, both temporal and spatial, while incurring reasonable performance overheads. … Figure 3, Figure 4, Figure 5 and Figure 6. These overheads can be further reduced via SafePM's partial coverage approach as shown in Figure 7." | E1, E2 | §6.2 (Fig 3–6), §6.6 (Fig 7) | `artifact_evaluation/run_pmembench.sh`, `run_pmemkv.sh` → `benchmarks/{pmembench,pmemkv}/results`; `figure_{3,4,5,6,7}.sh` → `plot_utils/generate_plots.py` → `plots/figure{3..7}.pdf` | ⚠ Chain complete and figure numbers match the camera-ready paper. Scripts plot the reproduced numbers only; no comparison against the paper's values is shipped. C1 conflates a safety claim ("comprehensive memory safety") with the performance experiments; safety itself is covered by E3. Fig 7 is §6.6, not §6.2 as the claim implies. |
| C2 | "Efficiency: SafePM offers the same memory safety guarantees for persistent memory as ASan provides for volatile memory. … Table 5." | E3 | §6.4, Table 5 ("Number of RIPE attacks that always, sometimes …") | `run_ripe.sh` → `benchmarks/ripe/run-variants.sh` → `benchmarks/ripe/results/*`; printed by `table_4.sh` | ⚠ Traceable. Two mismatches: (1) label "Efficiency" vs. content (a safety-equivalence claim); (2) the printing script is named `table_4.sh` and the appendix says it prints a table "similar to Table 5" — in the camera-ready paper Table 4 is space overhead, Table 5 is RIPE. Numbering drift between artifact and paper. `table_4.sh` is only introduced in the A.4.2 preamble, not under E3. |
| C3 | "Crash consistency: SafePM preserves the crash consistency property for both the PM residing data and its memory safety metadata. … (E4) described in Section 6.5." | E4 | §6.5 (no figure/table) | `run_crash_consistency.sh` → `benchmarks/crash_consistency/results`; `valgrind_summary.sh` prints memcheck/pmemcheck summaries | ⚠ Traceable. Evidence is a pass/fail summary from valgrind (memcheck + pmemcheck); the appendix states no expected output or number to compare against ("to prove our claims in Section 6.5"). Reviewer must read §6.5 to know what a passing run looks like. |
| C4 | "Bug discovery: SafePM has been used to uncover two new bugs in the PMDK software. These can be reproduced by the experiment (E5) described in Section 6.7." | E5 | §6.7 (bugs [11], [12]: `btree_map.c` off-by-one memmove; missing `nestings` setting in pmembench config) | `artifact_evaluation/reproduce_bugs.sh` → `benchmarks/bugs/safepm_bugs.sh` | ⚠ Appendix command `./run_reproduce_bugs.sh` does not exist; the script is `reproduce_bugs.sh` (structural check flags it). Expected output described qualitatively (ASan report; failed assertion on invalid free) and matches §6.7. |

## Claims made in the paper but not in the appendix

| # | Verbatim sentence | Location | Why it matters | Evidence in A (if any) |
|---|---|---|---|---|
| P1 | "The persistent shadow memory always occupies one eighth of the pool which corresponds to an overhead of 12.5%." (Table 4, space overhead) | §6.3 | Quantitative space-overhead claim; §6.3 is not referenced by any appendix claim or experiment. | Not found. No script names Table 4's content (`table_4.sh` prints RIPE). |
| P2 | "Table 3 presents the average time of the recovery process with various log sizes" (recovery time in ms) | §6.5 "Recovery time" | Quantitative; not covered by E4, which checks valgrind summaries only. | Not found in `artifact_evaluation/`. Looked in `benchmarks/` for a recovery microbenchmark: none named. |
| P3 | "e.g., 1.20 − 2.62× slowdown for the KV store" | Abstract | Headline number; the appendix gives no expected values for E1/E2. | E2 produces Figure 4 data but nothing compares against 1.20–2.62×. |
| P4 | "SafePM is 1.68-2.00×, 1.16-1.50× and 1.68-1.87× slower than the native PMDK for the insert, get and remove operations" | §6.2 | Same as P3 for pmembench. | E1 (Fig 3) data; no reference values in artifact. |

## Experiments without a claim

None. All E1–E5 are cited (structural check). The A.4.2 preamble additionally introduces `run_all.sh`, `safepm_figures.sh`, `table_4.sh`, `test.sh` as shared convenience entry points.

## Chain audit notes

- E1/E2: `run_pmembench.sh` and `run_pmemkv.sh` take the PM mount path as argument (no hardcoded `/mnt/pmem0` in scripts; the appendix passes it). Each builds Docker images per variant (`asan`, `pmdk`, `safepm`, `wrappers_only`). `figure_5.sh` imports results via `plot_utils/import_pmembench.sh`, plots with `generate_plots.py` and renames the output to `plots/figure5.pdf` — this is where the artifact-to-paper figure numbering is fixed, and it is consistent with the camera-ready PDF for Figures 3–7.
- E3: `run_ripe.sh` runs `benchmarks/ripe/run-variants.sh`; `table_4.sh` parses `OK:` lines into Always/Sometimes/Never columns, i.e. the same three columns as Table 5. Content matches; only the name/number is off.
- E4: `[Execution]` text is broken into one word per line in the PDF text layer ("This / automated / script / redirects"); the parser still captured the command.
- E5: filename mismatch, see C4.
- Hardware gating: all experiments require a DAX-mounted PM device (A.2.2 lists Optane DC); the appendix does not mention `/dev/shm` emulation, although the README's Docker set-up may allow it — not verified.

## Summary

4 claims: 0 ✔, 4 ⚠, 0 ❌. 4 additionally claimed (Table 3 recovery time, Table 4 space overhead, headline slowdown ranges). Top issues:

- Figure/table numbering drift: `table_4.sh` prints Table 5's content.
- C2 label ("Efficiency") does not describe its content (safety equivalence with ASan).
- E5 names a script that does not exist (`run_reproduce_bugs.sh` vs `reproduce_bugs.sh`).
- No expected numbers or gold data are shipped for E1/E2; results can be regenerated but not compared without the paper.
- §6.3 (space overhead) and the recovery-time table are outside the artifact's stated scope.
