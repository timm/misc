# Review rubric for claim maps

Findings describe what an artifact evaluator would run into when following the appendix to check the paper's claims. They are not a review of the research itself.

## Severity

| Severity | Use when | Example |
|---|---|---|
| `critical` | Following the appendix as written would lead an evaluator to a different verdict than the claim states: the claim contradicts its own experiment's expected result, or holds only under a condition the appendix calls optional. | Claim: "< 20% drop"; experiment: "expect a 2× drop". |
| `warning` | A claim cannot be checked as stated, or is only weakly checkable: a result without an experiment, no expected values, a hardware or software need the appendix omits, an unfilled citation, a dataset that drifts over time. | Figure produced on SGX hardware the requirements never mention. |
| `note` | Hygiene that slows evaluators without blocking them: naming mismatches, open-ended versions, units that need conversion, an absent optional section. | `table_4.sh` prints Table 5. |
| `strength` | A practice worth reusing in other appendices. | Gold reference data shipped next to the scripts. |

## Categories

| Slug | Meaning |
|---|---|
| `contradiction` | Claim, expected result and paper text disagree. |
| `unsupported-claim` | A number or statement in the claim has no support in the paper body or in its cited evidence. |
| `paper-inconsistency` | The paper contradicts itself in a way that changes what an evaluator should expect. |
| `coverage-gap` | A result presented as evidence in the paper has no claim or experiment. |
| `missing-expectation` | No expected values, tolerances or units an evaluator can compare against. |
| `missing-requirement` | Hardware, software, data, configuration or access needed but not listed. |
| `scope` | The experiment checks a narrower condition than the claim states. |
| `naming` | Script, file, figure or section names that do not match. |
| `pinning` | Versions, commits or refs left open. |
| `dataset-drift` | Inputs fetched live that will change over time. |
| `destructive-step` | Steps that reformat, wipe or reconfigure the evaluator's machine without precise instructions. |
| `security-smell` | Set-up that weakens the host (world-writable mounts, disabled sandboxes) without saying why. |
| `structure` | Template sections absent or merged. |
| `strength` | Use with severity `strength`. |

## Checks to run per claim

1. **Numbers.** Every number in the claim appears in the paper body or a cited table, with the same value and condition (variant, workload, hardware).
2. **Conditions.** Qualifiers in the paper ("with snapshotting", "using the ioregionfd implementation") are carried into the claim, or the claim is flagged.
3. **Expectation.** The experiment's expected result would confirm the claim: same direction, compatible tolerance, same units or a stated conversion.
4. **Evidence.** Every figure or table the claim cites is produced by one of its experiments; anything elided is justified in the appendix.
5. **Requirements.** Everything each experiment needs (special hardware, patched kernels, network access, external services, interactive steps) is stated in A.2/A.3.
6. **Coverage.** Every result-bearing figure, table and section in the evaluation is reached by an experiment, elided with a reason, or recorded as a gap.
7. **Traceability.** Citations that back a claim (bug reports, datasets, project pages) resolve to something concrete.

## Writing findings

- Summary: one sentence naming the mismatch and both sides of it.
- Detail: the consequence for the evaluator, or what remains uncertain.
- Citations: the shortest exact quote that proves each side, with its printed page.
- Do not stack several unrelated problems into one finding; do merge the same problem appearing in the claim and the abstract.
