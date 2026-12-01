# Claim–Evidence Alignment (CEA)

## Purpose

Use CEA to assess whether evidence supports a paper’s core scientific claims, within their stated conditions and limits.

**A core scientific claim is a statement that presents a main result or asserts a key research contribution of the paper.**

Papers can articulate their claims clearly but leave the connections to measurements, code, results, and reasoning unclear.

**Alignment is the goal. Mapping is the method.** Keep three parts separate:

| Part | Meaning |
|---|---|
| **Analysis steps** | What the reviewer does to examine a claim and its evidence. |
| **Mapping level reached** | How far the reviewer could trace and document the required connections. |
| **Alignment assessment** | Whether the evidence supports the intended claim, with reasons and limits. |

CEA is a working framework. A high mapping level does not mean strong evidence or high research quality.

## Select the core claims

List the paper’s main results and key contributions. Select the claims on which they depend. Use this question:

> If this statement were false or unsupported, would a main result or key contribution fail or need substantial revision?

Record the reason for each selection. Selection occurs before the four analysis steps. It is not an extra mapping level.

Do not start with background facts, routine method descriptions, or minor observations. Include them in the trace when a core claim depends on them.

Split a statement when its parts need different evidence. For example, “Tool X is new and detects more faults” needs two checks. A literature comparison can assess novelty. An evaluation can assess fault detection.

## Analysis steps and mapping levels

Apply the steps to one claim at a time. State which evidence the review covers.

| Analysis step | Requirements for the corresponding mapping level |
|---|---|
| **1. Locate the claim** | **M1: Claim located.** Copy the exact statement. Record the paper version and statement location. State why you selected it. |
| **2. Define the claim** | **M2: Claim defined.** Define the properties and relationship. Identify the people or things concerned. State the conditions, time period, and limits. Record any assertion of novelty or wider application. |
| **3. Trace the evidence** | **M3: Evidence linked.** Connect each empirical property to its measure and observations. Show how processing and analysis produce the result. Identify the source files, versions, and result locations. |
| **4. Examine the reasoning** | **M4: Reasoning explicit.** Document why the result is used to support or challenge the claim. State the assumptions, uncertainty, and limits. Identify important objections and the argument’s response to them. |

Each mapping level includes the requirements of the previous levels. Assign the highest level for which all requirements are met. If M1 is not met, record “claim not yet located.”

**Completing an analysis step does not establish its mapping level.** A reviewer can inspect the files and find a required link missing. Record such gaps and any later work completed. Do not fill gaps with unstated assumptions.

Keep intermediate results and supporting statements in the trace. M3 does not require a successful repeat of the analysis. M4 does not require the reviewer to accept the argument.

A claim can reach M4 without a causal explanation if it does not assert a cause. For a causal claim, document the causal reasoning and assumptions. Assess their adequacy separately.

## Alignment assessment

Examine whether the measures, observations, analysis, results, and reasoning address the claim as stated. Check the people or things studied, comparisons, conditions, and limits.

Report a conclusion with reasons:

- **Supports the claim as stated:** Explain the support and its limits.
- **Supports a narrower claim:** State which part is supported and give the narrower wording.
- **Insufficient support:** Identify what is missing or inadequate.
- **Conflicting evidence:** Identify the conflict and which part of the claim it affects.

These conclusions are not levels on a single scale. Record checks that were not completed or remain unresolved. Missing access does not itself show that the evidence contradicts the claim.

Working software alone does not establish novelty or wider application. Successful execution does not establish that a measure represents the intended property.

## Separate records

Record the claim’s role and type, any theory or causal model, file access, and execution results. Distinguish author statements from reviewer additions and unresolved information.

For each core claim, report the mapping level, missing links, and alignment assessment. For the paper, report which core claims were reviewed. One complete trace does not establish coverage of all key contributions.

## Example

Claim: “Senior developers spend less time coding.”

Suppose the data, code, result, and authors’ reasoning can all be traced. The result shows fewer commits by senior developers.

**Mapping:** M4 can be reached if all required connections and assumptions are explicit.

**Alignment:** Commit counts do not directly measure coding time. Without a justified measurement relationship, the evidence does not support the broader claim. It may support a narrower claim about commit frequency.

## Pilot

Test CEA on a small set of papers. Check the time required and unclear rules. Test three tasks separately:

- **Selection:** Do independent reviewers identify the same core claims?
- **Mapping:** Given the same claim, do reviewers agree on the links, gaps, and mapping level?
- **Alignment:** Do reviewers agree on the assessment and its reasons?

Compare the same checklist with and without mapping levels. Revise unclear rules and repeat the test. A higher mapping level must not be treated as stronger alignment.

The focus on core claims does not itself establish novelty. CEA’s proposed value is a clear and reliable review procedure.

[Background literature and earlier proposal](related_work/2026-09-15_literature_synthesis_and_model_proposal.md). That earlier document uses “Articulation”; this description adopts “Alignment” and separates mapping levels from alignment assessments.
