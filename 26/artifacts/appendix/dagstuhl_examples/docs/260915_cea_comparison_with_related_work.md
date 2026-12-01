# CEA: differences from related work and potential contribution

## Main distinction

**CEA currently adds a review procedure and reporting levels to established ideas. Its conceptual novelty is limited and unproven.**

The intended contribution is practical: help a reviewer identify what is explicit, what is missing, and what to examine next.

## Comparison with the closest work

| Related work | What it already provides | What CEA may add |
|---|---|---|
| **Micropublications** | Claims, attribution, data, methods, support, and challenges. Explicit progression from minimal statements to detailed arguments. | Four defined checkpoints for reviewing paper–artifact links. Progressive detail itself is **not new**. [Source](https://pmc.ncbi.nlm.nih.gov/articles/PMC4530550/) |
| **SEE/RDO** | Claims, what they concern, sources, assumptions, and layers of interpretation. Detail can increase as needed. | A small checklist that makes constructs, measures, units, transformations, and result locations explicit requirements. These details could be represented within SEE. [Source](https://link.springer.com/article/10.1186/2041-1480-5-S1-S1) |
| **Nomological networks** | Relations among constructs, observations, and other constructs. A foundation for explaining what a construct means and assessing its measurement. | A procedure for tracing one published claim to particular files and results. CEA supplies no new theory of measurement. [Source](https://conservancy.umn.edu/server/api/core/bitstreams/1531d762-af5a-4515-95f3-90c01ac994be/content) |
| **Evidence-Centered Design** | Connects the properties of interest, observations, tasks, and reasoning used to interpret evidence. | Adapts this concern to reviewing existing research papers and artifacts. The construct-to-observation bridge is already central to ECD. [Source](https://cresst.org/publication/a-brief-introduction-to-evidence-centered-design/) |
| **Estimand framework** | Separates the target quantity, its connection to observable quantities under assumptions, and its estimation. | Adds source quotations, file locations, and review status around that quantitative argument. The estimand framework gives more precise guidance for defining quantitative targets. [Source](https://rebeccajohnson.io/files/asr_estimands_pdf.pdf) |
| **Toulmin and assurance cases/GSN** | Organize claims, evidence, reasoning, assumptions, and objections. | Applies selected requirements to research claims and assigns reporting levels. CEA4’s reasoning requirements largely reuse these ideas. [Toulmin chapter](https://www.cambridge.org/core/books/abs/uses-of-argument/layout-of-arguments/0CF09834F2802518330E754858CC0655); [OntoGSN](https://arxiv.org/abs/2506.11023v1) |
| **PROV and FAIRSCAPE** | Describe computational origins; FAIRSCAPE also provides evidence graphs linking results, data, software, and computations. | Asks whether those resources and results address the paper’s intended constructs and claim. CEA offers no replacement for their provenance infrastructure. [Source](https://pmc.ncbi.nlm.nih.gov/articles/PMC8760356/) |

These comparisons identify a possible practical contribution. They do not establish that no prior method uses a similar checklist or progression.

## What CEA could contribute

The proposed addition is the **combination of three practical features**:

1. **Minimum requirements at each checkpoint.** A reviewer can report: “The claim is defined, but the measurement-to-file link is missing.”
2. **A required measurement and artifact bridge.** For example: **coding frequency → chosen measure → commit records → developer-level aggregation → reported comparison.** Existing frameworks can express this. CEA makes checking it mandatory for CEA3.
3. **Separate reporting of detail and evidence strength.** A complete trace can expose an invalid argument. CEA records both facts without turning detail into a quality score. This distinction is useful, but we should not claim it as a new principle.

**CEA could therefore be implemented as a review checklist over Micropublications or SEE. A new ontology is not required.**

## What remains to be demonstrated

The four-level ordering is a design choice. Claims may have explicit reasoning but poor file links. A cumulative level hides some of this unevenness, even with the separate records.

Before adopting the levels, compare:

- The same checklist **with and without levels**.
- CEA against a simple Micropublications- or SEE-based review template.
- Review time, agreement, and detection of missing or incorrect links.

If levels add no benefit, keep the checklist and remove them.

**Defensible positioning:** CEA is a proposed method for reviewing how explicitly software-engineering papers connect claims to artifact evidence. Its value must come from clearer, faster, or more reliable review—not merely from new names for existing concepts.

## Related documents

- [Short CEA summary](260915_claim_evidence_articulation_summary.md)
- [Literature synthesis and detailed proposal](related_work/2026-09-15_literature_synthesis_and_model_proposal.md)
- [Downloaded papers and access details](related_work/download_manifest.md)
