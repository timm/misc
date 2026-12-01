# AIDatasets:Impact: Unlocking Causal Context from Software Traces

*Track: Impact (3 years, up to $2,000,000). Deadline: November 4, 2026.*

## Project Summary

Software engineering has vast public records — commits, pull requests, reviews, tests, builds, issues, releases, and vulnerabilities — that document what happened but were never designed to answer causal questions such as whether stronger review would have prevented a defect, which changes benefit most from added testing, or when AI assistance raises productivity without harming quality. The obstacle is not missing evidence but missing structure: higher-level development conditions such as release pressure or team workload leave observable traces scattered across many records, yet appear in no dataset as an analysis-ready variable. We propose CSW, a framework and pipeline that augments existing software datasets with *evidence-backed causal-context metadata*: measurable contextual variables, each released with its supporting traces, time interval, provenance, confidence, and documented causal assumptions. CSW begins from causal questions practitioners have already ranked as important, integrates evidence across Software Heritage, World of Code, GH Archive, BugSwarm, and OSV, recovers candidate latent context, validates or abstains, and then evaluates whether the recovered context measurably improves downstream causal analysis. CSW collects no de novo dataset; it makes the causal context already latent in existing software data explicit, testable, and reusable by both researchers and AI systems. Deliverables are an enhanced community dataset, a reproducible enhancement pipeline, and a benchmark suite for AI causal reasoning over software data.

---

## 1. Vision and Community Benefit

### 1.1 The scientific questions this enables

Many consequential software engineering decisions are causal: stakeholders want to know what will happen *if* they change a practice, tool, or policy. Recent work argues the field must move beyond co-occurring patterns toward intervention and counterfactual questions [1]. A systematic review found 86 studies applying causal reasoning to software quality assurance — growing interest, but concentrated in a narrow set of tasks [2]. Another review describes causal inference in software engineering as "recent" and "fragmented" [3].

Existing causal methods can estimate an effect *once* treatment, outcome, and relevant context are defined. The harder problem comes earlier: important development conditions may not exist as explicit variables, even when their observable signs are present across existing records.

**Central question:** Can the streams of evidence in existing software datasets be transformed into trustworthy causal-context metadata that supports reasoning about real project decisions?

CSW does not ask AI to hunt for arbitrary causal relationships. It starts from questions developers have already identified as important. Begel and Zimmermann collected 145 questions from software professionals and had a separate group rank their importance [4]; a replication at ING collected 171 questions and found concerns about code, testing, quality, and productivity persisted across organizational settings [5]. Within that body, the project focuses on one practical decision:

> How should developers use reviews, testing, and other quality checks on a code change to reduce later defects and rework, without incurring unnecessary cost, technical debt, or delay?

Three forms of causal question fall under this scope: (i) does a given practice help? (ii) for which changes does it help most? (iii) under what project conditions is it worth the cost? Code review and testing serve as the primary treatments; AI-assisted development is examined in projects where tool use can be reliably identified from available records. The unit of analysis is a code change or pull request, drawing on related evidence — developer discussion, review interaction, testing activity, project context — that may shape or explain outcomes including defects, rework, security weaknesses, and delivery time.

A candidate question enters the final portfolio only when: developers repeatedly raise it; it concerns quality, security, productivity, or maintenance; the treatment is an action a team can actually change; and treatment and outcome are measurable from existing datasets while relevant pre-treatment context is recoverable from available evidence or can be selectively augmented. The final portfolio and its causal assumptions will be reviewed by software engineering and causal-inference experts before dataset construction begins.

### 1.2 The data gap

Existing software datasets hold rich evidence about development conditions, but that evidence is spread across records and is rarely represented as an analysis-ready variable. Prior work notes that relevant software-development factors may remain unmeasured, available only through proxy evidence [6].

A project has no field named *release pressure*. Its records may nonetheless show unusual activity near a release; more night and weekend commits; shortened review cycles; high pre-release churn; urgent language in issue discussions; and compressed testing or CI activity. No single signal establishes release pressure. Together they may support a measurable development condition. The raw observations already exist; the higher-level context has never been organized into reusable metadata.

Our own prior work demonstrates the gap concretely. Studying duplicate pull request detection, we found an existing approach modeled pull requests with nine features drawn from descriptions, code changes, changed files, change locations, and issue references — but represented no temporal context [11]. The needed evidence, pull request creation timestamps, was already in GitHub. Making the interval between timestamps an explicit feature improved F1-score@1 by 14.36% and F1-score@5 by 11.93% over the baseline. The data also showed *why* the context mattered: duplicates cluster in time, while longer intervals let the project and its needs evolve, making duplication less likely. Useful context was already present in the traces; it simply had no analysis-ready form.

### 1.3 Why existing causal-SE resources are insufficient

Most causal SE studies begin *after* the question is chosen and the variables defined. A study of code coverage defines coverage as treatment and bug introduction as outcome, then builds a dataset for that analysis [7]. Galeras, among the closest causal SE benchmarks, supplies predefined treatments and confounders for three code-LLM tasks [8]. These are valuable, but they answer: *given a causal question and predefined variables, what is the effect?* None provides a reusable way to determine *which* important development conditions can be measured from the distributed evidence in existing software datasets.

CSW supplies that missing step. For a bounded set of practitioner questions, it tests which causal-context constructs are measurable from existing pre-treatment traces, and releases only measurements supported by multiple independent signals, scientific validation, provenance, and calibrated uncertainty.

### 1.4 Scientific boundary and recoverability

Strong correlation or predictive performance shows that traces carry information. It cannot establish what a pattern *means*, nor that it is a cause. Work on causal inference with proxy variables shows that observable proxies can inform about an unmeasured factor, but causal conclusions demand further assumptions and validation [9].

CSW therefore targets only project- or team-level conditions that: occur before treatment and outcome; are supported by at least two independent types of software evidence; behave consistently across time and projects; agree with known events or developer judgments; and improve the quality and stability of downstream causal analysis.

A construct is released as *evidence-backed causal-context metadata*, never as automatic causal truth. Each record carries its supporting traces, time interval, confidence, alternative interpretations, and validation results. CSW will not infer private intentions, personal psychological traits, or any factor without observable support.

### 1.5 Breadth of community and outreach

<!-- TODO(timm): needs your numbers/commitments before submission. Reviewers score
     "size, commitment, potential impact, breadth and outreach plan of the communities." -->

*Primary communities.* (a) Empirical software engineering and mining-software-repositories researchers (MSR, ICSE, FSE, ESEM; MSR data showcase as a distribution channel). (b) The causal inference methods community, for whom software traces offer an unusually large, longitudinal, natural-experiment-rich testbed. (c) AI/ML researchers building and evaluating causal reasoning in LLM agents, served by the benchmark deliverable. (d) Practitioners and engineering-effectiveness teams who own the decisions the question portfolio is drawn from.

*Beyond software engineering.* The pipeline pattern — recovering latent, higher-level context from heterogeneous event traces, with provenance and abstention — transfers to any domain whose datasets are logs of activity rather than designed experiments: electronic health records, learning analytics, scientific workflow provenance, and open-collaboration platforms. The methodology, not just the dataset, is a deliverable.

*Outreach plan.* Annual community workshop co-located with a major SE venue; a public challenge task on the released benchmark; expert review panels at the question-portfolio and validation stages (SE + causal inference); tutorials; and an open contribution process (§3.3). Adoption metrics in §4.4.

*Letters of collaboration.* <!-- TODO: dataset stewards (Software Heritage, World of Code, BugSwarm, OSV), industry partners for AI-assistance identification and developer-judgment validation, causal-inference co-I or advisor. -->

### 1.6 Fit to NSF 26-512

The solicitation seeks projects that increase the value of existing scientific datasets through AI-based feature extraction, metadata generation, dataset integration, robust data pipelines, and dataset augmentation [10]. CSW integrates multiple existing software datasets; extracts higher-level features from existing records; adds causal-context metadata with provenance and uncertainty; builds a reproducible pipeline that generalizes to similar datasets; and enables scientific questions the original datasets were never designed to answer.

CSW collects no de novo dataset. Where software traces provide insufficient evidence, CSW makes the gap explicit; targeted interviews, observations, and expert input are used **as validation instruments for measurements derived from existing traces**, not as a new primary data collection effort.

---

## 2. Research Plan

CSW is novel in that it starts from important causal questions in practice, recovers the missing context needed to answer them, and then tests whether that recovered context yields better causal conclusions. Six stages, with a running example — *deadline debt* — carried throughout.

**Stage 1 — Question.** Ground the analysis in an actionable engineering decision. CSW starts from a practitioner-relevant intervention question and defines unit of analysis, treatment, outcome, and known pre-treatment variables. Critically, it does *not* require all relevant development context to be known in advance; the design deliberately leaves room to identify missing context that may affect both treatment and outcome.

**Stage 2 — Evidence.** Integrate the traces that may reveal missing context. CSW links broad pre-treatment evidence from commits, pull requests, reviews, issues, tests and CI, releases, discussions, and developer and project histories, preserving temporal relationships and provenance throughout. These heterogeneous traces supply the observable clues from which otherwise unrecorded development conditions can be discovered.

**Stage 3 — Recover.** Discover and characterize candidate hidden context. CSW searches the integrated evidence for latent context candidates consistent with insufficiently explained common causes of treatment and outcome. For each candidate it exposes an observable footprint: which behaviors shift, when the pattern occurs, where it recurs, and representative supporting traces. Rather than asking humans to invent a missing confounder from scratch, CSW presents these evidence patterns to domain experts, who propose or reject semantic interpretations such as release pressure, incident response, or unusual workload. The output is a candidate interpretation with supporting evidence and uncertainty — not causal ground truth.

**Stage 4 — Validate / Abstain.** Test whether a recovered interpretation is trustworthy enough to use. CSW checks agreement with independent evidence (known releases, milestones, project documentation, developer judgments, targeted interviews); stability of the observable signature across time and projects; and whether alternative explanations remain plausible. Uncertainty is calibrated, and CSW **abstains** when a latent pattern cannot be given a sufficiently supported or stable interpretation. Abstention is a first-class output, not a failure.

**Stage 5 — Augment.** Turn validated context into reusable scientific data. CSW adds supported contextual variables, their time intervals, observable evidence, provenance, uncertainty, and documented causal assumptions to the original datasets — producing an enhanced dataset in which previously implicit development context is explicit and reusable, rather than locked inside a one-off causal analysis.

**Stage 6 — Evaluate.** Test whether recovered context improves scientific reasoning. CSW compares downstream causal analyses with and without the recovered metadata, examining changes in effect estimates, confounding control, heterogeneity, cross-project stability, and sensitivity to alternative interpretations and assumptions. Validation includes *hide-and-recover* experiments on curated SE datasets where a known variable is withheld and CSW must recover it from traces alone. The evaluation question is therefore not merely whether CSW can recover interpretable context, but whether that context materially improves the credibility and usefulness of downstream causal analysis.

Reference implementation builds on DoWhy for estimation, refutation, and sensitivity analysis (https://www.pywhy.org/dowhy/v0.14/index.html).

<!-- TODO(timm): add year-by-year milestones, personnel/effort, and the BASE
     "Experience (People)" material — PI prior results and publications — wherever
     NSF requires it (Results from Prior Support / biosketch), not in these 4 sections. -->

---

## 3. Dataset Governance and Integrity

### 3.1 Provenance as a first-class field

Every released record is a *measurement with a receipt*. Each carries: the supporting traces (addressed by stable identifiers — Software Heritage SWHIDs where available, commit hashes and platform event IDs otherwise), the time interval it covers, the pipeline version and code commit that produced it, the construct definition and validation results, calibrated confidence, and the alternative interpretations considered. Any consumer can trace a contextual variable back to the raw evidence behind it and re-derive it.

### 3.2 Integrity, security, and human-subjects considerations

*Licensing and redistribution.* CSW redistributes derived metadata keyed to upstream identifiers rather than re-hosting upstream source code or content, respecting upstream licenses and terms of service. Per-source terms will be documented in a machine-readable manifest.

*Personal data.* Software traces contain identifiable human activity — authorship, working hours, review behavior. CSW releases only project- and team-level constructs, never individual-level psychological or performance profiles, and will not infer private intentions or personal traits (§1.4). Individual-level intermediate features used during recovery are pseudonymized, aggregated before release, and constructs are screened against a published harm review before publication. IRB review will be obtained for the interview and developer-judgment components.

*Misuse.* Causal-context metadata about teams could be repurposed for individual surveillance or performance management. Mitigations: aggregation floors on group size, an explicit acceptable-use statement in the data license, and construct-level review that rejects candidates whose primary use would be individual evaluation.

*Integrity.* Signed, versioned releases with content hashes; immutable version history; reproducible builds from the public pipeline; and a published deprecation policy — constructs later invalidated are marked superseded, with the evidence, rather than silently deleted.

### 3.3 Community contribution process

An open contribution path for three artifact types: new candidate constructs, new validation evidence (including negative evidence that invalidates a released construct), and new upstream sources. Contributions arrive as pull requests against a public repository, must supply the same provenance fields required of project-produced records, and pass automated schema and validation checks plus review by a rotating committee including external SE and causal-inference members. Construct acceptance decisions and their rationales are published.

<!-- TODO(timm): confirm IRB pathway, name the governance committee composition,
     and settle the data license (recommend CC BY 4.0 for metadata + Apache 2.0 for pipeline). -->

---

## 4. Dataset Availability and Infrastructure

### 4.1 Sources integrated

| Existing source | Evidence contributed and linkage role |
|---|---|
| Software Heritage Graph Dataset | Stable archive of source files, directories, commits, releases, repository snapshots, and persistent SWHIDs [12]. Anchors long-term provenance. |
| World of Code | Cross-repository maps among projects, commits, authors, blobs, dependencies, and histories [13]. Supports ecosystem-scale linkage, transfer, and fork-aware analysis. |
| GitHub public records and GH Archive | Pull requests, reviews, issues, comments, workflows, release events. Provides review, coordination, language, and timing views. |
| BugSwarm | Thousands of reproducible real-world fail-pass build pairs in containers [14]. Supports controlled CI and failure analyses. |
| OSV | Machine-readable vulnerabilities mapped to package versions or commit hashes [15]. Supplies security outcomes and cross-database aliases. |
| Curated SE datasets | Existing defect, reliability, technical-debt, and architecture datasets provide replication settings and known variables for hide-and-recover tests. |

### 4.2 Deliverables

1. **Enhanced community dataset** — causal-context metadata layered over the sources above, keyed by upstream identifiers, versioned and citable (DOI per release).
2. **Reproducible enhancement pipeline** — open source, containerized, re-runnable against newer snapshots of the upstream sources so the dataset ages forward instead of going stale.
3. **AI causal-reasoning benchmark** — tasks over software data with documented treatments, outcomes, recovered context, and abstention cases, for evaluating causal reasoning in AI systems.

### 4.3 Platforms and user engagement

Distribution through NSF-supported platforms and established community channels, with upstream stewards as partners rather than mere data sources. Formats target both humans and machines: tabular and graph exports, a documented schema, and query access for the integrated layer.

<!-- TODO(timm): name the concrete hosting/compute platform (NSF ACCESS allocation?
     institutional repository? Zenodo for archival DOIs?) and which upstream stewards
     will co-distribute. Reviewers score "viability and ease of adoption." -->

### 4.4 Adoption metrics

Tracked and reported annually: dataset downloads and distinct institutions; papers using the released metadata; benchmark submissions and leaderboard participation; external contributions accepted through §3.3; constructs adopted or invalidated by third parties; and pipeline re-runs by parties other than the project team.

### 4.5 Sustainment beyond the award

The pipeline is the durable asset: because every record is reproducible from public sources and public code, the dataset can be regenerated by any party after the award ends. Sustainment rests on (i) the open contribution and governance process, (ii) archival deposit with persistent identifiers, (iii) upstream steward partnerships for continued co-distribution, and (iv) institutional commitment to host the pipeline repository and issue tracker.

<!-- TODO(timm): budget note — must include travel for bi-annual virtual meetings and
     annual in-person convenings. No cost sharing permitted. -->

---

## References

[1] R. Pietrantuono, L. Giamattei, S. Russo, J. Siebert, and N. Walkinshaw. "Causal Software Engineering: A Vision and Roadmap." FSE, 2026. https://doi.org/10.1145/3803437.3805585

[2] L. Giamattei, A. Guerriero, R. Pietrantuono, and S. Russo. "Causal Reasoning in Software Quality Assurance: A Systematic Review." Information and Software Technology, 178, 107599, 2025. https://doi.org/10.1016/j.infsof.2024.107599

[3] J. Siebert. "Applications of Statistical Causal Inference in Software Engineering." Information and Software Technology, 2023. https://arxiv.org/abs/2211.11482

[4] A. Begel and T. Zimmermann. "Analyze This! 145 Questions for Data Scientists in Software Engineering." ICSE, 2014. https://doi.org/10.1145/2568225.2568233

[5] H. Huijgens, A. Rastogi, E. Mulders, G. Gousios, and A. van Deursen. "Questions for Data Scientists in Software Engineering: A Replication." IEEE Transactions on Software Engineering, 2022. https://arxiv.org/abs/2010.03165

[6] J. Siebert, A. Trendowicz, G. Gössler, H. Washizaki, M. Kläs, and M. Shepperd. "Special Issue on Causal Modeling and Inference in Software Engineering." Information and Software Technology, 183, 107754, 2025. https://doi.org/10.1016/j.infsof.2025.107754

[7] L. Schulte, G. Fraser, and S. Herbold. "Causal Inference for the Effect of Code Coverage on Bug Introduction." MSR Registered Report, 2026. https://arxiv.org/abs/2602.03585

[8] D. Rodriguez-Cardenas, D. N. Palacio, D. Khati, H. Burke, and D. Poshyvanyk. "Benchmarking Causal Study to Interpret Large Language Models for Source Code." ICSME, 2023. https://doi.org/10.1109/ICSME58846.2023.00040

[9] W. Miao, Z. Geng, and E. J. Tchetgen Tchetgen. "Identifying Causal Effects with Proxy Variables of an Unmeasured Confounder." Biometrika, 105(4), 987–993, 2018. https://doi.org/10.1093/biomet/asy038

[10] U.S. National Science Foundation. "NSF 26-512: AI Datasets — Unlocking Dataset Value for AI-Enabled Scientific Discovery." 2026. https://www.nsf.gov/funding/opportunities/ai-datasets-unlocking-dataset-value-ai-enabled-scientific-discovery/nsf26-512/solicitation

[11] Q. Wang, B. Xu, X. Xia, T. Wang, and S. Li. "Duplicate Pull Request Detection: When Time Matters." Internetware, 2019, pp. 1-10.

<!-- TODO(timm): verify [12]-[15] citation details before submission. -->

[12] A. Pietri, D. Spinellis, and S. Zacchiroli. "The Software Heritage Graph Dataset: Public Software Development Under One Roof." MSR, 2019.

[13] Y. Ma, C. Bogart, S. Amreen, R. Zaretzki, and A. Mockus. "World of Code: An Infrastructure for Mining the Universe of Open Source VCS Data." MSR, 2019.

[14] D. A. Tomassi, N. Dmeiri, Y. Wang, A. Bhowmick, Y.-C. Liu, P. T. Devanbu, B. Vasilescu, and C. Rubio-González. "BugSwarm: Mining and Continuously Growing a Dataset of Reproducible Failures and Fixes." ICSE, 2019.

[15] OSV — Open Source Vulnerabilities database and schema. https://osv.dev
