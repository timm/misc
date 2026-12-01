# AIDatasets:Impact: Unlocking Causal Context from Software Traces

## Summary

Software records say what happened, not what would happen if a team changed a practice. Conditions like release pressure leave signs across commits, reviews, CI, and issues, yet exist as no variable. **CSW** augments existing datasets with causal-context metadata: variables shipped with their traces, interval, provenance, confidence, and abstentions. It answers two questions no SE dataset can — **which missing context still matters**, and **when existing data suffices, so collection can stop**. No de novo collection.

## 1. Vision and Community Benefit

Causal SE methods estimate effects only *after* treatment, outcome, and context are defined [1,2,3]. The gap is earlier: conditions that matter are not variables, though their signs are everywhere [6]. A duplicate-PR model ignored creation timestamps already in GitHub; adding the interval gained 14.36% F1@1 [11].

CSW ranks missing constructs by how much each moves a downstream estimate, making "collect more data" a justified request, and certifies sufficiency once more evidence stops shifting estimates and sensitivity bounds. Scope: one practitioner-ranked decision [4,5] — how review, testing, and AI assistance on a pull request affect defects, rework, security, and delay.

Prediction shows traces carry information, not meaning [9]. A construct ships only if it precedes treatment and outcome, has ≥2 independent evidence types, is stable across projects, and improves analysis; else CSW **abstains**. Communities: empirical SE/MSR, causal inference, AI evaluation; transfers to EHR and learning analytics.

## 2. Research Plan

**Question** → **Evidence** (link pre-treatment traces, keeping time and provenance) → **Recover** (latent candidates as unexplained common causes; experts label or reject each footprint) → **Validate/Abstain** (known releases, developer judgment, cross-project stability, rivals) → **Augment** (variables with provenance and assumptions) → **Evaluate** (estimates with/without; hide-and-recover on curated sets; DoWhy sensitivity).

## 3. Governance and Integrity

Each record carries its traces by stable ID, pipeline commit, validation results, confidence, rivals. We ship derived metadata keyed to upstream IDs, not content — team-level only, with a group-size floor and terms barring individual performance evaluation; IRB covers interviews. Releases are signed, versioned, reproducible; invalidated constructs superseded, not deleted. Contributions reviewed by an external-member committee.

## 4. Availability and Infrastructure

Integrates Software Heritage [12], World of Code [13], GH Archive, BugSwarm [14], OSV [15], curated defect sets. Deliverables: a DOI-versioned metadata layer keyed to upstream IDs; an open containerized pipeline re-runnable on newer snapshots; a causal-reasoning benchmark with abstention cases. Sustainment is the pipeline — every record regenerates from public code and sources after the award.

## References

[1] Pietrantuono et al. Causal Software Engineering: A Vision and Roadmap. FSE 2026.
[2] Giamattei et al. Causal Reasoning in Software Quality Assurance: A Systematic Review. IST 178:107599, 2025.
[3] Siebert. Applications of Statistical Causal Inference in SE. IST 2023.
[4] Begel, Zimmermann. Analyze This! 145 Questions. ICSE 2014.
[5] Huijgens et al. Questions for Data Scientists in SE: A Replication. TSE 2022.
[6] Siebert et al. Special Issue on Causal Modeling and Inference in SE. IST 183:107754, 2025.
[9] Miao, Geng, Tchetgen Tchetgen. Identifying Causal Effects with Proxy Variables. Biometrika 105(4), 2018.
[10] NSF 26-512. AI Datasets: Unlocking Dataset Value for AI-Enabled Scientific Discovery. 2026.
[11] Wang et al. Duplicate Pull Request Detection: When Time Matters. Internetware 2019.
[12] Pietri et al. The Software Heritage Graph Dataset. MSR 2019.
[13] Ma et al. World of Code. MSR 2019.
[14] Tomassi et al. BugSwarm. ICSE 2019.
[15] OSV. https://osv.dev

<!-- TODO(timm): letters + community size; milestones/personnel/prior results;
     IRB, license, committee; hosting platform; travel budget, no cost share;
     verify [12]-[15]. Refs [7],[8] dropped. -->
