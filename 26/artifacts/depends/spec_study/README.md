# Claim-lineage DSL: 40 ICSE 2026 papers

Each paper below was read and its claims written in the claim-lineage DSL. Grammar: [GRAMMAR.md](GRAMMAR.md). Full spec: [SPEC.md](SPEC.md). Proposed v1.4 examples: [SPEC_v1.4_examples.md](SPEC_v1.4_examples.md). Growth of the grammar across areas: [ASYMPTOTE.md](ASYMPTOTE.md). General laws drawn from all 40 papers: [general/ALL_LAWS.md](general/ALL_LAWS.md).

Columns: **claims** = claims the reader logged; **clean** = expressible without a spec failure under the spec version used for that area; **claims file** = the DSL; **failures** = where the spec could not express a claim. Every `@` in a claims file gives section, figure/table, page and line in the linked paper.

## Human and Social Aspects

Written against spec v1.0 (read), v1.1 written after.

| paper | source | claims file | claims | clean |
|---|---|---|---|---|
| Group versus Individual Review Requests: Tradeoffs in Speed and Quality at Mozilla Firefox | [arXiv 2601.01514](https://arxiv.org/abs/2601.01514) | [group_versus_individual_review_requests.dsl](icse26_human/group_versus_individual_review_requests.dsl) · [failures](icse26_human/group_versus_individual_review_requests.fail.json) | 50 | 1 |
| From Gains to Strains: Modeling Developer Burnout with GenAI Adoption | [arXiv 2510.07435](https://arxiv.org/abs/2510.07435) | [from_gains_to_strains_modeling_develop.dsl](icse26_human/from_gains_to_strains_modeling_develop.dsl) · [failures](icse26_human/from_gains_to_strains_modeling_develop.fail.json) | 51 | 14 |
| Once Upon a Team: Investigating Bias in LLM-Driven Software Team Composition and Task Allocation | [arXiv 2601.03857](https://arxiv.org/abs/2601.03857) | [once_upon_a_team_investigating_bias_in.dsl](icse26_human/once_upon_a_team_investigating_bias_in.dsl) · [failures](icse26_human/once_upon_a_team_investigating_bias_in.fail.json) | 82 | 14 |
| Toxicity Ahead: Forecasting Conversational Derailment on GitHub | [arXiv 2512.15031](https://arxiv.org/abs/2512.15031) | [toxicity_ahead_forecasting_conversation.dsl](icse26_human/toxicity_ahead_forecasting_conversation.dsl) · [failures](icse26_human/toxicity_ahead_forecasting_conversation.fail.json) | 70 | 19 |
| Staying or Leaving? How Job Satisfaction, Embeddedness and Antecedents Predict Turnover Intentions of Software Professionals | [arXiv 2512.00869](https://arxiv.org/abs/2512.00869) | [staying_or_leaving_how_job_satisfaction.dsl](icse26_human/staying_or_leaving_how_job_satisfaction.dsl) · [failures](icse26_human/staying_or_leaving_how_job_satisfaction.fail.json) | 49 | 2 |
| Developer reactions to protestware in open source software: the cases of color.js and es5.ext | [arXiv 2409.15674](https://arxiv.org/abs/2409.15674) | [developer_reactions_to_protestware_in_o.dsl](icse26_human/developer_reactions_to_protestware_in_o.dsl) · [failures](icse26_human/developer_reactions_to_protestware_in_o.fail.json) | 25 | 8 |
| Negativity in Self-Admitted Technical Debt: How Sentiment Influences Prioritization | [arXiv 2501.01068](https://arxiv.org/abs/2501.01068) | [negativity_in_self_admitted_technical_d.dsl](icse26_human/negativity_in_self_admitted_technical_d.dsl) · [failures](icse26_human/negativity_in_self_admitted_technical_d.fail.json) | 37 | 8 |
| Improving Code Reviewer Recommendation: Accuracy, Latency, Workload, and Bystanders | [arXiv 2312.17169](https://arxiv.org/abs/2312.17169) | [improving_code_reviewer_recommendation.dsl](icse26_human/improving_code_reviewer_recommendation.dsl) · [failures](icse26_human/improving_code_reviewer_recommendation.fail.json) | 56 | 25 |
| Practitioner Views on Mobile App Accessibility: Practices and Challenges | [arXiv 2601.14131](https://arxiv.org/abs/2601.14131) | [practitioner_views_on_mobile_app_access.dsl](icse26_human/practitioner_views_on_mobile_app_access.dsl) · [failures](icse26_human/practitioner_views_on_mobile_app_access.fail.json) | 112 | 63 |
| The Software Infrastructure Attitude Scale (SIAS): A Questionnaire Instrument for Measuring Professionals’ Attitudes Toward Technical and Sociotechnical Infrastructure | [arXiv 2512.00855](https://arxiv.org/abs/2512.00855) | [the_software_infrastructure_attitude_sc.dsl](icse26_human/the_software_infrastructure_attitude_sc.dsl) · [failures](icse26_human/the_software_infrastructure_attitude_sc.fail.json) | 75 | 25 |

## Testing and Analysis

Written against spec v1.1.

| paper | source | claims file | claims | clean |
|---|---|---|---|---|
| On Interaction Effects in Greybox Fuzzing | [arXiv 2510.19984](https://arxiv.org/abs/2510.19984) | [on_interaction_effects_in_greybox_fu.dsl](icse26_testing/on_interaction_effects_in_greybox_fu.dsl) · [failures](icse26_testing/on_interaction_effects_in_greybox_fu.fail.json) | 33 | 26 |
| DyMA-Fuzz: Dynamic Direct Memory Access Abstraction for Re-hosted Monolithic Firmware Fuzzing | [arXiv 2602.08750](https://arxiv.org/abs/2602.08750) | [dyma_fuzz_dynamic_direct_memory_acce.dsl](icse26_testing/dyma_fuzz_dynamic_direct_memory_acce.dsl) · [failures](icse26_testing/dyma_fuzz_dynamic_direct_memory_acce.fail.json) | 63 | 60 |
| CITYWALK: Enhancing LLM-Based C++ Unit Test Generation via Project-Dependency Awareness and Language-Specific Knowledge | [arXiv 2501.16155](https://arxiv.org/abs/2501.16155) | [citywalk_enhancing_llm_based_c_unit.dsl](icse26_testing/citywalk_enhancing_llm_based_c_unit.dsl) · [failures](icse26_testing/citywalk_enhancing_llm_based_c_unit.fail.json) | 118 | 112 |
| On the Flakiness of LLM-generated Tests for Industrial and Open-Source Database Management Systems | [arXiv 2601.08998](https://arxiv.org/abs/2601.08998) | [on_the_flakiness_of_llm_generated_te.dsl](icse26_testing/on_the_flakiness_of_llm_generated_te.dsl) · [failures](icse26_testing/on_the_flakiness_of_llm_generated_te.fail.json) | 89 | 61 |
| MutDafny: A Mutation-Based Approach to Assess Dafny Specifications | [arXiv 2511.15403](https://arxiv.org/abs/2511.15403) | [mutdafny_a_mutation_based_approach_t.dsl](icse26_testing/mutdafny_a_mutation_based_approach_t.dsl) · [failures](icse26_testing/mutdafny_a_mutation_based_approach_t.fail.json) | 79 | 71 |
| Precise Static Identification of Ethereum Storage Variables | [arXiv 2503.20690](https://arxiv.org/abs/2503.20690) | [precise_static_identification_of_eth.dsl](icse26_testing/precise_static_identification_of_eth.dsl) · [failures](icse26_testing/precise_static_identification_of_eth.fail.json) | 52 | 42 |
| Hybrid Fault-Driven Mutation Testing for Python | [arXiv 2601.19088](https://arxiv.org/abs/2601.19088) | [hybrid_fault_driven_mutation_testing.dsl](icse26_testing/hybrid_fault_driven_mutation_testing.dsl) · [failures](icse26_testing/hybrid_fault_driven_mutation_testing.fail.json) | 57 | 53 |
| Misbehavior Forecasting for Focused Autonomous Driving Systems Testing | [arXiv 2512.18823](https://arxiv.org/abs/2512.18823) | [misbehavior_forecasting_for_focused.dsl](icse26_testing/misbehavior_forecasting_for_focused.dsl) · [failures](icse26_testing/misbehavior_forecasting_for_focused.fail.json) | 60 | 55 |
| E-Test: E'er-Improving Test Suites | [arXiv 2510.19860](https://arxiv.org/abs/2510.19860) | [e_test_e_er_improving_test_suites.dsl](icse26_testing/e_test_e_er_improving_test_suites.dsl) · [failures](icse26_testing/e_test_e_er_improving_test_suites.fail.json) | 83 | 73 |
| Online and Interactive Bayesian Inference Debugging | [arXiv 2510.26579](https://arxiv.org/abs/2510.26579) | [online_and_interactive_bayesian_infe.dsl](icse26_testing/online_and_interactive_bayesian_infe.dsl) · [failures](icse26_testing/online_and_interactive_bayesian_infe.fail.json) | 53 | 38 |

## AI for Software Engineering

Written against spec v1.2.

| paper | source | claims file | claims | clean |
|---|---|---|---|---|
| Are “Solved Issues” in SWE-bench Really Solved Correctly? An Empirical Study | [arXiv 2503.15223](https://arxiv.org/abs/2503.15223) | [are_solved_issues_in_swe_bench_reall.dsl](icse26_ai4se/are_solved_issues_in_swe_bench_reall.dsl) · [failures](icse26_ai4se/are_solved_issues_in_swe_bench_reall.fail.json) | 75 | 73 |
| Abstain and Validate: A Dual-LLM Policy for Reducing Noise in Agentic Program Repair | [arXiv 2510.03217](https://arxiv.org/abs/2510.03217) | [abstain_and_validate_a_dual_llm_poli.dsl](icse26_ai4se/abstain_and_validate_a_dual_llm_poli.dsl) · [failures](icse26_ai4se/abstain_and_validate_a_dual_llm_poli.fail.json) | 112 | 108 |
| LLM-Based Automated Diagnosis Of Integration Test Failures At Google | [arXiv 2604.12108](https://arxiv.org/abs/2604.12108) | [llm_based_automated_diagnosis_of_int.dsl](icse26_ai4se/llm_based_automated_diagnosis_of_int.dsl) · [failures](icse26_ai4se/llm_based_automated_diagnosis_of_int.fail.json) | 50 | 46 |
| CASCADE: LLM-powered JavaScript Deobfuscator at Google | [arXiv 2507.17691](https://arxiv.org/abs/2507.17691) | [cascade_llm_powered_javascript_deobf.dsl](icse26_ai4se/cascade_llm_powered_javascript_deobf.dsl) · [failures](icse26_ai4se/cascade_llm_powered_javascript_deobf.fail.json) | 61 | 59 |
| On the Effectiveness of LLM-as-a-judge for Code Generation and Summarization | [arXiv 2507.16587](https://arxiv.org/abs/2507.16587) | [on_the_effectiveness_of_llm_as_a_jud.dsl](icse26_ai4se/on_the_effectiveness_of_llm_as_a_jud.dsl) · [failures](icse26_ai4se/on_the_effectiveness_of_llm_as_a_jud.fail.json) | 94 | 93 |
| CREME: Robustness Enhancement of Code LLMs via Layer-Aware Model Editing | [arXiv 2507.16407](https://arxiv.org/abs/2507.16407) | [creme_robustness_enhancement_of_code.dsl](icse26_ai4se/creme_robustness_enhancement_of_code.dsl) · [failures](icse26_ai4se/creme_robustness_enhancement_of_code.fail.json) | 61 | 59 |
| On LLMs’ Internal Representation of Code Correctness | [arXiv 2512.07404](https://arxiv.org/abs/2512.07404) | [on_llms_internal_representation_of_c.dsl](icse26_ai4se/on_llms_internal_representation_of_c.dsl) · [failures](icse26_ai4se/on_llms_internal_representation_of_c.fail.json) | 121 | 118 |
| Order Matters! An Empirical Study on Large Language Models' Input Order Bias in Software Fault Localization | [arXiv 2412.18750](https://arxiv.org/abs/2412.18750) | [order_matters_an_empirical_study_on.dsl](icse26_ai4se/order_matters_an_empirical_study_on.dsl) · [failures](icse26_ai4se/order_matters_an_empirical_study_on.fail.json) | 86 | 85 |
| EvoC2Rust: A Skeleton-guided Framework for Project-Level C-to-Rust Translation | [arXiv 2508.04295](https://arxiv.org/abs/2508.04295) | [evoc2rust_a_skeleton_guided_framewor.dsl](icse26_ai4se/evoc2rust_a_skeleton_guided_framewor.dsl) · [failures](icse26_ai4se/evoc2rust_a_skeleton_guided_framewor.fail.json) | 119 | 117 |
| Mapping the Trust Terrain: LLMs in Software Engineering — Insights and Perspectives | [arXiv 2503.13793](https://arxiv.org/abs/2503.13793) | [mapping_the_trust_terrain_llms_in_so.dsl](icse26_ai4se/mapping_the_trust_terrain_llms_in_so.dsl) · [failures](icse26_ai4se/mapping_the_trust_terrain_llms_in_so.fail.json) | 140 | 121 |

## Formal Methods

Written against spec v1.3.

| paper | source | claims file | claims | clean |
|---|---|---|---|---|
| Cobblestone: A Divide-and-Conquer Approach for Automating Formal Verification | [arXiv 2410.19940](https://arxiv.org/abs/2410.19940) | [cobblestone_a_divide_and_conquer_app.dsl](icse26_formal/cobblestone_a_divide_and_conquer_app.dsl) · [failures](icse26_formal/cobblestone_a_divide_and_conquer_app.fail.json) | 148 | 142 |
| ProofCoop: Collaborative Automated Formal Verification | [author PDF](https://people.cs.umass.edu/~brun/pubs/pubs/Kaufman26icse.pdf) | [proofcoop_collaborative_automated_fo.dsl](icse26_formal/proofcoop_collaborative_automated_fo.dsl) · [failures](icse26_formal/proofcoop_collaborative_automated_fo.fail.json) | 107 | 102 |
| Do Unit Proofs Work? An Empirical Study of Compositional Bounded Model Checking for Memory Safety Verification | [arXiv 2503.13762](https://arxiv.org/abs/2503.13762) | [do_unit_proofs_work_an_empirical_stu.dsl](icse26_formal/do_unit_proofs_work_an_empirical_stu.dsl) · [failures](icse26_formal/do_unit_proofs_work_an_empirical_stu.fail.json) | 104 | 102 |
| HarnessLLM: Rust Verification Harness Generation with Large Language Models | [arXiv 2607.22161](https://arxiv.org/abs/2607.22161) | [harnessllm_rust_verification_harness.dsl](icse26_formal/harnessllm_rust_verification_harness.dsl) · [failures](icse26_formal/harnessllm_rust_verification_harness.fail.json) | 107 | 106 |
| Automating Requirements Formalization: Using LLMs and Low-Complexity Distinguishing Traces for Semantic Validation | [author PDF](https://cs.stanford.edu/~trippel/pubs/mendoza_ICSE26.pdf) | [automating_requirements_formalizatio.dsl](icse26_formal/automating_requirements_formalizatio.dsl) · [failures](icse26_formal/automating_requirements_formalizatio.fail.json) | 84 | 75 |
| Can SAT Solvers Keep Up With the Linux Kernel's Feature Model? | [author PDF](https://github.com/SoftVarE-Group/Papers/blob/main/2026/2026-ICSE-Kuiter.pdf) | [can_sat_solvers_keep_up_with_the_lin.dsl](icse26_formal/can_sat_solvers_keep_up_with_the_lin.dsl) · [failures](icse26_formal/can_sat_solvers_keep_up_with_the_lin.fail.json) | 125 | 123 |
| HoarePrompt: Structural Reasoning About Program Correctness in Natural Language | [arXiv 2503.19599](https://arxiv.org/abs/2503.19599) | [hoareprompt_structural_reasoning_abo.dsl](icse26_formal/hoareprompt_structural_reasoning_abo.dsl) · [failures](icse26_formal/hoareprompt_structural_reasoning_abo.fail.json) | 108 | 104 |
| Enforcing Control Flow Integrity on DeFi Smart Contracts | [arXiv 2504.05509](https://arxiv.org/abs/2504.05509) | [enforcing_control_flow_integrity_on_.dsl](icse26_formal/enforcing_control_flow_integrity_on_.dsl) · [failures](icse26_formal/enforcing_control_flow_integrity_on_.fail.json) | 100 | 95 |
| Fine-Grained Analyses for Evolution-Aware Runtime Verification | [author PDF](https://www.cs.cornell.edu/~legunsen/pubs/JiangETAlFineMOPICSE26.pdf) | [fine_grained_analyses_for_evolution_.dsl](icse26_formal/fine_grained_analyses_for_evolution_.dsl) · [failures](icse26_formal/fine_grained_analyses_for_evolution_.fail.json) | 149 | 140 |
| LoopSCC: Summarizing Complex Multi-branch Nested Loops via Periodic Oscillation Interval | [arXiv 2411.02863](https://arxiv.org/abs/2411.02863) | [loopscc_summarizing_complex_multi_br.dsl](icse26_formal/loopscc_summarizing_complex_multi_br.dsl) · [failures](icse26_formal/loopscc_summarizing_complex_multi_br.fail.json) | 69 | 66 |
