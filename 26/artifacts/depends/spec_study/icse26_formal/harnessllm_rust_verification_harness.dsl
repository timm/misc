paper: harnessllm_rust_verification_harness
title: HarnessLLM: Rust Verification Harness Generation with Large Language Models
venue: ICSE 2026 (formal methods)
paper-version: arXiv 2607.22161v1 (24 Jul 2026), ACM two-column layout, 12 pages; loci are arXiv pages, lines of pdftotext -layout per page, c1/c2 columns
system: HarnessLLM
name: system HarnessLLM — LLM workflow: code analysis, calling-scenario extraction from existing tests, harness synthesis with dependency-graph CoT instructions, iterative Kani compilation with fabricated-type checks
name: baseline Autoharness — Kani's experimental harness generator; nondet inputs only for parameter types implementing kani::Arbitrary [12]
name: config gpt41 — GPT-4.1 (gpt-4.1-2025-04-14), temperature 0; the default model (the paper's FULL workflow)
name: config dsv3 — DeepSeek-V3-0324 (RQ4)
name: config claude4 — claude-sonnet-4-20250514 (RQ4)
name: config dsr1 — DeepSeek-R1-0528, the only reasoning model (RQ4)
name: config sng — simple-nondet-gen prompt: Fig. 6 without the "Nondet Argument Construction" CoT section (ablation)
name: config sef — simple-err-fix prompt of Fig. 9a: no protected code parts, no fabricated-type report (ablation)
name: config sparse — a few randomly selected existing test functions per library, simulating sparse tests (Table 5)
name: term harness — a Kani proof function (#[kani::proof]) with nondet arguments that invokes a scenario function
name: term scenario — scenario function: one assert's dependent statements with constants promoted to parameters
name: term preservation — a scenario function is preserved when its execution trace on the original constants matches the original scenario-separated test's trace
name: term rounds — number of LLM/Kani error-fix interactions allowed (@Pass=0 is the first synthesis; @Pass≤k is cumulative)
name: term llm-direct — an LLM prompted to write harnesses without HarnessLLM's decomposition (the motivating challenges C1-C3)
name: term dependency-graph — Algorithm 1: nodes are type constructors, edges point to constructors of their parameter types
name: term pp — percentage points
pop: Libraries — D_rwd: real-world Rust libraries selected from various crates.io categories (Table 1) n=9 sampling=selected
pop: Tests — test functions in D_rwd n=494
pop: Scenarios — D_scen: scenario functions HarnessLLM extracted on D_rwd, reused for RQ2 and RQ3 n=294
family: contribution — workflow, phases, algorithm, prompts, checker, loc
family: challenges — errors, share
family: harness — success-rate, precision, count, attempts, coverage, bounds, misuse, errors, harnesses
family: overhead — time, cost, attempts
family: dataset — count, loc
family: coverage — bounds
family: robustness — robustness

novel(harness(verification, memory-safety, rust, llm)) vs [21, 56, 40, 12] @ abstract p1 l37-39 c1 p2 l39-43 c1 p11 l51-53 c1 -- "first work to use LLMs for generating harnesses aimed at memory safety verification in real-world Rust projects"; RULF, RPG, PropProof, Autoharness are non-LLM
  count(harness, verification, memory-safety, rust, llm, prior-work) = none @ p10 l64-65 c2 p1 l36-37 c2 -- "No prior work has directly applied LLMs to generate verification harnesses"

propose(contribution)
  workflow(harness-generation, rust, test-derived, HarnessLLM) = shown @ §3.1 fig1 p2 l9-28 c1 p2 l42-74 c2 p3 l24-43 c1 -- harnesses built from calling scenarios in existing test suites
  phases(workflow, HarnessLLM) = 4 @ p2 l45-51 c1 -- code analysis, calling-scenario extraction, harness synthesis, harness compilation; prompting strategy per phase
  algorithm(dependency-graph, nondet, HarnessLLM) = shown @ §3.4 p5 l51-69 c1 p5 l71-77 c1 p5 l35-55 c2 p6 l21-25 c1 -- Algorithm 1; recursion through public constructors and trait implementers
  prompts(cot, nondet, dependency-graph, HarnessLLM) = shown @ fig8 p6 l67-78 c1 p6 l4-17 c1 -- one Markdown section per graph node, topological order, embedded Kani external knowledge
  prompts(scenario-extraction, prompt-chaining, HarnessLLM) = shown @ fig3 fig4 fig5 p4 l73-80 c1 p4 l66-84 c2 -- assert removal, constant promotion, parameter refinement, preservation test generation
  prompts(error-fix, protected-regions, HarnessLLM) = shown @ fig9 p6 l67-78 c2 -- scenario function and external-knowledge code marked "No touch!"
  checker(fabrication, ast, HarnessLLM) = shown @ p6 l80-85 c2 p7 l4-5 c1 p7 l27-30 c1 -- tree-sitter comparison of LLM-defined types with the codebase's definitions
  loc(implementation, python, HarnessLLM) ≈ 3000 LoC @ §4 p7 l8-9 c1 -- plus 260 lines of Rust (a Rustc plugin for MIR analysis)

characterize(challenges)
  errors(harness, api-invocation, llm-direct) ? @ abstract p1 l14-16 c1 p1 l45-50 c2 -- C1: complete calling scenarios do not fit the context window; "inaccurate API invocations"; no measurement
  errors(harness, nondet-construction, complex-types, llm-direct) ? @ abstract p1 l15-16 c1 p1 l52-61 c2 -- C2: interdependent nondet types; no measurement
  errors(harness, fabricated-types, llm-direct) ? @ abstract p1 l16 c1 p1 l62-68 c2 p2 l4-7 c1 -- C3: fabricated types/functions and edits that break correct code; no measurement
  share(codebases, lang=rust, high-quality-tests) > ? vs lang=c-cpp @ p2 l8-9 c1 -- "unlike C/C++ projects, Rust codebases often include high-quality test suites covering diverse API usage"; the premise of the approach, asserted

characterize(dataset)
  count(libraries, crates-io, pop=Libraries) = 9 @ §5.1 p7 l62-64 c1 table1 p7 l12-23 c2
  count(tests, pop=Tests) = 494 @ p7 l63 c1 table1 p7 l23 c2 -- in 63 test files
  loc(tests, pop=Libraries) = 6651 LoC @ p7 l63-64 c1 table1 p7 l23-26 c2 -- text: "6651 lines of code"; caption: total lines of test functions

preserve(precision(scenarios, preservation))
  precision(scenarios, preservation, HarnessLLM[gpt41]) = 94.66% @ abstract p1 l30-32 c1 p2 l30-31 c1 p7 l43-47 c2 table2 p7 l60 c2 -- the abstract's "94.66% precision" is the preservation rate: extracted scenario functions whose traces match the original test
    defines: a scenario is correctly preserved if the function-entry trace of the generated test for the scenario function matches the trace of the original scenario-separated test function (p7 l38-42 c2, p4 l66-80 c2)
    stat: mean=94.66 n=9
    assume: behaviour(scenario, preserved) = trace-equal @ p3 l39-43 c2 -- equal function-entry traces on the original constants are taken to mean the calling scenario is preserved
    assume: effectiveness(prompt-chaining, complex-tasks) = high @ p4 l78-80 c1 -- carried over from [37]
    unless: functions(macro-generated) = uninstrumented @ p10 l16-22 c2 -- tracing sees only surface Rust functions
    precision(scenarios, preservation, HarnessLLM[gpt41]) independent-of macro-generated-functions @ p10 l16-24 c2 -- "macros make up a small portion of most Rust codebases, so this limitation has minimal impact on the results"; asserted, never measured, but the relation form reads as evidenced -- SPECFAIL:OTHER
    count(scenarios, preserved, HarnessLLM[gpt41]) = 272/293 @ table2 p7 l51-59 c2 -- pooled over the rows 92.8%; the headline 94.66% is the unweighted mean of per-library rates
    count(scenarios, extracted, pop=Tests, HarnessLLM[gpt41]) = 294 @ abstract p1 l30-31 c1 p2 l30-31 c1 p7 l4-5 c2 -- "294 calling scenarios from 494 test cases"
    ! count(scenarios, extracted, pop=Tests, HarnessLLM[gpt41]) = 293 @ table2 p7 l51-59 c2 -- Table 2's #Scenarios column sums to 293; p256 has 19 scenarios in Table 2 but 20 harnesses in Table 3
    precision(scenarios, preservation, lib=jzon-rs, HarnessLLM[gpt41]) = 81.25% @ table2 p7 l55 c2 -- lowest; 15 of 80 not preserved
    count(libraries, full-preservation, HarnessLLM[gpt41]) = 3/9 @ p7 l43-45 c2 -- image-webp, lexical-util, jpeg-decoder
    ! count(libraries, full-preservation, HarnessLLM[gpt41]) = 4/9 @ table2 p7 l59 c2 -- p256 is also 19/19 = 100% in Table 2

increase(success-rate(harness, generation))
  success-rate(harness, generation, rounds=10, pop=Scenarios, HarnessLLM[gpt41]) = 100% @ abstract p1 l32-33 c1 p2 l31-33 c1 p2 l53-56 c1 p8 l32-34 c1 table3 p9 l16 p11 l42-45 c1 -- a syntactically correct harness for every extracted scenario
    defines: harness generation succeeds when Kani compiles the harness ("syntactically correct") within the interaction limit of 10 (p7 l38-39 c1, p8 l4-31 c1)
    assume: adequacy(harness, compiled) = sufficient @ p8 l32-40 c1 -- compiling is the success criterion; no check that a compiled harness exercises its scenario or is non-vacuous
    count(harnesses, generated, HarnessLLM[gpt41]) = 294 @ p8 l37-38 c1 table3 p9 l7-16 -- 32 per library on average
    ! count(harnesses, generated, preserved-only, HarnessLLM[gpt41]) ≤ 272 @ p4 l74-76 c2 table2 p7 l51-59 c2 -- non-preserved scenario functions are "excluded from further harness generation", so at most 272 harnesses; Table 3 and text report 294
    success-rate(harness, generation, rounds=0, pop=Scenarios, HarnessLLM[gpt41]) = 80.6% @ table3 p9 l16 p8 l15-19 c1 -- first synthesis pass
      ! success-rate(harness, generation, rounds=0, pop=Scenarios, HarnessLLM[gpt41]) = 80.1% @ table3 p9 l7-15 -- unweighted mean of the nine printed rows; pooled about 222/294 = 75.5%
      ! success-rate(harness, generation, rounds=0, pop=Scenarios, HarnessLLM[gpt41]) = 80.06% @ fig13 p10 l25-28 c1 -- Fig. 13 GPT-4.1 bar
      count(libraries, all-first-pass, rounds=0, HarnessLLM[gpt41]) = 2/9 @ p8 l33-34 c1 table3 p9 l12 p9 l14 -- image-webp, prost-types
    success-rate(harness, generation, rounds=3, pop=Scenarios, HarnessLLM[gpt41]) = 97.3% @ p8 l35-37 c1 table3 p9 l16
      count(libraries, full-success, rounds=3, HarnessLLM[gpt41]) = 5/9 @ p8 l36-37 c1 table3
    success-rate(harness, generation, rounds=5, pop=Scenarios, HarnessLLM[gpt41]) = 97.8% @ table3 p9 l16
      ! success-rate(harness, generation, rounds=5, pop=Scenarios, HarnessLLM[gpt41]) = 99.67% @ fig13 p10 l25-27 c1 -- Fig. 13 GPT-4.1 bars read 80.06 / 97.33 / 99.67 / 100
  success-rate(harness, generation, pop=Scenarios, HarnessLLM[gpt41]) > ? vs HarnessLLM[sng], HarnessLLM[sef] @ p2 l35-36 c1 §5.3 p8 l41-47 c2 -- "Ablation studies confirmed the effectiveness of HarnessLLM's components"; on D_scen
    success-rate(harness, generation, rounds=0, pop=Scenarios, HarnessLLM[sng]) = -23.1% vs HarnessLLM[gpt41] @ p8 l48-58 c2 table3 p9 l16 -- CoT nondet instructions removed; "↓ relative to FULL", relative change or pp not stated
      because: construction(nondet, cot-guided) = incremental @ p6 l67-78 c1 → errors(harness, nondet-construction) decreasing-in guidance @ p8 l55-58 c2 → success-rate(harness, generation) increasing-in guidance
      stat: mean=23.1 n=9
      ! success-rate(harness, generation, rounds=0, pop=Scenarios, HarnessLLM[sng]) = -24.9% vs HarnessLLM[gpt41] @ table3 p9 l7-15 -- unweighted mean of the nine SNG rows; the paper's other Average cells (≤3, ≤5, ≤10) do equal unweighted row means
      success-rate(harness, generation, rounds=0, lib=pdf-rs, pop=Scenarios, HarnessLLM[sng]) = -37% vs HarnessLLM[gpt41] @ p8 l58-59 c2 table3 p9 l7 -- largest decline
        because: count(parameter-types, user-defined) = high @ p8 l58-59 c2 → errors(harness, nondet-construction) increasing-in user-defined-types → success-rate(harness, generation, rounds=0) decreasing-in user-defined-types
    success-rate(harness, generation, rounds=3, pop=Scenarios, HarnessLLM[sng]) = -3.3% vs HarnessLLM[gpt41] @ p8 l60-62 c2 table3 p9 l16
    success-rate(harness, generation, rounds=5, pop=Scenarios, HarnessLLM[sng]) = -1.9% vs HarnessLLM[gpt41] @ p8 l60-62 c2 table3 p9 l16
    success-rate(harness, generation, rounds=10, pop=Scenarios, HarnessLLM[sng]) = -1.0% vs HarnessLLM[gpt41] @ p8 l60-62 c2 table3 p9 l16
    success-rate(harness, generation, rounds=0, pop=Scenarios, HarnessLLM[sef]) = -18.7% vs HarnessLLM[gpt41] @ p8 l70-76 c2 table3 p9 l16 -- simple error-fix prompt
      ~ because: prompt(error-fix, protected-regions) = absent @ fig9 p6 l65-66 c2 → errors(harness, fix-introduced) increasing-in distraction @ p6 l76-80 c2 → success-rate(harness, generation) decreasing-in distraction -- "LLMs may become distracted ... or introduce additional errors"
      success-rate(harness, generation, rounds=0, lib=prost-types, pop=Scenarios, HarnessLLM[sef]) = -67% vs HarnessLLM[gpt41] @ p8 l77 c2 table3 p9 l14 -- largest decline
      count(libraries, no-decrease, rounds=0, HarnessLLM[sef]) = 3/9 @ p8 l77-78 c2 table3 -- jpeg-decoder, tempfile, image-webp
    success-rate(harness, generation, rounds=3, pop=Scenarios, HarnessLLM[sef]) = -7.7% vs HarnessLLM[gpt41] @ p8 l79-80 c2 table3 p9 l16
    success-rate(harness, generation, rounds=5, pop=Scenarios, HarnessLLM[sef]) = -0.8% vs HarnessLLM[gpt41] @ p8 l79-80 c2 table3 p9 l16
    success-rate(harness, generation, rounds=10, pop=Scenarios, HarnessLLM[sef]) = -0.4% vs HarnessLLM[gpt41] @ p8 l79-80 c2 table3 p9 l16 -- §3.5 calls this prompt "not effective" (p6 l65-66 c2)
    success-rate(harness, generation, external-knowledge, pop=Scenarios, HarnessLLM[gpt41]) ? @ p6 l4-17 c1 -- external Kani knowledge "improving compilation success and reducing subsequent harness compilation overhead"; never isolated (SNG removes the whole CoT section)
    success-rate(harness, generation, fabricated-type-check, pop=Scenarios, HarnessLLM[gpt41]) ? @ p6 l80-85 c2 p1 l28-30 c1 -- the fabricated-type checker is not ablated on its own; SEF drops it together with the protected regions
  success-rate(harness, generation, rounds=10, HarnessLLM[sparse]) independent-of test-count @ p8 l79-81 c1 p8 l34-35 c2 table5 p9 l38-52 -- "Harness generation success is unaffected by sparse tests"; about 5 tests per library; no test
    success-rate(harness, generation, rounds=10, HarnessLLM[sparse]) = 100% vs HarnessLLM[gpt41] @ table5 p9 l50
    success-rate(harness, generation, rounds=3, HarnessLLM[sparse]) = 97.2% vs HarnessLLM[gpt41] @ p8 l34-35 c2 table5 p9 l50 -- "close to 100% within three attempts"; full workflow 97.3%
    success-rate(harness, generation, rounds=0, HarnessLLM[sparse]) = 72.9% vs HarnessLLM[gpt41] @ table5 p9 l50 -- full workflow 80.6%; the drop is not discussed
    count(tests, per-library, HarnessLLM[sparse]) = 5 @ table5 p9 l50 -- mean of #Tests; number of harnesses per library not reported
    count(scenarios, HarnessLLM[sparse]) < ? vs HarnessLLM[gpt41] @ p8 l35-36 c2 -- "scenario coverage decreased under sparse tests"; no number
  success-rate(harness, generation, pop=Scenarios, HarnessLLM[gpt41]) = 100% vs Autoharness @ §5.4 fig12 p9 l49-51 c2 abstract p1 l33-34 c1 p2 l33-35 c1 -- both tools given the same D_scen scenario functions
    because: support(nondet, user-defined-types, dependency-graph) = full @ p9 l26-29 c2 → success-rate(harness, generation, user-defined-types) increasing-in dependency-graph @ p9 l80-82 c1 p9 l23-24 c2 → success-rate(harness, generation) increasing-in dependency-graph
    assume: comparability(inputs, scenario-functions) = fair @ p9 l70-72 c1 -- the scenario functions come from HarnessLLM's own extraction
    success-rate(harness, generation, pop=Scenarios, Autoharness) = 41% @ fig12 p9 l49-51 c2 p9 l79-80 c1 -- "average generation success rate"; the abstract calls it success "on only 41% of those scenarios"
      success-rate(harness, generation, pop=Scenarios, lib=pdf-rs, Autoharness) = 7.41% @ p9 l76-77 c1 fig12 -- "failed to generate harnesses for 92.59%"
      success-rate(harness, generation, pop=Scenarios, lib=prost-types, Autoharness) = 66.67% @ p9 l77-79 c1 fig12 -- best library
      success-rate(harness, generation, pop=Scenarios, user-defined-types, Autoharness) = none @ p1 l28-31 c2 p9 l80-82 c1 p9 l23-24 c2 -- only types implementing kani::Arbitrary
  success-rate(harness, generation, rounds=10, pop=Libraries, HarnessLLM) independent-of llm @ §5.5 p9 l55-57 c2 fig13 p10 l4-34 c1 -- GPT-4.1, DS-V3, Claude-4, DS-R1 all reach 100%
    success-rate(harness, generation, rounds=0, pop=Libraries, HarnessLLM[dsr1]) = 82.67% vs max{HarnessLLM[claude4], HarnessLLM[dsv3], HarnessLLM[gpt41]} @ p9 l57-61 c2 fig13 p10 l16 c1 -- "led"
      ~ because: comprehension(guidelines, nondet) = superior @ p9 l65-69 c2 → success-rate(harness, generation, rounds=0) increasing-in comprehension -- "highlighting DS-R1's superior comprehension capabilities"; one data point per model
    success-rate(harness, generation, rounds=0, pop=Libraries, HarnessLLM[claude4]) = 70% @ p9 l61-63 c2 fig13 p10 l11 c1 -- text: "followed by Claude-4", although GPT-4.1 (80.06%) is second
    success-rate(harness, generation, rounds=0, pop=Libraries, HarnessLLM[dsv3]) = 67.44% vs min{HarnessLLM[claude4], HarnessLLM[dsr1], HarnessLLM[gpt41]} @ p9 l63 c2 fig13 p10 l22 c1 -- "the lowest"

bound(overhead(harness, generation))
  time(harness, generation, per-harness, HarnessLLM[gpt41]) = 145 s @ abstract p1 l32-33 c1 p2 l32-33 c1 p8 l41-43 c1 table6 p9 l73 c2 -- 2.42 minutes
    defines: generation time includes compiler execution and network latency (p8 l43 c1)
  cost(harness, generation, per-harness, HarnessLLM[gpt41]) = 0.03 USD @ p8 l44 c1 table6 p9 l75 c2
  attempts(harness, generation, per-library, rounds=10, HarnessLLM[gpt41]) = 46 @ p8 l37-39 c1 table3 p9 l16
    ! attempts(harness, generation, per-library, rounds=10, HarnessLLM[gpt41]) = 47.6 @ table3 p9 l7-15 -- #Generations column sums to 428; 428/9 = 47.6
  attempts(harness, generation, per-valid-harness, rounds=10, HarnessLLM[gpt41]) ≈ 1.4 @ p8 l38-39 c1 -- 428/294 = 1.46
  attempts(harness, generation, rounds=10, pop=Scenarios, HarnessLLM[sng]) = +28.3% vs HarnessLLM[gpt41] @ p8 l63-67 c2 table3 p9 l16 -- "Without the CoT guidance, the LLM needed more attempts"
    attempts(harness, generation, rounds=10, lib=lexical-util, pop=Scenarios, HarnessLLM[sng]) = +54% vs HarnessLLM[gpt41] @ p8 l64-65 c2 table3 p9 l13 -- "increased by over 54%"
  attempts(harness, generation, rounds=10, pop=Scenarios, HarnessLLM[sef]) = +23.9% vs HarnessLLM[gpt41] @ p8 l80-81 c2 p6 l76-78 c2 table3 p9 l16 -- "omitting these components ... can increase the number of generation attempts"
    attempts(harness, generation, rounds=10, lib=prost-types, pop=Scenarios, HarnessLLM[sef]) = +133% vs HarnessLLM[gpt41] @ table3 p9 l14
  time(harness, generation, per-harness, HarnessLLM) ∈ [145, 1526] s @ table6 p9 l72-77 c2 -- across the four LLMs
    time(harness, generation, per-harness, HarnessLLM[gpt41]) = 145 s vs min{HarnessLLM[dsv3], HarnessLLM[claude4], HarnessLLM[dsr1]} @ p10 l47 c1 table6 p9 l73 c2 -- "shortest"
    time(harness, generation, per-harness, HarnessLLM[claude4]) = 188 s @ table6 p9 l73 c2
    time(harness, generation, per-harness, HarnessLLM[dsv3]) = 353 s @ table6 p9 l73 c2
    time(harness, generation, per-harness, HarnessLLM[dsr1]) = 1526 s vs max{HarnessLLM[gpt41], HarnessLLM[dsv3], HarnessLLM[claude4]} @ p10 l41-45 c1 table6 p9 l73 c2 -- "the longest"
      because: model(reasoning) = only-dsr1 @ p10 l43 c1 → tokens(reasoning-steps) = high @ p10 l43-45 c1 → time(harness, generation) increasing-in reasoning-steps
  cost(harness, generation, per-harness, HarnessLLM) ∈ [0.004, 0.05] USD @ table6 p9 l75 c2 -- "token cost"
    cost(harness, generation, per-harness, HarnessLLM[claude4]) = 0.05 USD vs max{HarnessLLM[gpt41], HarnessLLM[dsv3], HarnessLLM[dsr1]} @ p9 l81-82 c2 p10 l39 c1 -- "the highest"
    cost(harness, generation, per-harness, HarnessLLM[dsv3]) = 0.004 USD vs min{HarnessLLM[gpt41], HarnessLLM[claude4], HarnessLLM[dsr1]} @ p10 l39-41 c1 -- "the lowest"
    cost(harness, generation, per-harness, HarnessLLM[dsr1]) = 0.04 USD @ table6 p9 l75 c2

find(bugs)
  bugs(memory-safety, pdf-rs, HarnessLLM[gpt41]) = 6 @ abstract p1 l34-37 c1 p2 l35-37 c1 p2 l65-69 c1 p8 l46-49 c1 table4 p9 l23-30 p11 l48-50 c1 -- pdf-rs 0.9.0; Kani run on the generated harnesses; the other eight libraries' outcomes are not reported
    note: Table 4's types are arithmetic overflow (1), out-of-bound access (4) and not-a-char-boundary (1): runtime panics of bounds- and overflow-checked Rust; no bug is shown to lie in unsafe code, yet all six are called memory safety bugs
    count(bugs, fixed, pdf-rs, HarnessLLM[gpt41]) = 5/6 @ p2 l67 c1 p8 l48-49 c1 table4 p9 l24-29 -- Decoder::key still under developer review
    count(bugs, out-of-bound, pdf-rs, HarnessLLM[gpt41]) = 4/6 @ table4 p9 l25-28
    count(bugs, arith-overflow, pdf-rs, HarnessLLM[gpt41]) = 1/6 @ table4 p9 l24
    count(bugs, char-boundary, pdf-rs, HarnessLLM[gpt41]) = 1/6 @ table4 p9 l29
    bugs(memory-safety, pdf-rs, utf16be-to-string-lossy, HarnessLLM[gpt41]) = shown @ fig10 fig11 p8 l50-64 c1 -- u16::from_be_bytes([w[0], w[1]]) on chunks(2); the paper says data shorter than 2 bytes, but any odd length leaves a 1-byte chunk
      because: length(slice, nondet) < 10 @ fig11 p8 l56-59 c1 → access(chunk, second-byte) = out-of-bound @ p8 l53-55 c1 → bugs(memory-safety) ≥ 1
      unless: bound(unwind) = too-small @ p2 l15-18 c2 p8 l61-64 c1 -- run with --unwind 10 --no-unwinding-checks; small bounds "may miss genuine bugs"

provide(coverage)
  coverage(statement, harness, HarnessLLM) ? @ §6 p10 l74-76 c1 -- "the statement coverage can be guaranteed"; not measured
    because: arguments(harness, symbolic) = unconstrained @ p10 l74-75 c1 → coverage(statement, harness) = guaranteed
    unless: bound(unwind, loops) = finite @ p2 l14-18 c2 p8 l61-64 c1 p10 l77-79 c1 -- BMC needs loop and slice-length bounds; the bug run disables unwinding checks
  coverage(scenarios, harness, HarnessLLM) depends-on test-comprehensiveness @ p10 l69-73 c1 -- "depends on the comprehensiveness of the existing test cases"; illustrated only by the sparse-test run
  bounds(slice-length, llm-inferred, HarnessLLM) = shown @ p10 l77-79 c1 fig11 p8 l56-59 c1 -- the LLM chose SLICE_MAX_LEN = 10
    unless: bounds(bmc, appropriate) = open-problem @ p10 l5-14 c2 -- "Providing appropriate bounds remains a challenge for BMCs"

bound(share(code, macro-generated))
  share(code, macro-generated, rust) ? @ p10 l16-24 c2 -- "macros make up a small portion of most Rust codebases, so this limitation has minimal impact on the results"; asserted

reduce(misuse(api, harness))
  misuse(api, harness, HarnessLLM) ? vs [29, 55] @ p10 l60-68 c1 -- vs LLM fuzzing-harness generators: "greatly mitigating misuse issues"; no misuse count, no fuzzing baseline run
    because: scenarios(calling, test-derived) = realistic @ p10 l63-64 c1 → misuse(api, harness) decreasing-in realism

improve(robustness(scenario-extraction))
  robustness(scenario-extraction, generics-closures, approach=llm) > ? vs approach=mir-pass @ p3 l44-50 c2 p10 l50-59 c1 -- LLMs "handle these challenges smoothly"; custom LLVM/MIR passes "frequently break across different Rustc or LLVM versions"; no comparison run
