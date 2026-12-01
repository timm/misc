paper: evoc2rust_a_skeleton_guided_framewor
title: EvoC2Rust: A Skeleton-guided Framework for Project-Level C-to-Rust Translation
venue: ICSE 2026 (the paper's own footer says ICSE-SEIP '26, p1 l34-36 c2)
paper-version: arXiv 2508.04295v4
system: EvoC2Rust
name: system EvoC2Rust — skeleton-guided C-to-Rust project translator: rule-based metadata-to-skeleton construction with type-checked stub functions, LLM module translation augmented with retrieved feature-mapping patterns, then a bracket / rule / LLM repair cascade
name: config deepseek — DeepSeek-V3 backbone
name: config qwen — Qwen3-32B backbone
name: config norepair3 — ablation w/o Repair#3 (LLM refinement)
name: config norepair23 — ablation w/o Repair#2-3 (rule-based repair and LLM refinement)
name: config norepair13 — ablation w/o Repair#1-3 (all three repairs)
name: config nofm — ablation w/o feature mapping; evaluated only together with norepair13 (Table 6 last row)
name: baseline C2Rust — rule-based transpiler from Clang AST (immunant c2rust) [1]
name: baseline C2SaferRust — hybrid: C2Rust plus LLM post-processing and test-driven optimisation, 5 iterations [30]
name: baseline SelfRepair — Self-Repair [23]: multi-agent file-level translation with compile/test feedback, 3 rounds
name: baseline Tymcrat — type-migrating LLM translation, 4 candidate signatures per function [19]
name: baseline DirectPrompting — zero-shot LLM prompting, run inside EvoC2Rust's project skeleton
name: baseline Shiraishi — context-aware code segmentation for project-level C-to-Rust [39]
name: baseline Syzygy — dual code-test C-to-Rust translation [37]
name: baseline RustMap — project-scale C-to-Rust migration via program analysis and LLM [6]
name: benchmark vivobench — Vivo-Bench [42]: 19 algorithmic C projects from the 2025 Vivo C-to-Rust competition
name: benchmark c2rbench — C2R-Bench: six Huawei production projects (avl, bzp, md5, sha256, rapidlz, cmptlz), introduced by the paper
name: benchmark repotransbench — RepoTransBench [44]: 10 larger GitHub projects used for RQ4
name: term icomp-rate — ICompRate: share of translated modules that compile when integrated step-wise into the skeleton
name: term acc-rate — AccRate, line acceptance rate: precision (correct lines of initial output) and recall (their preservation in the final code) against a manually repaired reference
name: term safe-rate — SafeRate: share of generated Rust code free of unsafe functions or blocks
name: term fcomp-rate — FCompRate: share of fill-in-the-blank generated modules that compile
name: term test-rate — TestRate: share of fill-in-the-blank generated modules that pass all unit tests
name: term pp — percentage points; the paper writes these differences as "%"
name: term mean-benchmarks — the mean of the Vivo-Bench and C2R-Bench rows of Table 4 (reproduced from the table: e.g. ICompRate 96.92 vs Tymcrat 79.685)
pop: VivoProjects — Vivo-Bench C projects, 38 files, 113 top-level tests n=19 sampling=competition
pop: C2RProjects — C2R-Bench Huawei production projects, 63 files, 8,170 LoC, 222 tests n=6 sampling=convenience
pop: RepoProjects — RepoTransBench projects of 9,973-91,588 LoC n=10 sampling=unspecified
family: technique — technique, concurrency, features, patterns, effectiveness, success-rate, availability
family: translation — translation, icomp-rate, acc-rate, safe-rate, fcomp-rate, test-rate
family: benchmark — count, loc, files, tests, reference
family: contribution — contribution, rank, icomp-rate, fcomp-rate, test-rate, safe-rate, comp-rate
family: scalability — scalability, icomp-rate, safe-rate, sec-per-loc, loc
family: generality — generality, parameters
family: safety — safety, safe-rate

novel(technique)
  novel(technique(translation, c-to-rust, project-level))
    technique(translation, c-to-rust, project-level, skeleton-guided, EvoC2Rust) = first vs Shiraishi, Syzygy, RustMap, SelfRepair, Tymcrat @ p2 l58-60 c2 §6.2 p10 l63-69 c2 p10 l72 c2 -- "a novel skeleton-guided framework"; prior project-level methods translate in dependency order and need complete dependency contexts

propose(technique)
  propose(technique(translation, c-to-rust, project-level))
    technique(translation, c-to-rust, project-level, skeleton-guided, EvoC2Rust) ? @ abstract p1 l31-43 c1 fig1 p2 l32 §2 p3 l17-25 c1 -- three stages: skeleton construction, module translation with feature mappings, post-generation repair
      because: skeleton(rust, stubs) = compilable @ §2.1 p3 l49-57 c1 → errors(dependencies, cascading) = avoided @ p3 l30-32 c1 p3 l58-61 c1 → technique(translation, c-to-rust, project-level) = enabled
      assume: leakage(pretraining, c2rbench) = absent @ p9 l30-34 c2 -- industrial projects are taken to be unseen by the LLMs; not checked
      unless: threading(project) = multi @ p9 l36-42 c2 -- benchmarks are single-threaded, user-space, ISO C library only
    concurrency(translation, c-to-rust, project-level, skeleton-guided, EvoC2Rust) ? @ p10 l66-69 c2 -- "Beyond enabling concurrent processing, this design also enhances correctness by isolating the LLM from cross-module dependencies"; neither measured
    features(translation, c-to-rust, project-level, mapping, safety-preserving, EvoC2Rust) = 7 @ p2 l63-66 c1 §2.2 p3 l28-29 c2 -- the intro's seven (types, macros, functions, operators, syntax structures, globals, variadics) differ from §2.2's seven (adds type conversion, merges macro/function)
    patterns(translation, c-to-rust, project-level, retrieved, EvoC2Rust) = 10 @ §3.4 p6 l57-59 c1 p4 l14-21 c2 -- top-10 by BGE-M3 cosine similarity; patterns "distilled from senior practitioners" (p4 l10-13 c2)
    availability(translation, c-to-rust, project-level, source, EvoC2Rust) = released @ p2 l67-68 c2 -- source code and experimental data on GitHub
  propose(technique(repair, compilation))
    technique(repair, compilation, cascade, EvoC2Rust) ? @ §2.3 p4 l31-37 c2 p4 l48-65 c2 p5 l17-27 c1 -- bracket repair, regex rule-based repair, LLM refinement; a candidate is kept only if it lowers the error count; 5 and 3 round limits (p6 l58-61 c1)
      because: errors(syntax, brackets) = persistent @ p4 l41-43 c2 → diagnostics(compiler, repair) = obscured @ p4 l44-47 c2 → technique(repair, compilation) = bracket-first
    effectiveness(repair, compilation, order=rules-then-llm, EvoC2Rust) ? vs order=rules-only, order=llm-only @ p4 l38-41 c2 -- "A hybrid strategy—applying rules first, followed by LLM refinement—yields the best results"; no comparison reported
    success-rate(repair, compilation, llm, typeless-cast, EvoC2Rust) ? @ p3 l51-55 c2 -- the typeless cast() "substantially increases the success rate of LLM-driven optimization"; not measured

provide(safety)
  provide(safety(translation, c-to-rust))
    safety(translation, c-to-rust, casts, integer-to-pointer, EvoC2Rust) = disallowed @ p3 l44-48 c2 -- pointer-to-integer casts allowed
    safety(translation, c-to-rust, globals, EvoC2Rust) ? @ p4 l56-63 c1 -- Global<T> wrapper with an internal Mutex "avoiding the need for unsafe code blocks"
    safety(translation, c-to-rust, library-functions, EvoC2Rust) ? @ p3 l56-61 c2 p4 l32-33 c1 -- malloc, free, memcpy mapped to safe abstractions rather than unsafe primitives

improve(translation)
  improve(translation(c-to-rust, project-level))
    translation(c-to-rust, project-level, EvoC2Rust) ? vs C2Rust, C2SaferRust, SelfRepair, Tymcrat, DirectPrompting @ abstract p1 l44-46 c1 p2 l44-47 c2 §4.1 p6 l72-74 c1 p6 l4-6 c2 p6 l53-57 c2 -- "superior", "surpasses all baseline methods", "highest overall performance"; "overall" is never reduced to one number
      ! icomp-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek]) = 93.84 % vs C2Rust @ table4 p7 l23 l29 -- C2Rust and C2SaferRust reach 99.28%; on Vivo-Bench both tie EvoC2Rust at 100%, and C2Rust's precision (100) beats EvoC2Rust's 99.83
    icomp-rate(c-to-rust, project-level, mean-benchmarks, EvoC2Rust[deepseek]) ? vs C2Rust, C2SaferRust @ p2 l52-53 c2 -- "while maintaining competitive performance in terms of compilation and line acceptance rates" against rule-based tools
  increase(icomp-rate(c-to-rust, project-level))
    icomp-rate(c-to-rust, project-level, mean-benchmarks, EvoC2Rust[deepseek]) = +17.24 pp vs Tymcrat @ abstract p1 l47-48 c1 -- "17.24% in syntax accuracy" over "the strongest LLM-based baseline"; reproduced from Table 4 as 96.92 - 79.685
    icomp-rate(c-to-rust, project-level, mean-benchmarks, EvoC2Rust[deepseek]) ∈ [17.24, 50.84] pp vs Tymcrat, SelfRepair, DirectPrompting @ p2 l48-49 c2
    icomp-rate(c-to-rust, project-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[deepseek]) = 100 % @ table4 p7 l16
      icomp-rate(c-to-rust, project-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[deepseek]) ∈ [12.65, 64.51] pp vs Tymcrat, SelfRepair, DirectPrompting @ p6 l23-25 c2
    icomp-rate(c-to-rust, project-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[qwen]) = 87.65 % @ table4 p7 l21
    icomp-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek]) = 93.84 % @ table4 p7 l29 p6 l29-31 c2
      icomp-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek]) ∈ [21.82, 44.63] pp vs Tymcrat, SelfRepair, DirectPrompting @ p6 l31-33 c2 -- "The performance gap widens on the complex C2R-Bench"
      icomp-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek]) = +44.63 pp vs SelfRepair @ p6 l40-42 c2
        icomp-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, SelfRepair[deepseek]) = 49.21 % @ table4 p7 l26
          because: context(llm, file-level) > limit @ p6 l42-44 c2 → truncation(code, generated) = frequent @ p6 l44 c2 → icomp-rate(c-to-rust, project-level) = reduced
      icomp-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek]) = +21.82 pp vs Tymcrat @ p6 l44-46 c2
        icomp-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, Tymcrat[deepseek]) = 72.02 % @ table4 p7 l27
          because: guidance(translation, expert-derived) = absent @ p6 l46-49 c2 → icomp-rate(c-to-rust, project-level) = constrained
    icomp-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[qwen]) = 82.35 % @ table4 p7 l34
      icomp-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[qwen]) = +42.95 pp vs SelfRepair @ p6 l42 c2
      icomp-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[qwen]) = +11.79 pp vs Tymcrat @ p6 l45-46 c2
    icomp-rate(c-to-rust, project-level, mean-benchmarks-models, DirectPrompting) = 38.42 % @ p6 l49-51 c2 -- "performs poorest"; mean of its four Table 4 rows
      because: gap(linguistic, c-rust) = inherent @ p6 l51-52 c2 → icomp-rate(c-to-rust, project-level) = low
  increase(acc-rate(c-to-rust, project-level))
    acc-rate(c-to-rust, project-level, mean-benchmarks, EvoC2Rust[deepseek]) = +14.32 pp vs Tymcrat @ abstract p1 l48 c1 -- "14.32% in semantic accuracy"; reproduced as the mean of precision and recall over both benchmarks, 98.65 - 84.33
    acc-rate(c-to-rust, project-level, mean-benchmarks, EvoC2Rust[deepseek]) ∈ [14.32, 44.79] pp vs Tymcrat, SelfRepair, DirectPrompting @ p2 l49-50 c2
    acc-rate(c-to-rust, project-level, vivobench, precision, pop=VivoProjects, n=19, EvoC2Rust[deepseek]) = 99.83 % @ table4 p7 l16
    acc-rate(c-to-rust, project-level, vivobench, recall, pop=VivoProjects, n=19, EvoC2Rust[deepseek]) = 99.86 % @ table4 p7 l16
    acc-rate(c-to-rust, project-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[deepseek]) ∈ [7.57, 46.30] pp vs Tymcrat, SelfRepair, DirectPrompting @ p6 l25-27 c2 -- mean of precision and recall
    acc-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek]) > 97 % @ p6 l33 c2 table4 p7 l29 -- precision 97.56, recall 97.34
      acc-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek]) = +54.38 pp vs SelfRepair @ p6 l40-42 c2 -- SelfRepair recall is 13.79
    ! acc-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[qwen]) = +55.66 pp vs SelfRepair @ p6 l42 c2 -- Table 4 (p7 l31 l34) gives (85.75+82.59)/2 - (45.38+10.65)/2 = 56.16
    acc-rate(c-to-rust, project-level, precision, mean-benchmarks-models, DirectPrompting) = 39.13 % @ p6 l50-51 c2
    acc-rate(c-to-rust, project-level, recall, mean-benchmarks-models, DirectPrompting) = 40.64 % @ p6 l50-51 c2
  increase(safe-rate(c-to-rust, project-level))
    safe-rate(c-to-rust, project-level, mean-benchmarks, EvoC2Rust[deepseek]) = +43.59 pp vs C2SaferRust @ abstract p1 l49-50 c1 -- "43.59% higher code safety rate than the best rule-based tool"; reproduced as 97.705 - 54.12
    safe-rate(c-to-rust, project-level, mean-benchmarks, EvoC2Rust[deepseek]) ∈ [43.59, 96.79] pp vs C2SaferRust, C2Rust @ p2 l51-52 c2
    safe-rate(c-to-rust, project-level, EvoC2Rust[deepseek]) ? vs SelfRepair, Tymcrat, DirectPrompting @ p2 l50-51 c2 -- "marginally better code safety"; Table 4 margins 0.12-20.91 pp
    safe-rate(c-to-rust, project-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[deepseek]) = 98.00 % @ table4 p7 l16 p6 l27-29 c2
      because: mappings(feature, translation) = safety-guaranteed @ p6 l17-19 c2 → unsafe-code(generated) = prevented @ p6 l16-17 c2 → safe-rate(c-to-rust, project-level) = high
    safe-rate(c-to-rust, project-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[qwen]) = 98.22 % @ table4 p7 l21
    safe-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek]) = 97.41 % @ table4 p7 l29
    safe-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[qwen]) = 97.40 % @ table4 p7 l34
    safe-rate(c-to-rust, project-level, vivobench, pop=VivoProjects, n=19, C2Rust) = 0 % @ table4 p7 l10 p6 l11-12 c2
    safe-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, C2Rust) = 1.83 % @ table4 p7 l23 p6 l11-12 c2
    safe-rate(c-to-rust, project-level, vivobench, pop=VivoProjects, n=19, C2SaferRust) = 60.00 % @ table4 p7 l11 p6 l12-13 c2
    safe-rate(c-to-rust, project-level, c2rbench, pop=C2RProjects, n=6, C2SaferRust) = 48.24 % @ table4 p7 l24 p6 l12-13 c2

characterize(safety)
  characterize(safe-rate(c-to-rust, project-level))
    safe-rate(c-to-rust, project-level, syntactic-translation) ≤ 60 % @ p6 l13-15 c2 -- "confirms that syntactic translation, even with LLM post-processing, fails to reliably meet Rust's safety requirements"; generalised from C2Rust and C2SaferRust

improve(generality)
  improve(generality(c-to-rust, models))
    generality(c-to-rust, models, EvoC2Rust) = 2/2 models @ p6 l33-37 c2 p6 l67-70 c2 -- the Table 4 trend "is also observed with the Qwen3-32B model"; "model-agnostic applicability"
      unless: models(evaluated) = 2 @ p9 l23-27 c2 -- only DeepSeek-V3 and Qwen3-32B, for resource reasons
    parameters(c-to-rust, models, backbone=qwen) ≈ 0.05× vs backbone=deepseek @ p6 l68 c2 -- "20× fewer parameters"

improve(translation)
  increase(fcomp-rate(c-to-rust, module-level))
    fcomp-rate(c-to-rust, module-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek]) = 92.25 % @ table5 p8 l16 c1 p2 l54-56 c2 p6 l66-67 c2 -- subtotal over the six projects
    fcomp-rate(c-to-rust, module-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[deepseek]) = 99.07 % @ table5 p8 l9 c1
      ! fcomp-rate(c-to-rust, module-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[deepseek]) = 100 % @ p6 l65-66 c2 -- the text's "100% compilation and 99.07% test pass rates"; Table 5 gives FCompRate 99.07, TestRate 98.50
    fcomp-rate(c-to-rust, module-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[qwen]) = 80.63 % @ table5 p8 l28 c1 p6 l68-70 c2
    fcomp-rate(c-to-rust, module-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[qwen]) = 87.65 % @ table5 p8 l20 c1
    ! fcomp-rate(c-to-rust, module-level, models=both, EvoC2Rust) ∈ [92.25, 100] % @ p7 l50-58 c1 -- RQ2 answer, "across model scales"; Qwen3-32B gives 80.63% and 87.65%, outside the range
  increase(test-rate(c-to-rust, module-level))
    test-rate(c-to-rust, module-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek]) = 89.53 % @ table5 p8 l16 c1 p2 l54-56 c2 p6 l66-67 c2
    test-rate(c-to-rust, module-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[deepseek]) = 98.50 % @ table5 p8 l9 c1
      ! test-rate(c-to-rust, module-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[deepseek]) = 99.07 % @ p6 l65-66 c2 -- Table 5 gives 98.50; 99.07 is its FCompRate
    test-rate(c-to-rust, module-level, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[qwen]) = 77.91 % @ table5 p8 l28 c1 p6 l68-70 c2
    test-rate(c-to-rust, module-level, vivobench, pop=VivoProjects, n=19, EvoC2Rust[qwen]) = 84.57 % @ table5 p8 l20 c1
    test-rate(c-to-rust, module-level, models=both, EvoC2Rust) ∈ [77.91, 99.07] % @ p7 l50-58 c1 -- RQ2 answer; the upper end is the text's, not Table 5's (98.50)
  correlate(test-rate(c-to-rust, module-level))
    test-rate(c-to-rust, module-level, EvoC2Rust) correlates-with fcomp-rate @ p6 l71-73 c2 -- "strong correlation ... modules that compile correctly generally also pass functional tests"; no coefficient
      because: mapping(feature, translation) = prevents-semantic-errors @ p7 l38-39 c1 → repair(compiler-guided) = logically-sound @ p7 l39-40 c1 → test-rate(c-to-rust, module-level) correlates-with fcomp-rate
  explain(test-rate(c-to-rust, module-level))
    test-rate(c-to-rust, module-level, EvoC2Rust) decreasing-in complexity @ p7 l41-44 c1 -- "project complexity significantly impacts translation quality"; no test
      because: control-flow(project, data-dependencies) = intricate @ p7 l42-43 c1 → comprehension(llm, code) = challenged @ p7 l43-44 c1 → test-rate(c-to-rust, module-level) decreasing-in complexity
      test-rate(c-to-rust, module-level, c2rbench, project=cmptlz, EvoC2Rust[deepseek]) = 86.35 % @ table5 p8 l15 c1 p7 l44-46 c1
      ! test-rate(c-to-rust, module-level, c2rbench, project=cmptlz, EvoC2Rust[qwen]) = 70.79 % @ p7 l45-46 c1 -- Table 5 (p8 l27 c1) gives TestRate 68.89; 70.79 is cmptlz's Qwen FCompRate
      test-rate(c-to-rust, module-level, c2rbench, project=sha256, EvoC2Rust[deepseek]) = 100 % @ table5 p8 l13 c1 p7 l46-47 c1 -- "attains optimal 100% pass rates"; with Qwen3-32B it is 90.91%

explain(contribution)
  explain(contribution(component))
    contribution(component, feature-mapping, EvoC2Rust) ? @ §4.3 p7 l47-61 c2 -- "the most impactful component"; its only ablation removes it on top of all three repairs
      because: patterns(transformation, predefined) = c-idioms-to-safe-rust @ p7 l59-61 c2 → constructs(c-rust, absent-counterparts) = bridged @ p7 l58-59 c2 → contribution(component, feature-mapping) = essential
      rank(component, feature-mapping, c2rbench, EvoC2Rust[deepseek]) = 1 @ p7 l48-50 c2 p8 l52-55 c1
      icomp-rate(component, feature-mapping, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,nofm,norepair13]) = 56.67 % vs EvoC2Rust[deepseek,norepair13] @ table6 p9 l12-13 p7 l50-53 c2 -- from 74.29%
      fcomp-rate(component, feature-mapping, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,nofm,norepair13]) = 33.00 % vs EvoC2Rust[deepseek,norepair13] @ table6 p9 l12-13 p7 l52-53 c2 -- from 81.06%
      test-rate(component, feature-mapping, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,nofm,norepair13]) = 30.27 % vs EvoC2Rust[deepseek,norepair13] @ table6 p9 l12-13 p7 l55-57 c2 -- from 79.91%
      safe-rate(component, feature-mapping, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,nofm,norepair13]) = 82.43 % vs EvoC2Rust[deepseek,norepair13] @ table6 p9 l12-13 p8 l47-50 c1 -- from 97.21%; "only when both feature mapping and repairs are disabled does safety drop sharply"
    contribution(component, repair-chain, EvoC2Rust) ? @ p7 l62-65 c2 p8 l55-57 c1 -- "the cascading repair chain also facilitates C-to-Rust translation"
      note: components were removed in reverse order (LLM refinement first) because later repairs consume earlier repairs' output (p7 l40-46 c2)
      icomp-rate(component, repair-chain, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,norepair13]) = -19.55 pp vs EvoC2Rust[deepseek] @ table6 p9 l12 p7 l64-65 c2
      fcomp-rate(component, repair-chain, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,norepair13]) = -11.19 pp vs EvoC2Rust[deepseek] @ table6 p9 l12 p7 l65 c2
      test-rate(component, repair-chain, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,norepair13]) = -9.62 pp vs EvoC2Rust[deepseek] @ table6 p9 l12 p7 l65 c2
    contribution(component, rule-based-repair, EvoC2Rust) ? @ p8 l32-34 c1
      rank(component, rule-based-repair, repairs, c2rbench, EvoC2Rust[deepseek]) = 1 @ p8 l32 c1 -- "contributes most significantly" of the three repairs
      comp-rate(component, rule-based-repair, c2rbench, pooled=icomp-fcomp, pop=C2RProjects, n=6, EvoC2Rust[deepseek,norepair23]) = -9.68 pp vs EvoC2Rust[deepseek,norepair3] @ p8 l32-34 c1 table6 p9 l10-11 -- "raising the compilation pass rate by 9.68% ... on average"; the mean of ICompRate +14.33 and FCompRate +5.02 -- SPECFAIL:NO-MEASURE
      test-rate(component, rule-based-repair, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,norepair23]) = -4.45 pp vs EvoC2Rust[deepseek,norepair3] @ p8 l34 c1 table6 p9 l10-11
    contribution(component, bracket-repair, EvoC2Rust) ? @ table6 p9 l11-12 -- not discussed in the text
      icomp-rate(component, bracket-repair, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,norepair13]) = -0.95 pp vs EvoC2Rust[deepseek,norepair23] @ table6 p9 l11-12 -- 75.24 to 74.29; FCompRate -1.15, TestRate -1.01
    contribution(component, llm-refinement, EvoC2Rust) ? @ p8 l36-40 c1
      icomp-rate(component, llm-refinement, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,norepair3]) = -4.27 pp vs EvoC2Rust[deepseek] @ table6 p9 l10 p8 l36-38 c1 -- "further enhances syntactic correctness by 4.27%"
      ! test-rate(component, llm-refinement, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,norepair3]) = -8.98 pp vs EvoC2Rust[deepseek] @ p8 l38 c1 -- "semantic correctness by 8.98%"; Table 6 (p9 l10) gives TestRate -4.16 and FCompRate -5.02
      safe-rate(component, llm-refinement, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek,norepair3]) = -0.01 pp vs EvoC2Rust[deepseek] @ table6 p9 l10 p8 l38-40 c1 -- "without compromising code safety"
    safe-rate(component, c2rbench, pop=C2RProjects, n=6, EvoC2Rust[deepseek]) ∈ [97.21, 97.46] % @ p8 l41-43 c1 table6 p9 l9-12 -- "around 97% across nearly all ablation settings"
      because: mapping(feature, translation) = encapsulates-low-level-operations @ p8 l43-47 c1 → safe-rate(component) ≈ 97 %

improve(scalability)
  improve(scalability(c-to-rust, project-level))
    scalability(c-to-rust, project-level, large, EvoC2Rust[deepseek]) ? @ p8 l42-48 c2 -- RQ4 answer: "strong scalability ... without performance collapse"
      unless: dependencies(functions, third-party) = present @ p8 l64-67 c1 -- such functions are excluded; only ISO C standard library dependencies are supported
    loc(c-to-rust, project-level, repotransbench, per-project, pop=RepoProjects) ∈ [9973, 91588] LoC @ §4.4 p8 l61-64 c1
    icomp-rate(c-to-rust, project-level, repotransbench, pop=RepoProjects, n=10, EvoC2Rust[deepseek]) = 75.61 % @ p8 l67-69 c1 -- "acceptable performance"; line acceptance not reported because verified references are too costly (p8 l69-71 c1)
    safe-rate(c-to-rust, project-level, repotransbench, pop=RepoProjects, n=10, EvoC2Rust[deepseek]) = 96.20 % @ p8 l69 c1
    icomp-rate(c-to-rust, project-level, all-benchmarks, EvoC2Rust) decreasing-in loc @ fig2 p9 l17-32 c1 p8 l7-9 c2 -- "a clear negative correlation with project size"; Vivo-Bench, C2R-Bench and RepoTransBench pooled
      icomp-rate(c-to-rust, project-level, all-benchmarks, loc=le500, EvoC2Rust) = 100 % @ fig2 p9 l17-32 c1 p8 l9-10 c2
      icomp-rate(c-to-rust, project-level, all-benchmarks, loc=gt10000, EvoC2Rust) ≈ 69 % @ fig2 p9 l17-32 c1 p8 l10-11 c2 -- "it does not collapse"
        because: skeleton(rust, inter-module-dependencies) = managed @ p8 l11-13 c2 → icomp-rate(c-to-rust, project-level) ≈ 69 %
    safe-rate(c-to-rust, project-level, all-benchmarks, EvoC2Rust) ≈ 97 % @ fig2 p9 l17-32 c1 p8 l14-16 c2 -- "consistently high ... across all project sizes"
    safe-rate(c-to-rust, project-level, all-benchmarks, EvoC2Rust) increasing-in loc @ fig2 p8 l16 c2 -- "a slight improvement in larger projects"
      because: unsafe-code(mappings, encapsulated) = fixed-set @ p8 l17-20 c2 → share(unsafe-code, project) decreasing-in loc @ p8 l20-22 c2 → safe-rate(c-to-rust, project-level) increasing-in loc
      note: this mechanism says the "safety-guaranteed" mappings themselves contain a fixed set of unsafe blocks, so SafeRate < 100% by construction
    sec-per-loc(c-to-rust, project-level, all-benchmarks, EvoC2Rust) ∈ [0.35, 0.85] s @ fig3 p9 l34-49 c1 p8 l24-28 c2 -- seconds per line of code
      stat: mean=0.63
    sec-per-loc(c-to-rust, project-level, all-benchmarks, loc=gt5000, EvoC2Rust) ≈ 0.55 s @ fig3 p8 l28-30 c2 -- "efficiency stabilizes"
    sec-per-loc(c-to-rust, project-level, all-benchmarks, EvoC2Rust) independent-of loc @ p8 l30-32 c2 -- "no correlation with code length"; no coefficient
    sec-per-loc(c-to-rust, project-level, all-benchmarks, EvoC2Rust) depends-on refinement-iterations @ p8 l32-39 c2
      because: complexity(code, project) = project-specific @ p8 l37-39 c2 → iterations(llm-refinement) depends-on complexity @ p8 l35-37 c2 → sec-per-loc(c-to-rust, project-level) depends-on refinement-iterations

characterize(errors)
  characterize(errors(translation, c-to-rust, function))
    errors(translation, c-to-rust, function, rb-tree-rotate, interface-mismatch, DirectPrompting) = shown @ §4.5 fig4 p10 l4-25 p8 l59-64 c2 -- a raw pointer passed where &mut is required, plus unsafe blocks
      because: context(project-wide) = missing @ p8 l62 c2 → errors(translation, c-to-rust, function) = interface-mismatch
    errors(translation, c-to-rust, function, rb-tree-rotate, ownership, SelfRepair) = shown @ fig4 p10 l29-51 p8 l64-68 c2 -- Box<T> refactoring introduces a use of a moved value
    errors(translation, c-to-rust, function, rb-tree-rotate, EvoC2Rust) = 0 @ fig4 p10 l29-51 p8 l69 c2 p9 l52-57 c1 -- "a correct and safe translation"; one function
      because: pointer(smart, unified) = ptr-generic @ p8 l70-72 c2 → cast(method, flexible) = used @ p9 l52-54 c1 → errors(translation, c-to-rust, function) = 0

propose(benchmark)
  propose(benchmark(translation, c-to-rust, industrial))
    count(benchmark, translation, c-to-rust, industrial, c2rbench, projects) = 6 @ §3.2 p5 l52-58 c2 table3 p5 l8-14 -- Huawei single-threaded user-space applications
    files(benchmark, translation, c-to-rust, industrial, c2rbench, pop=C2RProjects) = 63 @ table3 p5 l14
    loc(benchmark, translation, c-to-rust, industrial, c2rbench, pop=C2RProjects) = 8170 LoC @ table3 p5 l14
      ! loc(benchmark, translation, c-to-rust, industrial, c2rbench, per-file, pop=C2RProjects) ∈ [280, 3724] LoC @ p5 l57 c2 -- the text says "per file"; Table 3's 280 and 3,724 are whole projects (sha256: 2 files, cmptlz: 25 files)
    tests(benchmark, translation, c-to-rust, industrial, c2rbench, pop=C2RProjects) = 222 @ table3 p5 l14 p5 l60 c2
    reference(benchmark, translation, c-to-rust, industrial, c2rbench, pop=C2RProjects) = human-llm @ p5 l58-60 c2 p6 l62-67 c1 p9 l66-69 c1 -- three senior engineers, LLM-assisted, repaired with Claude Sonnet 4 until tests pass; the AccRate ground truth -- SPECFAIL:EVIDENCE-KIND
characterize(benchmark)
  characterize(benchmark(translation, c-to-rust, open-source))
    count(benchmark, translation, c-to-rust, open-source, vivobench, projects) = 19 @ p5 l46-48 c2 table3 p5 l7
    tests(benchmark, translation, c-to-rust, open-source, vivobench, pop=VivoProjects) = 113 @ p5 l48-51 c2 table3 p5 l7
    ! loc(benchmark, translation, c-to-rust, open-source, vivobench, per-file, pop=VivoProjects) ∈ [33, 630] LoC @ p5 l48 c2 -- Table 3 (p5 l7) gives LoC 80-917

characterize(prevalence)
  characterize(share(vulnerabilities, high-severity))
    share(vulnerabilities, high-severity, memory-safety, industry) ≈ 70 % @ p1 l43-46 c2 -- cited from Google and Microsoft reports [28]

characterize(loc(programs, translation, c-to-rust))
  loc(programs, translation, c-to-rust, prior-approaches, effective) ≤ 100 LoC @ p2 l58-60 c1 -- "existing approaches tend to perform well only on small-scale programs (e.g., ≤100 LoC)"; cited [11, 12]
