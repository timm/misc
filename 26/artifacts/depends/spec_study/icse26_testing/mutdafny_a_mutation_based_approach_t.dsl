paper: mutdafny_a_mutation_based_approach_t
title: MutDafny: A Mutation-Based Approach to Assess Dafny Specifications
venue: arXiv:2511.15403v2 [cs.SE], 12 Apr 2026 (icse26_testing set)
paper-version: arXiv 2511.15403v2
system: MutDafny
name: system MutDafny — Dafny plugin (between parser and verifier) that mutates implementations and classes each mutant alive, killed, invalid or timed-out by whether the unchanged spec still verifies it
name: system Dafny — the verification-aware language, v4.10.0, whose syntax decides which mutation operators apply; the subject of RQ1
name: config existing — MutDafny restricted to the 30 operators adapted from other languages' mutation tools (§3)
name: config novel — MutDafny restricted to the 10 operators synthesized from Dafny bugfix commits (§4)
name: benchmark dafnybench — DafnyBench [37]: 785 Dafny programs from 120 repositories; 743 files used
name: term alive — mutant that still verifies against the original spec (survivor); hints at a weakness
name: term killed — mutant that fails verification against the original spec
name: term invalid — mutant rejected by Dafny's resolver before verification
name: term timeout — verifier gave no outcome within Dafny's default 20 s
name: term mutation-score — killed / (mutants − invalid − timed-out), computed per program
name: term weakness — a spec that does not sufficiently constrain the program: an incorrect behaviour still verifies
name: term equivalent — an alive mutant whose behaviour is identical to the original program
name: term op — mutation operator, by the paper's three-letter acronym (AOI arithmetic operator insertion, EVR expression value replacement, LVR literal value replacement, ROR relational operator replacement, VER variable expression replacement, AMR accessor method replacement, PRV polymorphic reference replacement, THD/THI this-keyword deletion/insertion, TAR tuple access replacement, SOR shift operator replacement, LOD logical operator deletion)
pop: Programs — Dafny files used as experimental subjects: 743 DafnyBench + 17 AWS encryption SDK + 34 Dafny-EVM, 43,178 LoC n=794
pop: Commits — commits in 112 GitHub Dafny repositories whose message matches a bugfix keyword (of 12,308 scanned) n=1475 sampling=keyword
pop: Alive — alive mutants in methods with post-conditions of 24 randomly selected files (1,205 LoC, 79 functions), analysed by hand n=284 sampling=random
family: mutation — operators, mutants, mutation-score, weaknesses
family: corpus — programs, loc, methods, commits, share
family: efficiency — runtime, effort
family: adoption — usage
note: Loci are pages and pdftotext -layout lines of the arXiv v2 PDF (13 pp.); the body is two-column, so an l-token names a line height shared by both columns. -- SPECFAIL:LOCUS

# RQ1 — which mutation operators apply to Dafny (§3: adapted from other languages' tools)
characterize(operators(mutation))
  characterize(operators(mutation, dafny)) -- RQ1: which operators apply to Dafny, and why
    operators(mutation, dafny, compiled, Dafny) = 147 @ §3.3 p2 l29-31 p3 l54-55 -- from the ten most popular mutation tools for the six languages Dafny compiles to (Stryker.NET, Mull, Major, MuJava, PIT, StrykerJS, Go-Mutesting, Mutmut, MutPy)
      operators(mutation, dafny, compiled, applicable, Dafny) = 97 @ §3.3 p3 l55-57 -- a part of the 147, not a point inside it; rule 4 has no notion of a count partition -- SPECFAIL:OTHER
        operators(mutation, dafny, compiled, applicable, equivalent-only, Dafny) = 7 @ §3.3 §3.4.4 p3 l57-60 p5 l72-76 -- always yield equivalent mutants in Dafny (e.g. static-keyword and child-to-parent type replacement)
        operators(mutation, dafny, compiled, applicable, unique, Dafny) = 30 @ abstract §3.3 §5 p3 l60-61 p8 l14-16 p11 l49-51 -- the 90 non-equivalent ones deduplicated, "as many reflected the same behavior"
      operators(mutation, dafny, compiled, excluded, Dafny) = 50 @ §3.3 §3.4 p3 l55-57 p5 l53-62 -- "due to the syntax structure of Dafny 4.10.0"
        because: syntax(dafny, mutated-construct) = absent @ §3.4 p5 l53-59 → targets(operator, dafny) = none → operators(mutation, dafny, excluded) > 0 -- shortcut and compound operators, switch, exception blocks, overloading, Python's None, LINQ
        unless: mutants(operator, dafny) = invalid-or-equivalent @ §3.4 p5 l59-62 -- the construct exists but language constraints make every mutant invalid or equivalent

# Contributions 2 and 3 — novel operators (§4) and the tool (§5)
propose(operators(mutation, dafny))
  operators(mutation, dafny, novel, MutDafny) = 10 @ abstract §4.2 p1 l30-33 p6 l27-33 p8 l14-16 p11 l51-54 -- nine also apply to other languages, one (TAR) is Dafny-specific; COR additionally extended with ==>, <==, <==>
    because: commits(bugfix, dafny, accepted) = 148 @ §4.1.3 p6 l19-20 → patterns(fix, recurring, dafny) = synthesized @ §4.2 p6 l27-33 → operators(mutation, dafny, novel) = 10
  operators(mutation, dafny, supported, MutDafny) = 40 @ abstract §5 p1 l35-36 p8 l14-16 -- 30 adapted + 10 novel, implemented as a Dafny plugin that scans the AST pre- and post-resolution (fig1)
  operators(mutation, dafny, weakness-revealing, MutDafny) = 15 @ §6.3.2 table2 p10 l65-69 -- operators whose mutants exposed the five weaknesses
    operators(mutation, dafny, weakness-revealing, MutDafny[existing]) = 10 @ table2 p10 l67-69
    operators(mutation, dafny, weakness-revealing, MutDafny[novel]) = 5 @ table2 p10 l67-69
    note: Table 2 credits one mutant to "UOI", an operator that appears neither in Table 1 nor among the 40 of §5; presumably AOI.

# §4.1 — bugfix-commit mining behind the novel operators
characterize(commits(bugfix))
  characterize(commits(bugfix, dafny))
    commits(bugfix, dafny, keyword-matched, Commits) = 1475 @ §4.1.2 p2 l33-34 p6 l3-8 p6 l41-48 -- git log + grep on fix / correct / updat / chang over 12,308 commits in 112 repositories (DafnyBench's 120 minus 10 excluded, plus AWS encryption SDK and Dafny-EVM)
      commits(bugfix, dafny, keyword-matched, candidate, Commits) = 270 @ §4.1.3 p6 l16-17 -- 18.3 %; changes that could be synthesized as mutation operators; spec-only changes disregarded
        coded: raters=3 n=1475 each author coded one third (≈491) alone, then all candidates were discussed to consensus; no agreement statistic reported
        commits(bugfix, dafny, keyword-matched, candidate, accepted, Commits) = 148 @ §4.1.3 p6 l19-20 -- 122 rejected: no behaviour change alone, Dafny 3→4 migration syntax, or code improvements (§4.3)

# §6.1 — the experimental subjects
characterize(corpus(dafny))
  loc(dafny, n=794, Programs) = 43178 LoC @ §6.1 p8 l25-28
  programs(dafny, dafnybench, excluded, Programs) = 42 @ §6.1 p8 l27-33 -- of 785: validity errors with the Dafny/Z3 version, timeouts, verification errors, or "0 verified, 0 errors"
  methods(dafny, Programs) = 2747 @ §6.1 p8 l34-36 -- methods, functions and similar constructs
    methods(dafny, no-precondition, Programs) = 1668 @ §6.1 p8 l36
    methods(dafny, no-postcondition, Programs) = 1403 @ §6.1 p8 l36-37
    methods(dafny, no-contract, Programs) = 1044 @ §6.1 p8 l37-42 -- "does not necessarily imply that the spec is weak": functions and predicates commonly omit contracts, and mutations in them still count when called from methods with specs
  share(dafny, real-world, Programs) = 75 % @ §6.4 p11 l93-96 -- the rest of DafnyBench is synthesized

# RQ2 — do the operators reveal specification weaknesses (§6.3.1)
find(weaknesses)
  find(weaknesses(spec))
    find(weaknesses(spec, dafny))
      weaknesses(spec, dafny, real-world, MutDafny) = 5 @ abstract §6.3.1 p1 l40-44 p9 l41-47 p11 l61-64 -- in five programs from two DafnyBench projects, found among the 284 alive mutants of 24 sampled files; one (task_id_2) is the motivating example of §1
        because: mutants(alive, implementation) > 0 @ §1 p1 l26-27 p2 l17-20 → constraint(spec, behaviour) = insufficient @ §1 p1 l57-64 → weaknesses(spec, dafny) > 0
        unless: mutants(alive, implementation) = equivalent @ §1 p2 l20-24 -- 157 of the 284 alive mutants analysed were equivalent to the original program
        assume: verification(dafny, mutant) = sound -- an alive mutant means the spec admits the mutated behaviour, not that the verifier missed it
        weaknesses(spec, dafny, real-world, confirmed, MutDafny) = 4 @ §6.3.1 p9 l47-60 -- task_id_126 reported by Misu et al. [45] after manual inspection; task_id_161 and task_id_2 found earlier by Endres et al. [20]; task_id_249 acknowledged as new; bst4copy's repository is gone
        weaknesses(spec, dafny, real-world, new, MutDafny) = 1 @ §6.3.1 p9 l57-60 -- task_id_249
        weaknesses(spec, dafny, real-world, kind, MutDafny) = "missing-completeness-guarantee" @ §6.3.1 p9 l61-69 p10 l4-26 -- each of the five constrains what may appear in the result but not that everything required does: an empty result still verifies
          coded: raters=1 n=5 one person's manual analysis of the 284 alive mutants (p9 l83-84)

characterize(rate(weaknesses, spec))
  rate(weaknesses, spec, dafny, real-world, Alive) = 1 per 241 LoC @ abstract p1 l41-44 -- 5 weaknesses in the 1,205 LoC of the 24 analysed files; the unit is a ratio the unit grammar has no form for -- SPECFAIL:OTHER

characterize(mutation-score(spec))
  characterize(mutation-score(spec, dafny))
    mutation-score(spec, dafny, n=794, Programs) = 82.5 % @ §6.3.1 fig2 p9 l28-30 p9 l62-68 p11 l61-62 -- mean ("82%" in the text); "Dafny specifications exhibit high mutant-detection capability"; killed / (mutants − invalid − timed-out) per program
      mutation-score(spec, dafny, median, Programs) = 92.6 % @ fig2 p9 l28
      mutation-score(spec, dafny, iqr, Programs) ∈ [76, 96] % @ §6.3.1 p9 l65 -- "the middle 50% scores"; a dispersion statistic carried as an argument word -- SPECFAIL:STATISTICS
      mutation-score(spec, dafny, sd, Programs) = 22.7 % @ fig2 p9 l30 p9 l66 -- "23%" in the text -- SPECFAIL:STATISTICS
    mutation-score(spec, dafny, per-program, MutDafny[existing]) > ? vs MutDafny[novel] @ §6.3.2 p10 l80-85 -- Wilcoxon at 99 % confidence: specs are "statistically significantly more effective at killing mutants" from the 30 adapted operators than from the 10 novel ones; no magnitude reported (Table 1 pooled kill rates: 65.0 % vs 62.9 %) -- SPECFAIL:STATISTICS
      stat: test=wilcoxon p=1.749e-11 n=794
      note: The p-value is printed "1.749 × 1011" (p10 l84); the exponent's minus sign is lost in the PDF; read as 10^-11.

# RQ3 — effectiveness of the operators (§6.3.2, Tables 1 and 2)
characterize(mutants(generated))
  characterize(mutants(generated, dafny))
    mutants(generated, dafny, n=794, MutDafny) = 118458 @ abstract §6.3 table1 p2 l38-39 p9 l58-60 p10 l51 p11 l57-59 -- 2.7 mutants per line of code
      mutants(generated, dafny, killed, MutDafny) = 64.6 % @ table1 p10 l51 -- 76,517
      mutants(generated, dafny, alive, MutDafny) = 25.7 % @ table1 §6.3.1 p9 l70 p10 l51 -- 30,459
        mutants(generated, dafny, alive, with-postcondition, MutDafny) = 11035 @ §6.3.1 p9 l70-76 -- in methods with post-conditions; the other 19,424 may be alive for want of any spec in the mutated component, a weakness in a caller, or equivalence
      mutants(generated, dafny, invalid, MutDafny) = 9.3 % @ table1 p10 l51 -- 10,996 rejected by the resolver
      mutants(generated, dafny, timeout, MutDafny) = 0.4 % @ table1 p10 l51 -- 486
      mutants(generated, dafny, MutDafny[existing]) = 96785 @ table1 p10 l39 -- 30 adapted operators: 65.0 % killed, 24.4 % alive, 10.2 % invalid, 0.4 % timed out
      mutants(generated, dafny, MutDafny[novel]) = 21673 @ table1 p10 l50 -- 10 novel operators: 62.9 % killed, 31.5 % alive, 5.0 % invalid, 0.7 % timed out
      mutants(generated, dafny, MutDafny) depends-on operator @ §6.3.2 table1 p10 l46-55
        because: targets(operator, syntax) = common @ §6.3.2 p10 l50-53 → mutants(generated, per-operator) increasing-in targets -- binary operators, expressions and variables are everywhere; this-shadowing, tuples, shifts and logical unary operators are rare
        mutants(generated, dafny, op=aoi, MutDafny) = 15787 @ table1 p10 l11 p10 l50-53 -- the most of any operator
        mutants(generated, dafny, op=evr, MutDafny) = 13976 @ table1 p10 l19 p10 l50-53
        mutants(generated, dafny, op=lvr, MutDafny) = 13927 @ table1 p10 l25 p10 l50-53
        mutants(generated, dafny, op=ror, MutDafny) = 13180 @ table1 p10 l32 p10 l50-53
        mutants(generated, dafny, op=ver, MutDafny) = 11904 @ table1 p10 l49 p10 l50-53 -- the most productive novel operator
        mutants(generated, dafny, op=amr, MutDafny) = 0 @ table1 §6.3.2 p10 l9 p10 l53-55
        mutants(generated, dafny, op=prv, MutDafny) = 0 @ table1 §6.3.2 p10 l31 p10 l53-55
        mutants(generated, dafny, op=thd, MutDafny) = 0 @ table1 §6.3.2 p10 l37 p10 l53-62
          because: targets(op=thd) = this-field-shadowed-by-parameter @ §6.3.2 p10 l55-62 → targets(op=thd, dataset) = 0 → mutants(generated, op=thd) = 0
        mutants(generated, dafny, op=thi, MutDafny) = 8 @ table1 §6.3.2 p10 l36 p10 l54-55 -- "less than 20 each": THI, TAR, SOR, LOD
        mutants(generated, dafny, op=tar, MutDafny) = 16 @ table1 §6.3.2 p10 l48 p10 l54-55
        mutants(generated, dafny, op=sor, MutDafny) = 2 @ table1 §6.3.2 p10 l35 p10 l54-55
        mutants(generated, dafny, op=lod, MutDafny) = 1 @ table1 §6.3.2 p10 l21 p10 l54-55

characterize(mutants(alive))
  characterize(mutants(alive, dafny))
    mutants(alive, dafny, sampled, n=284, Alive) = 284 @ §6.3.1 p9 l76-87 -- alive mutants in methods with post-conditions of 24 randomly chosen files (50.2 LoC and 3.3 functions each on average)
      mutants(alive, dafny, sampled, weakness-revealing, Alive) = 77 @ §6.3.1 table2 p10 l27-30 p10 l71 -- "successfully killed upon strengthening the specifications"
        mutants(alive, dafny, sampled, weakness-revealing, op=evr, Alive) = 15 @ table2 p10 l56 p10 l70-72
        mutants(alive, dafny, sampled, weakness-revealing, op=ver, Alive) = 14 @ table2 p10 l57 p10 l70-72
        mutants(alive, dafny, sampled, weakness-revealing, op=ror, Alive) = 7 @ table2 p10 l58 p10 l70-72
        mutants(alive, dafny, sampled, weakness-revealing, program=bst4copy, Alive) = 25 @ table2 p10 l71
        mutants(alive, dafny, sampled, weakness-revealing, program=task-id-126, Alive) = 27 @ table2 p10 l71
        mutants(alive, dafny, sampled, weakness-revealing, program=task-id-161, Alive) = 12 @ table2 p10 l71
        mutants(alive, dafny, sampled, weakness-revealing, program=task-id-2, Alive) = 2 @ table2 p10 l71
        mutants(alive, dafny, sampled, weakness-revealing, program=task-id-249, Alive) = 11 @ table2 p10 l71
      mutants(alive, dafny, sampled, equivalent, Alive) = 157 @ §6.3.1 p10 l30 -- 55 % of the sample: "poses an evident challenge"
      mutants(alive, dafny, sampled, inconclusive, Alive) = 50 @ §6.3.1 p10 l31-33 -- "could not draw meaningful conclusions"

correlate(weaknesses(spec))
  correlate(weaknesses(spec, dafny))
    weaknesses(spec, dafny, revealed, per-operator, MutDafny) correlates-with mutant-count @ §6.3.2 table2 p10 l70-79 -- EVR, VER and ROR reveal the most weaknesses yet their survivor rates are only 20–30 %; they simply generate the most mutants: "suggests a correlation", no coefficient
      because: mutants(generated, per-operator) increasing-in targets @ §6.3.2 p10 l50-53 → mutants(alive, per-operator) ∝ mutants-generated @ p10 l73-79 → weaknesses(spec, revealed, per-operator) increasing-in mutant-count

characterize(effort(analysis, manual))
  effort(analysis, manual, alive, n=284, Alive) = 8 person-hour @ §6.3.1 p9 l83-86 -- one person, 24 files
    effort(analysis, manual, alive, per-mutant, Alive) ≈ 1.7 min @ §6.3.1 p9 l84-86

recommend(usage(mutation-testing))
  recommend(usage(mutation-testing, dafny))
    usage(mutation-testing, dafny, incremental, MutDafny) ? @ §6.3.1 p10 l33-41 -- validate new components as they are written rather than whole projects: fewer mutants per iteration, shorter manual analysis; not evaluated
      because: effort(analysis, manual) increasing-in mutants @ §6.3.1 p9 l83-86 p10 l33-36 → mutants(generated, per-iteration) decreasing-in scope @ p10 l39-41 → usage(mutation-testing, dafny) = incremental

# RQ4 — efficiency (§6.3.3, Figure 3)
bound(runtime(mutation-testing))
  bound(runtime(mutation-testing, dafny))
    runtime(mutation-testing, dafny, per-file, phase=total, MutDafny) ≈ 22 min @ §6.3.3 fig3 p10 l79-82 p11 l4-8 -- mean 1331.6 s, median 306.4 s, max 156,669.8 s; per (operator, file) experiment, 10 repetitions with the fastest and slowest 20 % dropped
      runtime(mutation-testing, dafny, per-file, phase=total, iqr, MutDafny) ∈ [2, 13] min @ §6.3.3 p10 l81-82 -- "half of the experiments" -- SPECFAIL:STATISTICS
    runtime(mutation-testing, dafny, per-file, phase=generation, MutDafny) ≈ 359 s @ fig3 p11 l16-19 -- mean 358.9 s, median 141.2 s, max 16,968.6 s
      runtime(mutation-testing, dafny, per-file, phase=generation, typical, MutDafny) ∈ [1, 5] min @ §6.3.3 p11 l44-46 -- "usually"
    runtime(mutation-testing, dafny, per-file, phase=analysis, MutDafny) ≈ 973 s @ fig3 p11 l10-14 -- mean 972.7 s, median 162.7 s, max 143,319.3 s; Dafny's verification of every valid mutant
    runtime(mutation-testing, dafny, per-file, phase=plugin, MutDafny) ≈ 21 s @ fig3 p11 l21-24 -- mean 20.9 s, median 7.5 s, max 941.5 s; scanning and mutating only
      runtime(mutation-testing, dafny, per-file, phase=plugin, median-half, MutDafny) ∈ [4, 17] s @ §6.3.3 p11 l46-52 -- "in half the files"; about 5 % of the mutant-generation runtime -- SPECFAIL:STATISTICS
    ! runtime(mutation-testing, dafny, per-file, phase=generation, MutDafny) ≈ 1× vs MutDafny[analysis] @ §6.3.3 p11 l36-42 -- "similar average runtimes ... approximately divided between mutant generation and verification"; Figure 3's means are 358.9 s vs 972.7 s (0.37×), only the medians are close (141.2 s vs 162.7 s); a comparison between two phases of one system, which vs takes as a config -- SPECFAIL:OTHER
    runtime(mutation-testing, dafny, per-file, MutDafny) depends-on resolution-and-verification @ §6.3.3 §8 p11 l52-60 p11 l64-66 -- "MutDafny's efficiency is, thus, mainly affected by the resolution and verification of the mutated file"
      because: runtime(plugin, scan-and-mutate) ∈ [4, 17] s @ p11 l48-50 → share(runtime, plugin, generation) ≈ 5 % @ p11 l50-52 → runtime(resolution, mutants) = dominant @ p11 l52-56 → runtime(mutation-testing, per-file) depends-on resolution-and-verification
    runtime(mutation-testing, dafny, per-project, MutDafny) ? @ §6.3.3 p10 l83-86 -- per-file runtimes "may be acceptable" but "raise scalability concerns for multi-file projects"; no multi-file measurement
      unless: parallelism(scanner, mutator) = on @ §6.1 p8 l44-48 p10 l84-86 -- one scanner job per (program, operator), one mutator job per program, "as done in our experimental procedure"

# Generality and adoption claims (§1, §8)
improve(generality)
  improve(generality(mutation-testing))
    support(mutation-testing, verification-aware-languages, MutDafny) ? @ §1 p2 l67-69 -- "applicable to any verification-aware language"; only Dafny is evaluated

enable(usage(mutation-testing))
  enable(usage(mutation-testing, dafny))
    usage(mutation-testing, dafny, real-world, MutDafny) ? @ §8 p11 l64-68 -- "the tool can be feasibly applied in real-world settings" despite Dafny-bound runtimes and the manual inspection of alive mutants
