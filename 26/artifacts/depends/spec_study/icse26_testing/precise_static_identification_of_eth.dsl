paper: precise_static_identification_of_eth
title: Precise Static Identification of Ethereum Storage Variables
venue: ICSE 2026
paper-version: arXiv 2503.20690v2
system: Dyels
name: system Dyels — the paper's "dyels": static lifter of storage variables/types from EVM bytecode, Datalog rules on Gigahorse/Elipmoc
name: baseline VarLifter — prior state-of-the-art storage-layout recovery tool [29]
name: baseline Solc — the Solidity compiler; its storageLayout json is the ground truth
name: term ground-truth — GroundTruth population: contracts with verified source and solc storageLayout
name: term trimmed — Trimmed population: random 1% of ground-truth
name: term both-analyzed — Both population: trimmed contracts on which both tools terminated
name: term mainnet — Mainnet population: all deduplicated non-empty bytecodes up to block 22,800,000
name: term low-level — storage variables placed at fixed slots by inline assembly (ERC-1967 etc.), absent from compiler metadata
name: term types — success = all variables in a slot recovered with their exact types (p9 l37-41)
name: benchmark reentrancy-guard — mutex-style storage variable pattern of fig12
pop: Mainnet — deduplicated non-empty contract bytecodes on Ethereum mainnet up to block 22,800,000 (73,729,326 deployments) n=903805
pop: GroundTruth — mainnet contracts with verified source and compiler storageLayout (1,944,788 deployments) n=377132
pop: Trimmed — 1% of GroundTruth (VarLifter cannot run on the full set) n=3772 sampling=random
pop: Both — Trimmed contracts on which both dyels and VarLifter terminate n=1896
family: scalability — termination, timeouts, errors, latency, share
family: generality — depth, dims, support
note: pages are PDF pages of arXiv 2503.20690v2 (camera-ready layout, no printed page numbers); lines from pdftotext -layout per page

improve(scalability)
  increase(termination(contracts))
    termination(contracts, ground-truth, n=377132, Dyels) = 99.42% @ table2 p8 l9 §7.1 p8 l80-83 -- 374,959 of 377,132 under a 300 s cutoff; SPECFAIL:POPULATION pop: name GroundTruth cannot be cited as an argument
      because: propagation(indexes, phi) = transitive-closure-only @ §5.1.2 p6 l28-33 → count(indexes, potential) = bounded @ p6 l23-27 → termination(analysis, recursive) = guaranteed @ p10 l27-29 → termination(contracts) = 99.42%
      unless: latency(decompilation, contract) > 300 s @ p8 l51 p9 l20-23 -- nearly all timeouts arise in the Gigahorse decompilation stage, before dyels runs
    termination(contracts, mainnet, n=903805, Dyels) = 99.50% @ p10 l57-63 -- 899,278 distinct bytecodes, 73,721,169 deployments
    termination(contracts, trimmed, n=3772, {Dyels, VarLifter}) ∈ [50.53, 99.36] % @ table4 p9 l7-13 p9 l30-33 -- SPECFAIL:OTHER paired absolute comparison; set subject cannot be refined by its members
      termination(contracts, trimmed, n=3772, Dyels) = 99.36% @ table4 p9 l9 p2 l58 -- 3,748 of 3,772
      termination(contracts, trimmed, n=3772, VarLifter) = 50.53% @ table4 p9 l9 abstract p1 l33 p2 l54-55 -- 1,906 of 3,772
  reduce(timeouts(contracts))
    timeouts(contracts, ground-truth, n=377132, Dyels) = 0.58% @ table2 p8 l11 -- 2,173 contracts
      timeouts(contracts, ground-truth, stage=decompilation, Dyels) = 2146 contracts @ table3 p8 l21 p9 l20-23
      timeouts(contracts, ground-truth, stage=inline, Dyels) = 0 contracts @ table3 p8 l23
      timeouts(contracts, ground-truth, stage=analysis, Dyels) = 27 contracts @ table3 p8 l24 p9 l20-21
    timeouts(contracts, trimmed, n=3772, Dyels) = 0.64% @ table4 p9 l11 -- 24 contracts
    timeouts(contracts, trimmed, n=3772, VarLifter) = 28.20% @ table4 p9 l11 -- 1,064 contracts
  reduce(errors(contracts))
    errors(contracts, ground-truth, n=377132, Dyels) = 0 contracts @ table2 p8 l12
    errors(contracts, trimmed, n=3772, VarLifter) = 21.26% @ table4 p9 l12 -- 802 contracts
  bound(latency(analysis))
    latency(analysis, contract, mean, Dyels) = 3.62 s @ p9 l15-17 table3 p8 -- over the 374,959 analyzed; 30 jobs in parallel, may add contention (p8 l51-61)
      latency(analysis, contract, mean, stage=analysis, Dyels) = 0.5 s @ p9 l18
    latency(analysis, total, ground-truth, Dyels) = 1358511 s @ table3 p8 l25
      latency(analysis, total, ground-truth, stage=decompilation, Dyels) = 589757 s @ table3 p8 l21
      latency(analysis, total, ground-truth, stage=inline, Dyels) = 581755 s @ table3 p8 l23
      latency(analysis, total, ground-truth, stage=analysis, Dyels) = 186999 s @ table3 p8 l24
  bound(share(latency))
    share(latency, stage=analysis, Dyels) = 13.76% @ p9 l17-20 -- rest is decompilation and inlining

improve(quality)
  increase(precision(variables, types))
    precision(variables, types, ground-truth, n=374959, Dyels) = 95.70% @ table5 p9 l55 p9 l4-6 abstract p1 l40 -- 4,827,641 successes of 5,044,373 reports
      because: indexes(potential, storage) = over-approximated @ §5.1.1 p6 l34-35 → indexes(used, load-store) = filtered @ §5.1.2 p6 l52-57 → precision(variables, types) = 95.70%
    precision(variables, types, both-analyzed, n=1896, {Dyels, VarLifter}) ∈ [83.30, 97.70] % @ table6 p9 l14-28 abstract p1 l40-42 -- SPECFAIL:OTHER paired absolute comparison; set subject cannot be refined by its members
      precision(variables, types, both-analyzed, n=1896, Dyels) = 97.70% @ table6 p9 l20 p9 l24-26 p2 l60-61 -- 23,365 of 24,844 reports
      precision(variables, types, both-analyzed, n=1896, VarLifter) = 83.30% @ table6 p9 l22 p9 l26-27 abstract p1 l41 -- 13,898 of 17,485 reports
        because: errors(types, colliding, slot) > 0 @ p9 l27-28 → precision(variables, types) = 83.30% -- "self-evidently imprecise"
    precision(variables, types, Dyels) independent-of low-level @ p10 l72-77 -- footnote 6: manual sampling of inline-assembly contracts, no n given; SPECFAIL:NULL-RESULT independent-of is a link relation, no-effect-on needs the factor as the measure
  increase(recall(variables, types))
    recall(variables, types, ground-truth, n=374959, Dyels) ≥ 90.58% @ table5 p9 l55 p9 l31-36 -- lower bound: ground truth ≤ 5,329,677 variables, 285,304 (5.35%) more than dyels reports (p9 l54-57)
      recall(variables, types, ground-truth, n=374959, Dyels) ≥ 94.96% @ p10 l4-10 -- with 95% confidence, after manual inspection of 50 missed variables
        stat: n=50 ci=[86.14,100]
        note: SPECFAIL:STATISTICS the n=50 and the 13.86% margin belong to the chain link share(variables, missed, unused), not to the recall value; stat: attaches only to the statement
        because: count(variables, missed) = 285304 @ p9 l55-57 → share(variables, missed, unused) = 100% @ p9 l59-62 → count(variables, missed, real) ≤ 39543 @ p10 l4-5 → count(variables, ground-truth, real) = 5083916 @ p10 l6-8 → recall(variables, types) ≥ 94.96% @ p10 l9-10
        assume: recall(variables, unused, bytecode-analysis) = 0 @ p9 l37-41 -- unused declared variables cannot be detected by any bytecode-level analysis
    recall(variables, types, both-analyzed, n=1896, {Dyels, VarLifter}) ∈ [55.65, 93.55] % @ table6 p9 l14-22 p10 l12-23 -- "significantly higher recall"; SPECFAIL:OTHER paired absolute comparison; set subject cannot be refined by its members
      recall(variables, types, both-analyzed, n=1896, Dyels) ≥ 93.55% @ table6 p9 l20 p10 l18-21 p2 l59-60
      recall(variables, types, both-analyzed, n=1896, VarLifter) ≥ 55.65% @ table6 p9 l22 p10 l22-23 abstract p1 l41
        because: paths(extraction, code) = incomplete @ p10 l24-26 → accesses(storage, unvisited) > 0 → recall(variables, types) ≈ 55.65%
        because: support(structures, nested, composable) = limited @ p10 l31-43 → variables(structures, non-trivial, recovered) = few @ p2 l55-56 → recall(variables, types) ≈ 55.65%
    recall(variables, types, VarLifter) < 60% @ p2 l55-56 -- "misses over 40% of storage variables"; SPECFAIL:OTHER rule 3 flags a baseline's bound as the wrong direction under the goal
    recall(variables, types, Dyels) independent-of low-level @ p10 l72-77 -- footnote 6; SPECFAIL:NULL-RESULT as above
    recall(variables, types, low-level, Solc) = 0% @ §3.2 p4 l40-44 p10 l65-70 -- storageLayout metadata omits variables declared via inline assembly

improve(generality)
  increase(depth(nesting))
    depth(nesting, structures, Dyels) = unbounded @ p10 l44-45 p10 l26-29 abstract p1 l38-39 -- "arbitrarily-nested"; recursive to arbitrary depth
    depth(nesting, mappings, VarLifter) ≤ 2 levels @ p10 l33 -- SPECFAIL:OTHER rule 3 flags a baseline's bound as the wrong direction under the goal
  increase(dims(arrays))
    dims(arrays, static, VarLifter) ≤ 2 dimensions @ p10 l35 -- SPECFAIL:OTHER rule 3, as above
  increase(support(structures))
    support(structures, arrays, element-types, VarLifter) = {value, string} @ p10 l37
    support(structures, structs, mapping-values, member-types, VarLifter) = {value} @ p10 l39-43
  increase(support(frameworks))
    support(frameworks, ssa-lifters, Dyels) ? @ §4 p4 l62-66 -- not restricted to Gigahorse; any decompiler lifting to register-based SSA

characterize(prevalence)
  characterize(count(contracts, low-level))
    count(contracts, low-level, deployments, mainnet, Dyels) > 300K contracts @ p2 l8-10 table7 p10 l7-21 p10 l40-42 -- 392,634 deployments summed over table7; 7 patterns from EIP/ERC standards and libraries (p10 l73-77)
      because: declaration(variables, low-level) = inline-assembly @ §3.2 p4 l65-74 p10 l69-70 → metadata(compiler, storage-layout) = incomplete @ p4 l40-44 → count(contracts, low-level, deployments) > 300K
      assume: precision(variables, low-level) ≈ precision(variables, declared) @ p10 l72-77 -- footnote 6: no ground truth exists for compiler-missed variables
      count(contracts, low-level, deployments, mainnet, pattern=diamond-proxy, Dyels) = 1147 contracts @ table7 p10 l9 -- 506 distinct
      count(contracts, low-level, deployments, mainnet, pattern=erc1967-proxy, Dyels) = 257180 contracts @ table7 p10 l11 -- 15,972 distinct
      count(contracts, low-level, deployments, mainnet, pattern=erc1967-beacon, Dyels) = 93820 contracts @ table7 p10 l13 -- 208 distinct
      count(contracts, low-level, deployments, mainnet, pattern=erc1822-proxy, Dyels) = 23331 contracts @ table7 p10 l15 -- 359 distinct
      count(contracts, low-level, deployments, mainnet, pattern=oz-proxy, Dyels) = 2836 contracts @ table7 p10 l17 -- 121 distinct
      count(contracts, low-level, deployments, mainnet, pattern=oz-initializable, Dyels) = 10928 contracts @ table7 p10 l19 -- 8,213 distinct
      count(contracts, low-level, deployments, mainnet, pattern=oz-reentrancy-guard-upgradeable, Dyels) = 3392 contracts @ table7 p10 l21 -- 2,409 distinct
  characterize(count(adopters))
    count(adopters, users, registered, dedaub-app, Dyels) > 10K users @ p2 l11-15 -- dyels output integrated into the app.dedaub.com decompilation
    count(adopters, tools, external, Dyels) ≥ 1 tools @ p11 l15-20 -- BlockWatchdog [43] builds on dyels storage modeling

enable(safety)
  enable(detections(reentrancy-guard))
    detections(reentrancy-guard, mainnet, distinct, Dyels) = 187633 contracts @ §7.4.2 p10 l56-58
    detections(reentrancy-guard, mainnet, deployments, Dyels) = 811639 contracts @ §7.4.2 p10 l56-58

improve(usability)
  reduce(loc(detector))
    loc(detector, reentrancy-guard, Dyels) = 70 LoC @ p10 l52-55 -- Datalog, combining dyels with Gigahorse flow predicates
