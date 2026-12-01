paper: enforcing_control_flow_integrity_on_
title: Enforcing Control Flow Integrity on DeFi Smart Contracts
venue: ICSE 2026
paper-version: arXiv 2504.05509v3
system: CrossGuard
name: system CrossGuard — onchain control flow integrity for DeFi smart contracts: instruments protected contracts, deploys a guard contract, enforces four whitelisting policies and two simplification heuristics, reverts non-whitelisted transactions
name: config base — the "Baseline" prototype: whitelisting Policies 1 and 2 only
name: config rr — Policy 3, runtime read-only function calls
name: config re — Policy 4, restore-on-exit storage writes
name: config erc20 — Heuristic 1, ignore the five standard ERC20 state-changing calls
name: config feedback — CrossGuard+Feedback: administrators whitelist blocked control flows after an approval delay (3 days, 1 day, 1 hour)
name: config ts — CrossGuard with every control flow of the 70% training split whitelisted
name: baseline Trace2Inv — invariant generation from historical transactions [51]; needs a training set
name: config gcdfu — Trace2Inv invariant EOA∧GC∧DFU
name: config obdfu — Trace2Inv invariant EOA∧(OB∨DFU)
name: baseline SphereX — industry control flow restriction service [74]; manual white/blacklists, external guard call on every invocation
name: baseline Sereum — runtime re-entrancy protection for deployed contracts [72]
name: term ncf — non-trivial control flow: a transaction control flow that is not a single simple invocation
name: term invocation — a sequence of function calls starting from an entry point in the protected protocol; simple or re-entrant
name: term actor — transaction origin class of RQ3: privileged (P-Tx), same-protocol (S-Tx), other-defi (O-Tx), external (E-Tx)
name: term delay — administrator approval delay in CrossGuard+Feedback: 3d = 19,200 blocks, 1d = 6,400, 1h = 267
name: term split — Trace2Inv's 70/30 split of each transaction history; test = the 30% evaluated in RQ6
pop: Protocols — hacked Ethereum DeFi protocols (loss > $300k) from Trace2Inv [51], Sting [79] and DeFiHackLabs [52], each with its full transaction history up to the hack n=37 sampling=purposive
pop: Popular — AAVE, Lido and Uniswap core contracts, the most recent 100,000 transactions each n=3 sampling=purposive
pop: Blocked — the hacks CrossGuard blocks, studied by hand for bypassability (RQ4) n=35 sampling=all
pop: HyperithmTx — transactions of the Hyperithm protocol replayed under CrossGuard and SphereX n=166 sampling=all
family: quality — fp-rate
family: safety — bypassability
family: correctness — soundness
family: technique — technique, policies, heuristics, optimizations, instrumentation, availability, study
family: deployability — training-data, protection-gap
family: dataset — count, losses

novel(study)
  novel(study(control-flows, hacked-defi))
    study(control-flows, hacked-defi, pop=Protocols) = first @ p2 l8-13 c2 -- "to the best of our knowledge ... the first comprehensive empirical study of control flows in historical transactions of compromised DeFi protocols"; no prior study named

novel(technique)
  novel(technique(cfi, smart-contracts, whitelisting))
    technique(cfi, smart-contracts, whitelisting, CrossGuard) = first vs SphereX, Sereum @ p2 l14-16 c2 §8 p11 l37-55 c2 -- "the first control flow integrity technique for smart contracts with whitelisting policies and simplification heuristics"; SphereX restricts control flow manually, Sereum only re-entrancy

characterize(dataset)
  characterize(losses(defi))
    losses(defi, smart-contracts, vulnerabilities, cumulative) > 11.21 B-USD @ p1 l43-45 c2 -- by 13 March 2025, citing [54]; motivation
  characterize(count(dataset))
    count(dataset, hacks, pop=Protocols) = 37 hacks @ §6.1 p7 l42-58 c2 -- losses > $300k on Ethereum; bridge hacks, off-chain components and trivial-control-flow hacks filtered out
      count(dataset, hacks, pop=Protocols, source=trace2inv) = 21 hacks @ p7 l44-47 c2 p7 l58 c2 -- [51], 14 Feb 2020 to 1 Aug 2022
      count(dataset, hacks, pop=Protocols, source=sting) = 8 hacks @ p7 l47-48 c2 p7 l58 c2 -- [79], same period
      count(dataset, hacks, pop=Protocols, source=defihacklabs) = 8 hacks @ p7 l48-49 c2 p7 l58 c2 p11 l19-21 c2 -- February to July 2024; added to mitigate the external threat of pre-2022 benchmarks
    count(dataset, protocol-types, pop=Protocols) = 8 types @ table2 p8 l9-49 p8 l52-54 c1 -- lending, yield earning, DeFi, NFT, DAO, restaking, GameFi, DEX; "a comprehensive spectrum of DeFi categories, ensuring broad applicability"
    count(dataset, transactions, recent, pop=Popular) = 100000 transactions @ p8 l57-66 c2 -- per protocol; "extreme conditions"
    count(dataset, hacks, flash-loan, pop=Protocols) = 26/37 @ table3 p10 l11-48 -- Flash-Loan column; not discussed in the text

characterize(prevalence)
  characterize(share(protocols, control-flows, non-trivial, benign))
    share(protocols, control-flows, non-trivial, benign, pop=Protocols, n=37, ncf=at-most-9) = 27/37 @ abstract p1 l27-31 c1 p9 l49-52 c1 table2 p8 l9-49 -- grey Total #nCF cells; "benign transactions typically exhibit a limited number of unique control flows" -- SPECFAIL:OTHER
  characterize(share(hacks, control-flows, unique))
    share(hacks, control-flows, unique, top-level, pop=Protocols, n=37) = 32/37 @ abstract p1 l29-31 c1 p3 l33-36 c1 p3 l59-61 c1 table2 p8 l9-49 -- ✓ in the RQ1 column; Finding: "the vast majority of hack transactions introduce unique function-level control flows"
      because: exploits(hacks) = unintended-control-flows @ p2 l12-14 c1 → share(hacks, control-flows, unique) = most
      count(hacks, control-flows, previously-observed, top-level, pop=Protocols) = 5 hacks @ p3 l36-38 c1 -- bZx, VisorFi, Opyn, DODO, Bedrock_DeFi
    share(hacks, control-flows, unique, any-level, pop=Protocols, n=37) = 36/37 @ p2 l22-24 c1 p3 l46-52 c1 -- "never observed previously in all but one hacked protocol"; the 4 ✗✓ re-entrancy hacks reuse top-level calls but are unique at deeper levels
      unless: exploit(vulnerability) = single-function-call @ p3 l40-46 c1 -- Bedrock_DeFi: 1:1 ETH/uniBTC conversion ratio, one call; "combining control flow analysis with data flow analysis" would be needed
  characterize(share(control-flows, non-trivial, actor))
    share(control-flows, non-trivial, actor=external, pop=Protocols, n=37) = 65.64 % @ table2 p8 l50 p9 l6-10 c2 -- E-Tx; mean of per-protocol ratios
      stat: mean=65.64 n=37
      share(control-flows, non-trivial, actor=external, pop=Protocols) > share(transactions, actor=external, pop=Protocols) @ p9 l7-10 c2 -- "Although external transactions account for only 13.17% of the total, they introduce 65.64%"
      share(transactions, actor=external, pop=Protocols, n=37) = 13.17 % @ table2 p8 l50 p9 l7-8 c2
    share(control-flows, non-trivial, actor=privileged, pop=Protocols, n=37) = 18.35 % @ table2 p8 l50 p9 l5-7 c2 -- P-Tx; "E-Tx and P-Tx are significant sources of non-trivial control flows"
      share(transactions, actor=privileged, pop=Protocols, n=37) = 6.11 % @ table2 p8 l50
    share(control-flows, non-trivial, actor=same-protocol, pop=Protocols, n=37) = 20.01 % @ table2 p8 l50 p9 l10-13 c2 -- S-Tx; "most users interact directly with the protocol rather than through other intermediate contracts"
      share(control-flows, non-trivial, actor=same-protocol, pop=Protocols) < share(transactions, actor=same-protocol, pop=Protocols) @ p9 l10-12 c2
      share(transactions, actor=same-protocol, pop=Protocols, n=37) = 70.14 % @ table2 p8 l50 p9 l10-11 c2
    share(control-flows, non-trivial, actor=other-defi, pop=Protocols, n=37) = 5.97 % @ table2 p8 l50 -- O-Tx
      share(transactions, actor=other-defi, pop=Protocols, n=37) = 10.58 % @ table2 p8 l50
  characterize(share(protocols, hack, first-external-ncf))
    share(protocols, hack, first-external-ncf, pop=Protocols, n=37) = 17/37 @ p9 l52-58 c1 table2 p8 l9-49 -- 0 nCF from O-Tx and exactly 1 from E-Tx; XCarnival and Harvest were hacked in 3 and 2 transactions (footnote 8, p9 l60-61 c1)

explain(detections(transactions, malicious))
  detections(transactions, malicious, reentrancy, cross-function, CrossGuard) = shown @ §3 fig1 p3 l49-65 c2 p3 l4-28 -- guard records the nested pattern <C-start, <D-start, D-end>, C-end> and blocks it unless whitelisted
  ~ detections(transactions, malicious, control-flows, function-level) ? @ p2 l40-43 c2 -- "we hypothesize that function-level control flows are sufficient to distinguish malicious from benign transactions, while remaining practical overheads"; tested by RQ1 and RQ5

propose(technique)
  propose(technique(cfi, smart-contracts, whitelisting))
    technique(cfi, smart-contracts, whitelisting, CrossGuard) ? @ abstract p1 l32-40 c1 p2 l25-33 c1 §5.4 p5 l30-63 c2 fig1 p3 l4-28 alg1 -- instruments protected contracts, deploys a guard contract that hashes each invocation's call trace and reverts a non-whitelisted re-entrant or RAW-dependent flow (Algorithm 1, p6) -- SPECFAIL:LOCUS
      defines: "The control flow of an invocation CF(ι) captures the start and end of function calls within protected contracts, abstracting away calls to external contracts unless they facilitate re-entrancy to protected contracts." (Definition 3, p4 l15-22 c2)
      defines: "An invocation ι(tx, P) is a sequence of function calls starting from an entry point in protected protocol P", re-entrant or simple (Definition 2, p4 l4-12 c2)
      defines: tracked runtime properties isRR (runtime read-only) and isRAW (read-after-write dependency), merged on return as isRR_f := isRR_f ∧ isRR_g, isRAW_f := isRAW_f ∨ isRAW_g (Definition 1, p4 l33-50 c1)
      policies(cfi, smart-contracts, whitelisting, CrossGuard) = 4 policies @ §5.1 p4 l58-68 c2 p5 l4-36 c1 p2 l30-33 c1 -- simple independent invocations, read-only invocations, runtime read-only calls, restore-on-exit writes
      heuristics(cfi, smart-contracts, whitelisting, simplification, CrossGuard) = 2 heuristics @ §5.2 p5 l38-57 c1 p5 l4-7 c2 p2 l44-48 c1 -- ERC20 calls ignored; read-after-write dependency separates independent invocations
      instrumentation(cfi, smart-contracts, whitelisting, variants, CrossGuard) = 2 variants @ p4 l52-67 c1 table1 p7 l4-24 p6 l4-37 c2 -- Algorithm 2; f_Untrusted calls EnterFunc/ExitFunc; f_Trusted is callable only by protected contracts and bypasses the guard
      optimizations(cfi, smart-contracts, whitelisting, gas, CrossGuard) = 4 optimizations @ §5.5 p7 l44-67 c1 p7 l4-26 c2 -- EOA bypass for simple invocations, static restore-on-exit slots (Heimdall), guard merged into the largest contract, administrator bypass
        count(contracts, reentrancy-guard, restore-on-exit, static, pop=Protocols) = 4 contracts @ p7 l64-67 c1 -- Optimization 2 prototype on Heimdall
        count(functions, reentrancy-guard, restore-on-exit, static, pop=Protocols) = 50 functions @ p7 l66-67 c1
  provide(availability(tool))
    availability(tool, study-results, experiments, CrossGuard) = released @ p2 l20-24 c2 -- "open access to the study results, experimental results, and our tool" at [50]

provide(correctness)
  preserve(soundness(whitelisting, policies))
    soundness(whitelisting, policies, CrossGuard) ? @ §5.3 p5 l15-20 c2 -- "Policies 1-4 are sound by design"; a prose argument per policy, no proof and no experiment -- SPECFAIL:EVIDENCE-KIND
      because: policies(whitelisting, allowed-flows) = state-equivalent-to-eoa-or-read-only @ p5 l16-20 c2 → soundness(whitelisting, policies) = by-design
  preserve(soundness(whitelisting, heuristics))
    soundness(whitelisting, heuristics, CrossGuard) ? @ §5.3 p5 l21-28 c2 -- "our heuristics operate on a best-effort basis with specific limitations"
      assume: behaviour(erc20, functions) = standard @ p5 l22-24 c2 p5 l49-53 c1 -- "extensively tested and widely used"; non-standard implementations break Heuristic 1
      unless: manipulation(state, external, oracle) = present @ p5 l24-26 c2 -- Heuristic 2 tracks read-after-write only inside protected contracts
      share(benchmarks, impacted, heuristic-limitation, pop=Protocols, n=37) = 1/37 @ p5 l26-28 c2 -- Bedrock_DeFi

provide(safety)
  increase(attacks(blocked, hacks))
    attacks(blocked, hacks, pop=Protocols, n=37, CrossGuard) = 35/37 @ abstract p1 l40-42 c1 p2 l52-54 c1 §6.2 p9 l26-28 c1 table3 p10 l48 -- "configured only once at contract deployment"; Bedrock_DeFi and Auctus not blocked
      because: exploits(hacks) = non-trivial-control-flows @ p9 l37-40 c1 → share(hacks, control-flows, unique) = most @ p3 l59-61 c1 → attacks(blocked, hacks) = most
      unless: exploit(vulnerability) = single-function-call @ §4 p4 l41-45 c2 p9 l28-36 c1 -- Bedrock_DeFi (missing input validation, one call plus two inessential ERC20 calls) and Auctus (access control, the same function called repeatedly)
      assume: access(attacker, administrative) = none @ p4 l40-41 c2 -- threat model
      assume: behaviour(administrators) = benign @ p7 l17-19 c2 -- Optimization 4 exempts their transactions from validation
      attacks(blocked, hacks, pop=Protocols, n=37, CrossGuard[base]) = 37/37 @ table3 p10 l48 -- Policies 1 and 2 only
      attacks(blocked, hacks, pop=Protocols, n=37, CrossGuard[base,rr]) = 37/37 @ table3 p10 l48
      attacks(blocked, hacks, pop=Protocols, n=37, CrossGuard[base,rr,re]) = 37/37 @ table3 p10 l48
      attacks(blocked, hacks, pop=Protocols, n=37, CrossGuard[base,rr,re,erc20]) = 36/37 @ table3 p10 l48 p10 l33 -- Bedrock_DeFi no longer blocked
      attacks(blocked, hacks, pop=Protocols, n=37, CrossGuard[feedback]) = 35/37 @ table3 p10 l48 -- 3-day feedback column
    attacks(blocked, hacks, pop=Protocols, n=37, split=test, CrossGuard) = 35/37 vs max{Trace2Inv[gcdfu], Trace2Inv[obdfu]} @ §6.5 table4 p11 l26-28 c1 p11 l30-35 c1 -- without training data; "surpasses the state-of-the-art" (p2 l55-58 c1)
    attacks(blocked, hacks, pop=Protocols, n=37, split=test, CrossGuard[ts]) = 35/37 vs max{Trace2Inv[gcdfu], Trace2Inv[obdfu]} @ table4 p11 l26-28 c1 p11 l35-36 c1
    attacks(blocked, hacks, pop=Protocols, n=37, split=test, Trace2Inv[gcdfu]) = 34/37 @ table4 p11 l26-28 c1
    attacks(blocked, hacks, pop=Protocols, n=37, split=test, Trace2Inv[obdfu]) = 29/37 @ table4 p11 l26-28 c1
    ~ attacks(blocked, hacks, pop=Protocols, n=37, restrict-external) = 17/37 @ p9 l58-59 c1 p9 l4-6 c2 -- "17 hacks could be simply prevented with zero false positive rates by restricting ALL external developers"; inferred from the 17/37 first-external-ncf protocols, not run
    ~ attacks(blocked, hacks, {CrossGuard, Trace2Inv}) ? @ p11 l40-41 c1 -- "can be used in conjunction to provide a more comprehensive security solution"; not evaluated
    attacks(blocked, hacks, CrossGuard) increasing-in protected-contracts @ §7 p11 l10-17 c2 p8 l76-79 c1 -- "with more protected contracts identified, our approach will only become more effective"; argued from the definition, never measured -- SPECFAIL:OTHER
  bound(bypassability(hacks, split-transactions))
    bypassability(hacks, split-transactions, pop=Blocked, n=35, CrossGuard) = 4/35 @ §6.4 p9 l52-55 c2 table3 p10 l48 -- "31 out of 35 hacks cannot be bypassed"; Table 3 marks Punk, DoughFina, PikeFinance, Audius ✗; manual case studies
      because: exploit(flash-loan) = single-transaction @ p9 l58-61 c2 → capital(attacker, split) = own-at-risk @ p9 l61-62 c2 → bypassability(hacks, split-transactions) = 4/35
      assume: risk(financial, own-capital, arbitrage-bots) = prohibitive @ p9 l62 c2 p10 l54 c1 -- "a scenario we deem as non-bypassable"
      unless: exploit(vulnerability) = single-function-call @ p10 l55-63 c1 -- access control, missing input validation, initialization bugs; preparatory steps can be moved to separate transactions
      share(hacks, complex-control-flow-required, pop=Blocked, n=35) = 18/35 @ p9 l54-55 c2 table3 p10 l11-47 -- ✓
      share(hacks, flash-loan-capital-required, pop=Blocked, n=35) = 13/35 @ p9 l57-58 c2 table3 p10 l11-47 -- ✓∗
    ! bypassability(hacks, split-transactions, pop=Blocked, n=35, CrossGuard) = 5/35 @ p10 l54-55 c1 -- text names five hacks including Auctus, which Table 3 marks N/A (never blocked); 31 + 5 ≠ 35

reduce(fp-rate(transactions, benign))
  fp-rate(transactions, benign, pop=Protocols, n=37, CrossGuard) = 0.26 % @ abstract p1 l42-43 c1 p2 l53-54 c1 table3 p10 l48 -- average per protocol, full history replayed; "low false positive rate"
    stat: mean=0.26 n=37
    fp-rate(transactions, benign, pop=Protocols, n=37, CrossGuard) decreasing-in heuristics @ table3 p10 l48 p2 l44-48 c1 -- 3.26, 3.09, 3.03, 0.33, 0.26 % as RR, RE, ERC20 and RAW are added; "these heuristics effectively simplify control flows, and lower false positive rates"
      because: invocations(read-only, erc20, independent) = pruned @ §5.1 §5.2 p2 l44-47 c1 → control-flows(non-trivial) = fewer @ p2 l47-48 c1 → fp-rate(transactions, benign) decreasing-in heuristics
      fp-rate(transactions, benign, pop=Protocols, n=37, CrossGuard[base]) = 3.26 % @ table3 p10 l48
      fp-rate(transactions, benign, pop=Protocols, n=37, CrossGuard[base,rr]) = 3.09 % @ table3 p10 l48
      fp-rate(transactions, benign, pop=Protocols, n=37, CrossGuard[base,rr,re]) = 3.03 % @ table3 p10 l48
      fp-rate(transactions, benign, pop=Protocols, n=37, CrossGuard[base,rr,re,erc20]) = 0.33 % @ table3 p10 l48
    fp-rate(transactions, benign, pop=Protocols, benchmark=bzx, CrossGuard) = 3.57 % @ table3 p10 l11 p9 l15-18 c2 -- highest of the 37 (called bZx2 in the text)
      share(false-positives, benchmark=bzx, actor=other-defi, CrossGuard) = 827/1025 @ p9 l19-21 c2
      share(false-positives, benchmark=bzx, actor=external, CrossGuard) = 198/1025 @ p9 l22-23 c2
    fp-rate(transactions, benign, pop=Protocols, benchmark=uwulend, CrossGuard) = 2.38 % @ table3 p10 l39 p9 l16-17 c2
      share(false-positives, benchmark=uwulend, actor=external, CrossGuard) = 465/468 @ p9 l22-23 c2
      share(false-positives, benchmark=uwulend, actor=other-defi, CrossGuard) = 3/468 @ p9 l21 c2
    fp-rate(transactions, benign, pop=Protocols, benchmark=raricapital1, CrossGuard) = 1.22 % @ table3 p10 l17 p9 l17-18 c2
      share(false-positives, benchmark=raricapital1, actor=other-defi, CrossGuard) = 74/87 @ p9 l21 c2
      share(false-positives, benchmark=raricapital1, actor=external, CrossGuard) = 13/87 @ p9 l23 c2
      share(false-positives, benchmark=raricapital1, actor=external, cause=mev, CrossGuard) = 9/13 @ p9 l24-25 c2
    themes(false-positives, legitimate, CrossGuard) = {helper-contracts, functionality-extensions} @ p9 l26-39 c2 -- a contract depositing three tokens into UwULend in one transaction; contracts looping deposit and borrow to maximise borrowing power
  fp-rate(transactions, benign, pop=Popular, n=3, CrossGuard) = 4.94 % @ table3 p10 l52 p8 l56-68 c2 -- AAVE, Lido, Uniswap under "real-world extreme conditions"
    stat: mean=4.94 n=3
    fp-rate(transactions, benign, pop=Popular, n=3, CrossGuard[base]) = 7.98 % @ table3 p10 l52
    fp-rate(transactions, benign, pop=Popular, benchmark=aave, CrossGuard) = 7.32 % @ table3 p10 l49
    fp-rate(transactions, benign, pop=Popular, benchmark=lido, CrossGuard) = 7.27 % @ table3 p10 l50
    fp-rate(transactions, benign, pop=Popular, benchmark=uniswap, CrossGuard) = 0.24 % @ table3 p10 l51
  fp-rate(transactions, benign, pop=Protocols, n=37, delay, CrossGuard[feedback]) ∈ [0.03, 0.06] % @ table3 p10 l48 p12 l13 c1 -- "integrating manual feedback enhances its accuracy"
    fp-rate(transactions, benign, pop=Protocols, n=37, delay=3d, CrossGuard[feedback]) = 0.06 % @ table3 p10 l48
    fp-rate(transactions, benign, pop=Protocols, n=37, delay=1d, CrossGuard[feedback]) = 0.05 % @ table3 p10 l48
    fp-rate(transactions, benign, pop=Protocols, n=37, delay=1h, CrossGuard[feedback]) = 0.03 % @ table3 p10 l48
    fp-rate(transactions, benign, pop=Protocols, n=37, delay, CrossGuard[feedback]) increasing-in delay @ table3 p10 l48
  fp-rate(transactions, benign, pop=Popular, n=3, delay, CrossGuard[feedback]) ∈ [0.23, 1.91] % @ table3 p10 l52
    fp-rate(transactions, benign, pop=Popular, n=3, delay, CrossGuard[feedback]) increasing-in delay @ table3 p10 l52 -- 1.91, 0.93, 0.23 % for 3 days, 1 day, 1 hour
  fp-rate(transactions, benign, pop=Protocols, n=37, split=test, CrossGuard[ts]) = 0.15 % vs min{Trace2Inv[gcdfu], Trace2Inv[obdfu]} @ table4 p11 l29 c1 p11 l35-38 c1 -- "reducing its FP% rate dramatically"; "superior to the FP% rates achieved by Trace2Inv's invariants"
  ! fp-rate(transactions, benign, pop=Protocols, n=37, split=test, CrossGuard) = 1.19 % vs min{Trace2Inv[gcdfu], Trace2Inv[obdfu]} @ table4 p11 l29 c1 p11 l30-33 c1 -- without training data CrossGuard is above EOA∧(OB∨DFU)'s 0.23 %, yet the introduction says it "surpasses the state-of-the-art" (p2 l55-58 c1)
  fp-rate(transactions, benign, pop=Protocols, n=37, split=test, Trace2Inv[gcdfu]) = 3.14 % @ table4 p11 l29 c1
  fp-rate(transactions, benign, pop=Protocols, n=37, split=test, Trace2Inv[obdfu]) = 0.23 % @ table4 p11 l29 c1

reduce(training-data(history))
  training-data(history, transactions, CrossGuard) = 0 transactions vs Trace2Inv, [66] @ abstract p1 l34-37 c1 p2 l33-37 c1 p8 l69-71 c1 -- "does not require prior knowledge of specific hacks"; "does not rely on inferring its security rules from prior benign transaction traces"
    because: rules(security) = predefined-policies @ p8 l67-71 c1 → training-data(history, transactions) = 0 transactions
    training-data(history, transactions, Trace2Inv) = 70 % @ p11 l10-13 c1 p11 l18-20 c1 -- of each protocol's history

reduce(protection-gap(deployment))
  protection-gap(deployment, CrossGuard) = 0 s @ p2 l35-37 c1 p11 l13-15 c1 -- "applies to smart contracts immediately at their initial deployments, leaving no gap of unprotected periods"; a design consequence, not measured

bound(overhead(gas))
  overhead(gas, pop=Protocols, n=37, CrossGuard) = 3.53 % @ abstract p1 l43 c1 p2 l58-59 c1 p2 l4 c2 §6.4 p10 l59-60 c2 table3 p10 l48 -- "minimal gas consumption overhead", after four optimizations; Foundry replays
    stat: mean=3.53 n=37
    because: transactions(eoa, simple-invocation) = validation-bypassed @ §5.5 p7 l46-56 c1 p10 l61-65 c2 → overhead(gas) < 5 %
    share(protocols, gas-overhead=below-5pct, pop=Protocols, n=37, CrossGuard) = 28/37 @ p10 l60-61 c2 -- "primarily due to the high proportion of EOA transactions" -- SPECFAIL:OTHER
    overhead(gas, pop=Protocols, benchmark=beanstalkfarms, CrossGuard) = 19.89 % @ table3 p10 l31 -- largest per-protocol overhead
  overhead(gas, pop=Popular, n=3, CrossGuard) = 7.52 % @ p10 l65-68 c2 table3 p10 l52 -- "a reasonable tradeoff considering the strong security guarantees"
    stat: mean=7.52 n=3
    because: transactions(contract-initiated) = frequent @ p10 l66-67 c2 → tracking(function-calls, storage-accesses) = required @ p10 l69-71 c2 → overhead(gas) > 3.53 %
    overhead(gas, pop=Popular, benchmark=aave, CrossGuard) = 14.13 % @ table3 p10 l49
  overhead(gas, benchmark=hyperithm, pop=HyperithmTx, n=166, CrossGuard) = 0.22 % vs SphereX @ p10 l72-74 c2 p10 l76-78 c1 -- industry comparison on identical transaction history; "superior efficiency through targeted optimization strategies"
    because: share(transactions, simple-invocation, optimization-1) = 127/166 @ p10 l74-76 c2 → share(transactions, deployer, optimization-4) = 38/166 @ p10 l76-77 c2 → overhead(gas) = 0.22 %
    overhead(gas, benchmark=hyperithm, pop=HyperithmTx, n=166, SphereX) = 6.09 % @ p10 l72-73 c2
      because: calls(guard, external) = every-invocation @ p10 l77 c2 p11 l4-5 c1 → overhead(gas) = 6.09 %

improve(generality)
  support(retrofit, upgradable-protocols, CrossGuard) ? @ §7 p11 l53-61 c1 p11 l4-5 c2 -- upgrade implementation contracts to instrumented versions without disrupting protocol logic
  ~ support(threats, emerging, CrossGuard) ? @ §7 p11 l44-52 c1 -- "can generalize through two mechanisms": administrator whitelisting of blocked benign flows and recorded non-trivial flows for new detection logic; "extensible"
