paper: dyma_fuzz_dynamic_direct_memory_acce
title: DyMA-Fuzz: Dynamic Direct Memory Access Abstraction for Re-hosted Monolithic Firmware Fuzzing
venue: ICSE 2026, Rio de Janeiro (icse26_testing set)
paper-version: arXiv 2602.08750v1, 9 Feb 2026, 13 pp. two-column; loci are pages and pdftotext -layout lines of that PDF
system: DyMAFuzz
name: system DyMAFuzz — DyMA-Fuzz: MultiFuzz/Icicle extended with runtime inference of DMA transfer descriptors (RAM-pointer tracking in MMIO and RAM, Ghidra buffer sizes) and just-in-time injection into DMA buffers
name: baseline MultiFuzz — MultiFuzz [4], the multi-stream firmware fuzzer DyMA-Fuzz is built on; no DMA support (the "Unhooked" bars of Fig 7 are the same configuration)
name: baseline MultiFuzzDICE — the authors' re-implementation of DICE's adjacent-pointer DMA heuristic on top of MultiFuzz (Table 3 "MultiFuzz-DICE")
name: baseline DICE — the original DICE [22] atop P2IM; Table 2 and the time-to-bug rows of Table 4
name: baseline SEmu — SEmu [46], peripheral models generated from datasheets; run only on targets with published models
name: baseline Oracle — MultiFuzz with the DMA input buffers located by hand and marked as MMIO; the "Manual-Oracle" of Fig 6
name: config unhooked — DyMA-Fuzz with DMA monitoring disabled (Fig 7 "Unhooked")
name: config unoptimised — all RAM hooked at all times instead of a region grown dynamically as DMA buffers are found (Fig 7 "Unoptimised")
name: benchmark dice-set — the seven DICE [22] binaries of Table 3: gps-receiver, guitar-pedal, midi-synth, modbus, oscilloscope, soldering-station, stepper-motor (all multi-channel I_M)
name: benchmark lwip — the four LwIP binaries from SEmu's evaluation: lwip-tcp-client, lwip-tcp-server, lwip-udp-client, lwip-udp-server (list-based I_R)
name: benchmark new-set — the three binaries added by this paper: contiki-hw, contiki-snmp (I_R) and pinetime (integrated I_I)
name: benchmark coverage-set — dice-set + lwip + new-set, the 14 binaries of Table 3
name: benchmark unit-tests — the 80 arm DMA and non-DMA unit-test binaries of DICE and P2IM (Table 2)
name: benchmark dice-benchmark — the bugs DICE reported in midi-synth and modbus (Table 4)
name: benchmark contiki — Contiki-NG versions carrying the eight DMA-triggered CVEs of Fig 6
name: benchmark non-dma — the six P2IM binaries without DMA used for throughput (Fig 7): cnc, console, drone, reflow-oven, robot, steering-control
name: term ram-pointer — a word-sized value that falls inside the MCU's RAM range; the only descriptor component every studied interface has
name: term hooks — Icicle memory hooks on RAM/MMIO reads and writes that implement the analysis
name: term 96h — the 96-hour, 10-trial campaigns of Table 3
name: term 12h — the 12-hour, 5-trial campaigns of Fig 7
family: exploration — coverage, time-to-coverage
family: detection — recall, false-positives, detections, share
family: dma-interface — interfaces, locations, layout, component
family: bug-finding — time-to-bug, survival
family: robustness — size, count
pop: McuStudy — Cortex-M MCUs from four manufacturers on the RiotOS supported-CPU list, datasheets read by hand (Table 1) n=8
pop: Binaries — the evaluation dataset: unit tests plus DMA firmware, 11 product families, 6 manufacturers n=94
pop: UnitTests — arm DMA (32, 11 product lines, 5 manufacturers) and non-DMA (48, 5 MCUs) unit-test binaries from DICE and P2IM n=80
pop: CoverageSet — DMA-enabled real firmware of Table 3: 7 from DICE, 4 LwIP from SEmu, 3 new n=14
pop: CveSet — Contiki-NG versions with CVEs triggered by DMA-delivered input, from Fuzzware with the manual DMA patches removed n=8
pop: OverheadSet — non-DMA binaries from P2IM used to measure throughput n=6
note: No artifact package was provided for this study; the code is at github.com/DyMA-Fuzz/DyMA-Fuzz and the binary list at github.com/DyMA-Fuzz/DyMA-Fuzz-Experiments (p2 l88-89, p7 l57-58). No artifact: lines are written.
note: Fuzzing setup (p7 l4-11): 96-hour trials, 10 trials per binary, one core of an AMD Threadripper Pro 5995WX per instance; Mann-Whitney U at the 0.01 level (Table 3 caption p8 l6-7).

# §3 — DMA controller study (Table 1): eight MCUs, four manufacturers
characterize(dma-interface)
  characterize(dma-interface(dma, descriptor))
    interfaces(dma, descriptor, unique, per-mcu, McuStudy) ∈ [1, 13] @ §3 table1 p3 l71-89 -- STM32F0, SAM L10, SAM 4S, CC2538 have 1; STM32F7 and nRF51 5; nRF53 13
    locations(dma, descriptor, McuStudy) = {mmio, integrated, ram} @ §3.1 table1 p3 l94-97 p4 l4-8 -- the three interface types I_M (dedicated MMIO region), I_I (inside the peripheral's own MMIO) and I_R (descriptor list or array in RAM); STM32F7 and CC26X0 use more than one
    layout(dma, descriptor, McuStudy) depends-on product @ §3.1.4 p4 l4-8 p4 l32-35 -- "we do not find the use of one structure consistent within that manufacturer, or even a product family"; SAM L10 list-based vs SAM 4S integrated; nRF53 adds new layouts over nRF51
    component(dma, descriptor, consistent, McuStudy) = ram-pointer @ §3 p4 l40-55 p4 l36-39 -- Key Takeaway: a pointer to a buffer in RAM is the only component present in every interface; peripheral pointers and transfer sizes are often implicit or packed with other fields
      because: integration(dma, peripheral) = in-peripheral-mmio @ §3.1.2 p4 l34-38 → pointer(descriptor, peripheral) = implicit @ p4 l41-43 → size(descriptor, transfer) = implicit-or-packed @ p4 l44-49 p4 l20-26 → component(dma, descriptor, consistent) = ram-pointer

# §4.1.1 design premise
explain(detection)
  explain(share(values, mmio-writable))
    share(values, mmio-writable, ram-pointer, mcu=stm32f0) < 0.001 % @ §4.1.1 fig4 p5 l14-16 p5 l23-26 -- modern 32-bit MCUs hold kilobytes of RAM, so almost no value writable to MMIO is a valid RAM pointer; the basis of the exclusion heuristic
  explain(false-positives(dma, detection))
    false-positives(dma, detection, coverage-set, MultiFuzzDICE) > 0 @ §7 p10 l69-79 p11 l4-7 -- "false positives are encountered often" once all firmware-accessed MMIO registers are in the fuzzer's scope; no count printed; control registers had to be excluded by hand for DICE to work on MultiFuzz
      because: patterns(mmio, read-modify-write) = fuzzer-controlled @ §7 p10 l73-77 → values(mmio, pointer-like, written) > 0 → heuristic(dma, adjacent-pointer-pair) = triggered @ p10 l77-79 → false-positives(dma, detection) > 0
      unless: modelling(register, fuzzer) = p2im-style @ p11 l4-7 -- P2IM does not fuzz every MMIO register, which is why the original DICE sees fewer

# §6.1 — RQ1: DMA identification accuracy (Table 2)
improve(detection)
  increase(recall(dma, detection))
    recall(dma, detection, unit-tests, n=32, DyMAFuzz) = 100 % vs DICE @ §6.1 table2 p7 l48-56 p7 l59-63 -- 32 of 32 DMA binaries (11 product lines, 5 manufacturers); DICE 26 of 32 (81%); one 5-minute fuzzing run per binary; truth by manual datasheet check of the flagged MMIO register
      because: share(values, mmio-writable, ram-pointer) < 0.001 % @ §4.1.1 fig4 p5 l23-26 → registers(mmio, non-pointer-written) = excluded @ p5 l28-31 → registers(mmio, pointer-written, unexcluded) = dma-address @ p5 l39-42 → recall(dma, detection) = 100 %
      assume: usage(dma, firmware) = peripheral-io @ §7.1 p11 l51-57 -- a memory-to-memory DMA (hardware memcpy) would be fuzzed as input; none observed in the 14 binaries
      assume: implementation(dma, firmware) = correct @ §7.1 p11 l20-27 -- transfer counts larger than the buffer would not be caught
  increase(detections(dma, detection))
    detections(dma, detection, integrated, missed-by-baseline, DyMAFuzz) = 6 vs DICE @ §6.1 p7 l63-68 -- the six configurations DICE missed are all integrated (I_I) interfaces with no peripheral pointer register
      because: pointers(descriptor, dma, integrated) = 1 @ §3.1.2 p4 l38-43 → heuristic(dma, adjacent-pointer-pair) = unmet @ p2 l28-32 p7 l65-68 → detections(dma, detection, integrated) = 6
  bound(false-positives(dma, detection))
    false-positives(dma, detection, unit-tests, n=80, DyMAFuzz) = 0 @ §6.1 table2 p7 l48-56 p7 l59-63 -- 0 of 32 DMA binaries and 0 of 48 non-DMA binaries; DICE also 0; NRF51822_SPI_slave moved to the non-DMA set after manual analysis (p7 l33-39)
      because: values(mmio, written) = tracked-across-testcases @ §4.1.1 p5 l31-42 → registers(mmio, once-non-pointer) = excluded-forever @ p5 l37-40 → accesses(mmio, non-word-sized) = excluded @ p5 l43-47 → false-positives(dma, detection) = 0
      unless: share(values, word-sized, ram-address) increasing-in address-narrowness @ §7.1 p11 l13-19 | address-width=16bit -- prior work found 8- and 16-bit MCUs typically lack DMA
      unless: peripheral(memory-watch) = bus-monitor-without-access @ §7.1 p11 l7-12 -- watched regions would be marked as DMA inputs and mutated
    false-positives(dma, detection, coverage-set, no-manual-models, DyMAFuzz) = 0 @ §7 p11 l7-15 -- validated without the manually categorised control registers that MultiFuzz-DICE needs; registers written with fuzzer-derived values are discarded quickly
      because: values(mmio, fuzzer-derived) = non-pointer @ p11 l7-10 → registers(mmio, fuzzer-written) = excluded → false-positives(dma, detection) = 0

improve(generality)
  improve(platforms(dma))
    platforms(dma, product-families, Binaries) = 11 @ §6 p7 l48-53 -- 6 manufacturers; multi-channel, integrated and list-based interfaces
    platforms(dma, product-families, outside-study, Binaries) = 82 % @ §6 p7 l54-56 -- and 33% of the manufacturers are outside the §3 study set, so the heuristics were not tuned to the evaluation set

improve(usability)
  reduce(effort(manual, dma))
    effort(manual, dma, configuration, DyMAFuzz) = 0 @ abstract p1 l33-35 p2 l84-88 p10 l35-36 -- no datasheets, no pre-defined interfaces, no manual configuration
      unless: symbols(binary, type) = missing @ §7 p11 l30-35 → structures(packet, ghidra) = merged-into-one-array → effort(manual, dma) > 0 -- LwIP: 10 packet structures needed manual separation
      unless: symbols(binary, debug) = stripped @ p11 l37-39 → size(dma, buffer, inferred) = shrunk → effort(manual, dma) > 0 -- 4 binaries needed manual merging

# §6.2 — RQ2: block coverage after 96 h (Table 3, Fig 5)
increase(exploration)
  increase(coverage(blocks))
    coverage(blocks, median, 96h, coverage-set, DyMAFuzz) ≤ +122 % vs MultiFuzz, MultiFuzzDICE, SEmu @ abstract p1 l36-39 p2 l90-93 -- "up to 122% higher code coverage"; best case pinetime 7.1% → 15.9% median; an "up to" envelope whose low end (stepper-motor vs MultiFuzzDICE, ns) the abstract does not print, so it is written as a bound, which rule 3 reads as the wrong direction under increase -- SPECFAIL:OTHER
    coverage(blocks, median, 96h, coverage-set, n=14, DyMAFuzz) > 0 % vs MultiFuzz @ §6.2 table3 p9 l40-42 -- "an increase in coverage across the board, statistically significant in almost every case": 12 of 14 at p<0.01; guitar-pedal p=0.12 and lwip-tcp-server p=0.08
      coverage(blocks, median, 96h, coverage-set, gps-receiver, DyMAFuzz) = 44.1 % vs MultiFuzz, SEmu, MultiFuzzDICE @ table3 p8 l11 -- MultiFuzz 12.1%, SEmu 11.8%, MultiFuzzDICE 43.4% (min 35.2%, max 47.6%, memory corruption); p<0.01 against the first two, no test against MultiFuzzDICE -- SPECFAIL:STATISTICS
        stat: test=mann-whitney-u p<0.01 n=10
        note: MultiFuzzDICE's GPS numbers are starred: strlen() on a never-terminated input makes DICE grow the inferred buffer until state variables are overwritten (§7 p11 l16-21).
      coverage(blocks, median, 96h, coverage-set, guitar-pedal, DyMAFuzz) = 27.3 % vs MultiFuzzDICE @ table3 p8 l12 -- MultiFuzzDICE 27.2%
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, guitar-pedal, DyMAFuzz) = ns vs MultiFuzz @ table3 p8 l12 -- 27.3% vs 27.2%
        stat: test=mann-whitney-u p=0.12 n=10
      coverage(blocks, median, 96h, coverage-set, midi-synth, DyMAFuzz) = 46.8 % vs MultiFuzz, SEmu @ table3 p8 l13 -- MultiFuzz 29.6%, SEmu 20.6%; identical to MultiFuzzDICE
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, modbus, DyMAFuzz) = 58.9 % vs MultiFuzz @ table3 p8 l16 -- MultiFuzz 49.4%; identical to MultiFuzzDICE
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, oscilloscope, DyMAFuzz) = 27.5 % vs MultiFuzz, SEmu, MultiFuzzDICE @ table3 p8 l17 -- MultiFuzz 26.4%, SEmu 5.6%, MultiFuzzDICE 27.4%
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, soldering-station, DyMAFuzz) = 51.1 % vs MultiFuzz, SEmu, MultiFuzzDICE @ table3 p8 l18 -- MultiFuzz 47.1%, SEmu 31.2%, MultiFuzzDICE 47.1%
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, stepper-motor, DyMAFuzz) = 37.3 % vs MultiFuzz @ table3 p8 l19 -- MultiFuzz 26.3%
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, stepper-motor, DyMAFuzz) = ns vs MultiFuzzDICE @ table3 p8 l19 -- 37.3% vs 37.4%
        stat: test=mann-whitney-u p=0.17 n=10
      coverage(blocks, median, 96h, coverage-set, lwip-tcp-client, DyMAFuzz) = 29.2 % vs MultiFuzz, MultiFuzzDICE @ table3 p8 l20 -- MultiFuzz 26.7%, MultiFuzzDICE 26.6%; max 34.4%
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, lwip-tcp-server, DyMAFuzz) = 29.3 % vs SEmu, MultiFuzzDICE @ table3 p8 l24 -- SEmu 26.5%, MultiFuzzDICE 26.7%; max 35.1%
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, lwip-tcp-server, DyMAFuzz) = ns vs MultiFuzz @ table3 p8 l24 -- 29.3% vs 29.1%
        stat: test=mann-whitney-u p=0.08 n=10
      coverage(blocks, median, 96h, coverage-set, lwip-udp-client, DyMAFuzz) = 34.9 % vs MultiFuzz, SEmu, MultiFuzzDICE @ table3 p8 l25 -- MultiFuzz 23.4%, SEmu 26.3%, MultiFuzzDICE 27.2%
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, lwip-udp-server, DyMAFuzz) = 39.3 % vs MultiFuzz, SEmu, MultiFuzzDICE @ table3 p8 l26 -- MultiFuzz 20.2%, SEmu 22.2%, MultiFuzzDICE 20.2%
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, contiki-hw, DyMAFuzz) = 46.1 % vs MultiFuzz, MultiFuzzDICE @ table3 p8 l31 -- both 25.0%
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, contiki-snmp, DyMAFuzz) = 52.4 % vs MultiFuzz, MultiFuzzDICE @ table3 p8 l32 -- both 29.0%
        stat: test=mann-whitney-u p<0.01 n=10
      coverage(blocks, median, 96h, coverage-set, pinetime, DyMAFuzz) = 15.9 % vs MultiFuzz, MultiFuzzDICE @ table3 p8 l33 -- both 7.1%; the source of the abstract's "up to 122%"
        stat: test=mann-whitney-u p<0.01 n=10
    coverage(blocks, median, 96h, dice-set, DyMAFuzz) ≈ 0 % vs MultiFuzzDICE @ §6.2 p8 l79-82 -- "similar results": midi-synth and modbus identical, stepper-motor ns; both methods detect the I_M buffers
      because: interfaces(dma, dice-set) = multi-channel-mmio @ table3 p8 l11-19 → detection(dma, buffer, adjacent-pointer-heuristic) = correct @ p8 l81-83 → injection(dma, data) = same → coverage(blocks, dice-set) ≈ 0 %
      unless: reads(buffer, dma, adc-samples) = sparse @ p8 l80-85 → size(buffer, inferred, sequential-access) < size(buffer, true) → coverage(blocks) < DyMA -- oscilloscope and soldering-station: DICE's length inference stops at the gaps
    coverage(blocks, median, 96h, new-set, {MultiFuzz, MultiFuzzDICE}) = 25.0 % @ table3 p8 l31 p9 l37-39 -- contiki-hw: identical for both, no DMA injected; DyMA-Fuzz 46.1%
    coverage(blocks, median, 96h, new-set, {MultiFuzz, MultiFuzzDICE}) = 29.0 % @ table3 p8 l32 p9 l37-39 -- contiki-snmp
    coverage(blocks, median, 96h, new-set, {MultiFuzz, MultiFuzzDICE}) = 7.1 % @ table3 p8 l33 p9 l37-39 -- pinetime
      because: interfaces(dma, new-set) = list-based-or-integrated @ table3 p8 l31-33 → detection(dma, buffer, adjacent-pointer-heuristic) = none @ p8 l83-86 p9 l37 → injection(dma, data) = 0 → coverage(blocks, new-set) = mmio-only
    coverage(blocks, median, 96h, lwip, DyMAFuzz) ≥ 0 % vs SEmu @ §6.2 p9 l54-57 -- "similar or higher coverage compared to SEmu"; SEmu beats MultiFuzz on all four LwIP binaries
      ! coverage(blocks, median, 96h, lwip, lwip-tcp-client, DyMAFuzz) = 29.2 % vs SEmu @ table3 p8 l20 -- SEmu median 30.6% is higher (p=0.01, at the paper's 0.01 threshold); DyMA-Fuzz's max 34.4% vs 33.7%
        stat: test=mann-whitney-u p=0.01 n=10
    coverage(blocks, coverage-set, MultiFuzzDICE) > 0 % vs DICE @ §6 p7 l15-17 -- "our reimplementation on MultiFuzz showed higher coverage in every case", the reason the original DICE is omitted from Table 3; no numbers printed
  reduce(time-to-coverage(blocks))
    time-to-coverage(blocks, 99pct-of-final, midi-synth, {DyMAFuzz, MultiFuzz, MultiFuzzDICE, SEmu}) < 15 min @ fig5 p8 l75-77 -- also oscilloscope; omitted from Fig 5 for that reason

explain(exploration)
  explain(coverage(blocks, gain))
    coverage(blocks, gain, DyMAFuzz) depends-on input-structure @ §6.2 p9 l42-49 -- structured multi-type messages (gps-receiver, modbus, midi-synth, contiki) gain most; ADC samples used only in calculations (guitar-pedal, oscilloscope, soldering-station) gain least
      because: messages(input, typed) = many @ p9 l46-48 → sections(code, per-message-type) = dedicated @ p9 l47-48 → coverage(blocks, gain) increasing-in message-types
      unless: input(dma, adc-samples) = calculation-only @ p9 l42-45 -- the values never select a system state
  explain(coverage(blocks, dice-set))
    coverage(blocks, median, 96h, dice-set, SEmu) < 0 % vs MultiFuzz @ table3 p9 l50-53 §7 p10 l55-67 -- gps-receiver 11.8% vs 12.1%, midi-synth 20.6% vs 29.6%, oscilloscope 5.6% vs 26.4%, soldering-station 31.2% vs 47.1%; no DMA data observed being injected
      because: models(peripheral, published) = incomplete @ §7 p10 l55-62 → triggers(interrupt, modelled) = missing → injection(dma, data, buffers) = 0 → coverage(blocks, dice-set) < mmio-fuzzer
      unless: expertise(mcu-peripherals, semu-rules) = available @ p10 l62-67 -- the models could be repaired by hand

# §6.3 — RQ3: bug finding (Table 4, Fig 6)
find(bugs)
  replicate(bugs(dma))
    bugs(dma, dice-benchmark, reproduced, DyMAFuzz) = 100 % vs DICE @ §6.3 p9 l49-50 p9 l70-72 -- every crash DICE reported: two free() calls on non-heap memory in midi-synth, a buffer over-read and a buffer overflow in modbus
    bugs(dma, coverage-set, new, DyMAFuzz) = 0 @ §6.3 p9 l60-62 -- 13 of the 14 binaries were fuzzed in prior work; no new bugs, several known ones reproduced
  find(bugs(cve))
    bugs(cve, contiki, dma-triggered, triggered-at-least-once, n=8, {DyMAFuzz, Oracle}) = 8 @ §6.3 fig6 p10 l4-23 -- 8 of 8 CVEs (over-reads, overflows, null dereferences, infinite recursion); the oracle is MultiFuzz with hand-marked DMA buffers; prior DMA fuzzers either miss this DMA type or lack models for the MCU (p9 l61-63)
      bugs(cve, contiki, dma-triggered, triggered-at-least-once, every-trial, within-15min, {DyMAFuzz, Oracle}) = 3 @ p10 l4-7 -- simple trigger conditions: unvalidated user-supplied indexes and sizes
      bugs(cve, contiki, dma-triggered, triggered-at-least-once, every-trial, {DyMAFuzz, Oracle}) = 5 @ p10 l4-11 -- adds CVE-2020-12141 and CVE-2023-23609, which need several related messages and took significantly longer
      bugs(cve, contiki, dma-triggered, triggered-at-least-once, some-trials, {DyMAFuzz, Oracle}) = 3 @ p10 l20-27 -- CVE-2023-28116, CVE-2023-29001, CVE-2023-31129: neither fuzzer triggers them in all 10 trials within 96 h; ordered operation sequences, large specific values, validity constraints
        stat: n=10

characterize(bug-finding)
  characterize(survival(bugs, cve, contiki))
    survival(bugs, cve, contiki, 96h, DyMAFuzz) ? vs Oracle @ fig6 p9 l33-34 p10 l38-42 -- Key Takeaway iii: "as effective as the Manual Oracle... similar survival probabilities and profiles over 96 hours"; the eight survival curves are the evidence and no summary number is printed, so ? misreads a measured result -- SPECFAIL:NO-NUMBER

reduce(time-to-bug)
  reduce(time-to-bug(dma, dice-benchmark))
    time-to-bug(dma, dice-benchmark, median, DyMAFuzz) ≤ 5 min vs DICE @ §6.3 table4 p9 l37-45 p9 l50-54 -- "noticeably faster"; DICE medians 4 m, 1 h 37 m and 40 m against the original authors' implementation
      time-to-bug(dma, dice-benchmark, median, midi-synth, free-on-global, DyMAFuzz) = 1 min vs DICE @ table4 p9 l43 -- DICE 1 m / 4 m / 28 m (min/med/max); DyMA-Fuzz 1 m in every trial
      time-to-bug(dma, dice-benchmark, median, modbus, buffer-overread, DyMAFuzz) = 5 min vs DICE @ table4 p9 l44 -- DICE 37 m / 1 h 37 m / 6 h 12 m; DyMA-Fuzz 1 m / 5 m / 23 m
      time-to-bug(dma, dice-benchmark, median, modbus, buffer-overflow, DyMAFuzz) = 1 min vs DICE @ table4 p9 l45 -- DICE 19 m / 40 m / 55 m; DyMA-Fuzz 1 m in every trial
      because: throughput(executions, multi-stream-fuzzer) = higher @ §5 p6 l38-44 p9 l53-54 → mutations(input, stream-specific) = targeted @ p6 l39-41 → time-to-bug(dma, dice-benchmark) decreasing-in throughput
  bound(time-to-bug(cve, contiki))
    time-to-bug(cve, contiki, max, DyMAFuzz) ≤ 51 h @ §6.3 p10 l30-34 -- CVE-2023-29001 took longest; "within reason for real-world fuzzing"

# §6.4 — RQ4: runtime overhead of the memory hooks (Fig 7)
bound(overhead)
  bound(overhead(hooks))
    throughput(hooks, executions, 12h, non-dma, n=6, DyMAFuzz) ∈ [-8, +7] % vs DyMAFuzz[unhooked] @ §6.4 fig7 p10 l73-80 p10 l4-11 -- change in median execution count over 5 trials of 12 h on six P2IM binaries without DMA; "negligible"
      stat: n=5
      because: hooks(ram) = none-until-dma-found @ §5 p6 l49-52 p10 l11-14 → memory(hooked, no-dma-detected) = mmio-only @ p10 l13-14 → throughput(hooks, executions, non-dma) ≈ unchanged
      assume: overhead(throughput, hooks) increasing-in share-of-memory-monitored @ p10 l21-22 -- stated as an expectation, not measured
      unless: descriptors(dma, in-ram) = list-based @ p10 l22-25 → monitoring(ram, linked-lists) = additional → overhead(throughput, hooks) = higher -- and such binaries are exactly those MMIO-only fuzzers cannot fuzz
    throughput(hooks, executions, 12h, non-dma, DyMAFuzz[unoptimised]) ∈ [-72, -35] % vs DyMAFuzz[unhooked] @ §6.4 fig7 p10 l14-20 -- all RAM hooked at all times; an approximation of the cost relative to the hand-marked memory sections of the §6.3 oracle
    slowdown(hooks, time-to-bug, cve, contiki, max, DyMAFuzz) ≈ 4× vs Oracle @ §6.3 p10 l11-19 -- maximum time to trigger CVE-2020-12141 and CVE-2023-23609; the oracle is also faster on the three intermittently found CVEs (p10 l26-30)
      because: models(dma, runtime-identified) = late @ p10 l13-14 → resets(fuzzer, on-model-change) > 0 @ §5 p6 l55-60 p7 l4-11 → buffers(dma, list-based) = multi-page @ p10 l15-17 → hooks(memory, executed) = large-share-of-global-accesses @ p10 l17-18 → slowdown(hooks, time-to-bug) ≈ 4×

# §7 — discussion: robustness of buffer-size inference
characterize(robustness)
  characterize(size(dma, buffer, inferred))
    size(dma, buffer, inferred, DyMAFuzz) depends-on debug-symbols @ §7 p11 l30-43 -- Ghidra works best with type and symbol information; stripping symbols leaves some binaries unaffected and shrinks the inferred size in others
      note: LwIP binaries lack type information, so Ghidra merges the 10 packet structures into one byte array that must be separated by hand (p11 l33-35).
    size(dma, buffer, inferred, stack, pinetime, DyMAFuzz) ∈ [1, 4] bytes @ §7 p11 l43-45 -- Pinetime's DMA transfers use stack buffers; caught by the sequential-access fallback, not Ghidra
    size(dma, buffer, inferred, end-pointer, cc2538, DyMAFuzz) = correct @ §7 p11 l22-29 -- CC2538 descriptors point at the end of the buffer; start and size still found; an option fuzzes the whole buffer regardless of the pointer offset
      because: size(dma, buffer, static-analysis) independent-of pointer(dma, runtime) @ p11 l24-27 → size(dma, buffer, inferred) = correct
  characterize(count(binaries))
    count(binaries, stripped-symbols, size-shrunk, DyMAFuzz) = 4 @ §7 p11 l37-39 -- each needed manual merging; fuzzing still possible with the smaller buffer but reachable paths may be constrained
    count(binaries, stripped-symbols, size-unchanged, DyMAFuzz) = 5 @ §7 p11 l35-37 -- "the Contiki binaries, and 3 of the DICE binaries", read as the two Contiki binaries of Table 3 plus three
    count(binaries, coverage-set, memcpy, cpu-based) = 13 @ §7.1 p11 l57-60 -- of 14; no memory-to-memory DMA observed, supporting the peripheral-I/O assumption
