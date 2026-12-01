# Task 2: a sentence that says why one effect leads to another

The v1.0/v1.1 tree says *what* is claimed and *where* the evidence is. It cannot say *why*: CEA4's warrant lives in `--` glosses that nothing parses. Three detail lines fix that. They attach to a statement like `artifact:` does, and they reuse the statement grammar, so a link in a chain is a fragment a reader already knows how to write.

## Grammar (adds to §2 details)
```ebnf
detail     += | indent [ "!" ws ] "because:" ws chain NL          (* mechanism: why the statement holds *)
              | indent "unless:" ws chain NL                        (* rebuttal: the condition under which it fails *)
              | indent "assume:" ws chain NL                        (* premise the mechanism needs *)
chain       = link { ws "→" ws link } [ ws "|" ws cond { "," ws cond } ] ;
link        = mexpr [ ws relation ws value [ ws unit ] ] [ ws "@" ws loci ] ;   (* system-free; no vs *)
```
- A `because:` chain has at least two links. Read `A → B` as "A, therefore B". The last link should restate the parent statement's measure; if it does not, the chain explains something else and the checker says so.
- Each link may carry its own `@` locus, so a mechanism assembled from three places in the paper is traceable link by link.
- `unless:` is one or more links naming the condition that breaks the parent; it is the Toulmin rebuttal, and it is where the earlier `!` siblings for rebuttals should move.
- `assume:` names a premise the chain relies on and the paper does not test. It is the enthymeme made visible.
- Links are system-free on purpose: a mechanism is a claim about a class, and two papers stating the same chain should merge on it like verb goals do.

## Worked sentences (from cea/v2/CLAIMS.md)

**Virtines I3**, slowdown = 1 + c/w
```
slowdown(isolation, call) decreasing-in work @ §6.1 fig11 p652
  because: cost(isolation, call) = fixed @ §5.2 p650 → share(cost, call) decreasing-in work → slowdown(isolation, call) decreasing-in work
  assume: cost(isolation, call) independent-of work
  unless: exits(isolation, call) increasing-in io → cost(isolation, call) increasing-in io @ §6.3 p653
```

**Virtines I5**, when snapshotting pays
```
speedup(isolation, snapshot) increasing-in init-work @ §6.1 §6.5
  because: latency(restore, snapshot) ∝ image-size @ fig12 p653 → latency(init, skipped) increasing-in init-work → speedup(isolation, snapshot) increasing-in init-work
  unless: bandwidth(memory) = limited @ E7 p662 | image-size > 2MB
```

**SafePM I2**, sanitizer coverage follows the allocator
```
attacks(memory, heap) depends-on allocator-interception @ table5 p518
  because: metadata(shadow) updated-by allocator-hooks @ §4 p511 → coverage(heap, objects) = hooked-allocators-only → attacks(memory, heap) depends-on allocator-interception
  unless: instrumentation(stack, globals) = allocator-independent @ table5 p518 -- coverage never falls to zero
```

**VMSH I2**, why IOPS suffer more than bandwidth under ptrace interposition
```
slowdown(vm, interposition) increasing-in exit-rate @ fig6 p688
  because: interposition(ptrace, kvm-run) = per-exit @ §5 p685 → cost(exit) increasing-in interposition → exits(io, small-block) > exits(io, large-block) → slowdown(vm, interposition) increasing-in exit-rate
  unless: filter(mmio, in-kernel) = on @ §5 p686 -- ioregionfd forwards only the interposer's range
```

## What this buys
- CEA4 has a slot. A claim with `because:` and `unless:` reaches CEA4 mechanically; one without stays at CEA3 no matter how many `stat:` lines it has.
- The interesting-claims generators map onto it: G2 cause → `because:`, G8 rebuttal → `unless:`, G6 enthymeme → `assume:`.
- Merging gains a second axis: two papers that share a `because:` chain share a mechanism, which is a stronger link than sharing `bound(overhead)`.

## Relations added for links
`independent-of`, `updated-by`, `∝` already exists; links otherwise use the v1.1 relation list. `= fixed`, `= per-exit`, `= on` are word values, allowed by v1.0.

## Checker
`language/dsl_v11.js` parses `because:`, `unless:`, `assume:` as details with parsed links; warns when a link names a system, when a chain has one link, or when a link fails to parse. Not yet checked: that the last link's measure matches the parent's.
