paper: task2-example
title: because lines on four v2 claims
venue: none
system: Wasp
name: system Wasp — virtine runtime
name: system VMSH — guest overlay
name: system SafePM — PM sanitizer
family: mechanism — cost, share, exits, metadata, coverage, interposition, filter, instrumentation, bandwidth

bound(overhead)
  bound(overhead(isolation, call))
    slowdown(isolation, call) decreasing-in work @ §6.1 fig11 p652
      because: cost(isolation, call) = fixed @ §5.2 p650 → share(cost, call) decreasing-in work → slowdown(isolation, call) decreasing-in work
      assume: cost(isolation, call) independent-of work
      unless: exits(isolation, call) increasing-in io → cost(isolation, call) increasing-in io @ §6.3 p653
explain(performance)
  explain(speedup(isolation, snapshot))
    speedup(isolation, snapshot) increasing-in init-work @ §6.1 §6.5 p652
      because: latency(restore, snapshot) ∝ image-size @ fig12 p653 → latency(init, skipped) increasing-in init-work → speedup(isolation, snapshot) increasing-in init-work
      unless: bandwidth(memory) = limited @ E7 p662 | image-size > 2MB
provide(safety)
  provide(safety(memory, heap))
    attacks(memory, heap) depends-on allocator-interception @ table5 p518
      because: metadata(shadow) updated-by allocator-hooks @ §4 p511 → coverage(heap, objects) = hooked-allocators-only → attacks(memory, heap) depends-on allocator-interception
      unless: instrumentation(stack, globals) = allocator-independent @ table5 p518 -- coverage never falls to zero
explain(overhead)
  explain(overhead(vm, interposition))
    slowdown(vm, interposition) increasing-in exit-rate @ fig6 p688
      because: interposition(ptrace, kvm-run) = per-exit @ §5 p685 → cost(exit) increasing-in interposition → exits(io, small-block) > exits(io, large-block) → slowdown(vm, interposition) increasing-in exit-rate
      unless: filter(mmio, in-kernel) = on @ §5 p686 -- ioregionfd forwards only the interposer's range
