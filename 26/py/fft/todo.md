# TODO

## Stabilized FFTs for optimization (asked 2026-12-01, not yet run)

### The suggestion

Just for optimization:

- depth 6;
- select all the FFTs within epsilon of the best one;
- build vectors of the ranges each one uses;
- find the FFT in the middle of that epsilon set, i.e. the stable
  conclusion, and move that one over for testing.

So two arms, both with pre-discretization:

    fft(d=6, bins=16, stabilize=False)
    fft(d=6, bins=16, stabilize=True)

Questions: critique this. How to build a unified "average" tree? What
epsilon to use?

### The critique

The core idea is sound: pick a typical member of the near-best set
instead of the single luckiest. Three details would undercut it as
stated; each has a simple fix.

**What is right about it**

- The current pick is over-optimistic. With 45 labels the "best leaf"
  is often the mean of 3 rows. Taking the minimum over a dozen such
  means rewards luck. Choosing from a near-best set is a standard cure.
- "The tree in the middle" is the right notion of average. Tree
  structures cannot be averaged (a cut on `Volume` and a cut on
  `origin` have no midpoint), so a real member nearest all the others
  is the only clean "average tree".

**Problems**

1. The fan is tiny and half of it is duplicates.
   - With 45 labels the tree stops at about 12 leaves, so there are
     about 12 FFTs (measured on 40 sets at depth 5: mean 11.6, range 8
     to 13). Depth 6 will not change that: the tree runs out of rows,
     not depth.
   - FFTs come in twin pairs: when a node's two children are both
     leaves, swapping which one "exits" gives the identical model.
   - So the near-best set may be 2 to 4 distinct models, and the middle
     of 3 things is not very stable. Dedupe first; expect a small
     effect.
2. All the FFTs share one tree. Every member has the same root cut and
   the same bins. The real instability is "a different 45 labels gives
   a different tree", and no choice within one fan can address that.
   A stronger variant: grow a few trees from resamples of the 45
   labels, pool their fans, and still ship one middle FFT. The
   ensemble is used only to choose, so the output remains a single
   readable FFT.
3. Range vectors need care. An FFT's tests include `>`, `!=` and
   symbols, so "the ranges it uses" is not a plain list of intervals.
   Pre-discretization gives a clean form: for each column, the set of
   bins a row may have and still reach the best leaf. Distance between
   two FFTs is then the mean, over columns, of how little those sets
   overlap (1 - Jaccard).

**A simpler alternative for "middle"**

Compare behaviour instead of structure: each FFT's vector is the set
of training rows that land in its best leaf; distance is 1 - Jaccard
of those sets. About 3 lines; handles symbols and twins automatically
(twins are at distance 0); measures what optimization cares about
(which rows get picked). Range vectors are better only if the
explanation itself must be stable.

**What epsilon**

Use the noise in the best leaf itself: within one standard error of
the best score, where the standard error is `sqrt(var / n)` of the
best leaf. Both numbers are already stored on every leaf.

- It adapts: a 3-row best leaf gives a wide epsilon (we know little),
  a 20-row leaf a narrow one.
- It is the same logic as the "one standard error" rule used to prune
  trees.
- The alternative, 0.35 x the standard deviation of y, is simpler but
  probably too generous here: with a dozen FFTs it would likely admit
  nearly all of them.

**How to test it**

Two arms on the 40 sets, same splits (5x2 cross-validation, 45 labels
to train, label the model's top 5 test rows, keep the best, score by
win). Report three things, since mean win alone may not move:

- mean win;
- the standard deviation of win across each set's 10 runs (stability
  is the goal);
- how many distinct FFTs are in the epsilon set (was there anything to
  stabilize?).

**Recommendation**

One standard error for epsilon, dedupe twins, behaviour-based middle
first. If that shows nothing, the single-tree limit (problem 2) is the
likely reason, and the resampled version is the next step.
