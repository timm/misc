# Zhi, notes from yesterday

i rushed you through things yesterday so i coded some stuff. for you,
the immediate thing is

- i have a tiny code base illustrating pre-discretization before
  ensemble generation (see findings 5,9 below)
- in that code base, no loss seen when pre-discretized. and there were
  runtime gains and explanation gains

## Overall

see fft\_vs\_balsa.pdf. Images from a (5 x 2) cross val.

- code and data: https://github.com/timm/misc/tree/master/26/py/fft
- the chart:
  https://github.com/timm/misc/blob/master/26/py/fft/fft_vs_balsa.pdf
- the illustrator (fft.py):
  https://github.com/timm/misc/blob/master/26/py/fft/fft.py
- the rig that makes the chart (fft_vs_balsa.py,
  `make fft_vs_balsa.pdf`):
  https://github.com/timm/misc/blob/master/26/py/fft/fft_vs_balsa.py

- solid lines = mean
- dashed      = standard error (sd/sqrt(n))
- histogram   = runtimes (top right)
- in all plots, lower y values are better (less regression prediction
  error; optimization gets closer to reference optimal)

## Plots

### Plot 1, LHS, is single goal regression

- uses all training data
- mae    = mean(abs(pred-actual))
- y-axis = mae / mae of always predicting the training mean, i.e. 1.0
  = no better than the black line (just predict the mean)

### Plots 2,3,4, RHS, are optimization

- plot2 = 2 goals
- plot3 = 3 goals
- plot4 = 4+ goals
- learn from 45 random examples from training data
- build model on training
- use model to guess sort order of the holdout test set.
  - take first five items in that sort
  - label them
  - select x = the one with the least d2h
  - return (d2h(x) - least(d2h)) / (mean(d2h) - least(d2h)), i.e.
    regret standardised by improvement range: 0 = the best row there
    is, 1 = an average row (least and mean are over the sampled rows)

### Algorithms

- red    = balsa(30). a lightweight ensemble method i have been working
           on. extensively optimized. its models are 30 trees.
- yellow = balsa(1). single tree (no ensemble).
- blue   = fft. i.e. build a binary tree, then generate ffts by
           collapsing any subtree to a leaf. pre-discretizes all
           numerics prior to tree building.
- green  = fft without pre-discretization.
- black  = straw man (just predict mean).

## Results

Overall, red balsa(30) is statistically the best (gray boxes show number
of times ranked #1 in these different treatments).

1.  while best on performance, red incurs an explanation tax; i.e. it
    requires viewing 30 trees while the other methods just want you to
    look at 1
2.  while balsa (yellow, red) is clearly better in regression, in
    optimization, the results are much closer.

### Runtime

balsa runs in LuaJIT; the FFTs are plain Python, run in PyPy. CPU
seconds to bin, fit and predict, summed over every run (all 10 runs,
all sets), one core:

                 balsa(30)  balsa(1)  fft    fft, no bins
    regression   7.9        1.5       0.7    0.7
    optimization 3.0        1.3       0.5    0.5

the same fft, in other runtimes (identical predictions in all three):

                 CPython    PyPy      LuaJIT (fft.lua, hatched bar)
    regression   1.2        0.7       0.7
    optimization 1.1        0.5       0.8

3.  blue is about 2x faster than yellow (2.0x regression, 2.6x
    optimization), and about 6x (optimization) to 11x (regression)
    faster than red. pre-discretization is a useful optimizer only in
    CPython: there blue is 1.4x to 1.7x faster than green. in PyPy the
    two run at the same speed.
4.  blue is a single, unoptimized, plain Python tree, yet in PyPy it
    runs faster than balsa(1) with all my "clever" optimization tricks
    (in LuaJIT). PyPy is the cheapest speed-up found: no code change,
    1.6x to 2x faster than CPython. a line-for-line LuaJIT port of blue
    is no faster than PyPy (a tie on regression; PyPy wins
    optimization).

## Results by task

### Regression

5.  blue and green are nearly indistinguishable. i.e. for regression
    ffts can be pre-discretized with minimal/no loss of performance.
6.  red is (a little) better than yellow. i.e. advantage of ensemble
    reasoning for regression not seen here. this is not a standout
    result since most of the research on "advantages of ensembles" comes
    from classification
7.  red better than blue/green. i.e. cutting off subtrees (as done in
    fft) not recommended for regression
8.  the regression loss comes from making the tree an FFT, not from
    dropping the ensemble: red to yellow costs 0.21 to 0.23 (see 6);
    yellow to blue costs 0.23 to 0.44 (see 7).

### Optimization

9.  blue and green are nearly indistinguishable. i.e. for optimization
    ffts can be pre-discretized with minimal/no loss of performance.
10. many treatments achieve similar results, especially for 2 and 3
    goal problems
11. red does best and after that, no method wins in the majority case
12. more goals is harder for everyone, and blue falls further behind:
    blue's gap to red is 0.05 at 2 goals and 0.07 at 4+; random goes
    from 0.49 to 0.64. (goal count is tangled with domain; 8 sets per
    group.)
13. everything beats the baselines by a wide margin: about 0.2 to 0.3
    better than random, in every goal group.
14. single runs are noisy: per-run sd is about 0.15 on optimization, so
    one 45-label run can land far from these means.

### Explanation

15. the red results are deprecated for explanation (too many models),
    which means that for regression, i'd go yellow (balsa(1))
16. but fft does well in optimization and its code base is very simple
    (unpolluted by optimization trivia). so for optimization and
    explanation, i'd go fft pre-discretized (add stability to the
    conclusion; see 14).

## Tried, did not help

Four variations on blue, all thrown away (code deleted, results kept).
The numbers in 17 are from the same 5 x 2 runs as the chart; 18 to 20
are from a rougher rig (128 moot sets, one split per seed).

17. equal-width bins (bin = (v - lo) / (hi - lo) * 16) instead of
    equal-frequency bins: worse for regression (0.51 vs 0.44), the same
    for optimization (within 0.01 in every goal group), no faster, no
    less code. so 5 and 9 hold for equal-frequency bins; the kind of
    bin matters for regression.
18. working out each bin on the fly, at every tree node, instead of
    once at load time: 1.5x slower. bin once, keep the answer.
19. random forest style trees (each cut tries a random sqrt of the
    columns; 16 such trees, fan each into ffts, keep the best fft): no
    better than one full tree, on regression or optimization, with 4,
    16 or 64 trees, or with each tree seeing 25% to 100% of the rows.
    forests win by averaging many trees; here we pick one (see 1).
20. number of bins: 8 and 16 tie; 4 is too few (regression 0.61 vs
    0.57); 32 is no better.

so blue as it stands (one full tree, 16 equal-frequency bins) is the
best fft found.
