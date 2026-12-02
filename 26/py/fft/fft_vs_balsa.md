# Zhi, notes from yesterday

i rushed you through things yesterday so i coded some stuff. for you,
the immediate thing is

- i have a tiny code base illustrating pre-discretization before
  ensemble generation (see findings 5,9 below)
- in that code base, no loss seen when pre-discretized. and there were
  runtime gains and explanation gains

## Overall

see fft\_vs\_balsa.pdf. Images from a (5 x 2) cross val on 62 moot
data sets: 19 for regression; 20, 12 and 11 for optimization with 2, 3
and 4+ goals. (that is every moot set with a numeric goal, at most 100
columns, and not FFM* or Health*. regression also needs at most 10,000
rows; optimization samples 1,024 rows so any size will do.)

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

- uses every row of each set: half to train, half to test (blue and
  green train on only 256 of those rows)
- mae    = mean(abs(pred-actual))
- y-axis = mae / mae of always predicting the training mean, i.e. 1.0
  = no better than the black line (just predict the mean)

### Plot 2, RHS, is optimization

- all 43 multi-goal sets in one plot; each set's goal count is in
  brackets after its name
- sets sorted by the mean of all five lines (easy on the left, hard
  on the right), which gives the smoothest lines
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

fft.py does two things, and every fft.py line is a mix of them:

- grow(d, cap, bins) = build one tree, at most d deep, from at most
  cap training rows, cutting numerics on bins pre-computed bins.
- squash = turn that tree into ffts (at each level, one side becomes
  a single leaf), keep the best one. an fft = grow + squash.

- red    = balsa(30). a lightweight ensemble method i have been working
           on. extensively optimized. its models are 30 trees.
- yellow = balsa(1). single tree (no ensemble).
- blue   = grow(d=5, cap=256, bins=16) + squash. the fft.
- green  = grow(d=5, cap=256, no bins) + squash. the fft without
           pre-discretization.
- light blue = grow(d=10, no cap, bins=16). no squash, so not an fft:
           a plain tree (regression plot only; "fulltree" in the
           code).
- black  = straw man (just predict mean).
- cap only bites in regression. in optimization everything trains on
  the same 45 labels. balsa has no cap and uses its own defaults.

## Results

Overall, red balsa(30) is statistically the best (gray boxes show number
of times ranked #1 in these different treatments).

1.  while best on performance, red incurs an explanation tax; i.e. it
    requires viewing 30 trees while the other methods just want you to
    look at 1
2.  while balsa (yellow, red) is clearly better in regression, in
    optimization, the results are much closer.

### Runtime

balsa runs in LuaJIT; fft.py is plain Python, run in PyPy. CPU seconds
to bin, fit and predict, summed over every run (all 10 runs, all
sets), one core:

                 balsa(30)  balsa(1)  fft   fft, no bins  fulltree
    regression   14.2       2.4       0.5   0.4           2.3
    optimization 5.7        2.3       0.8   0.8

(read these as ratios: absolute seconds move by 2x with machine load.)

3.  optimization: blue is about 3x faster than yellow and 7x faster
    than red. regression: light blue (every row, depth 10) costs the
    same as yellow and is 5x faster than red; blue (256 rows, depth
    5) is 5x faster again. pre-discretization makes no speed
    difference on these small runs in PyPy (it did in CPython: 1.4x
    to 1.7x).
4.  blue, green and light blue are single, unoptimized, plain Python
    trees, yet in PyPy they run as fast as balsa(1) with all my
    "clever" optimization tricks (in LuaJIT). PyPy is the cheapest
    speed-up found: no code change, 1.6x to 2x faster than CPython.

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
    dropping the ensemble: red to yellow costs 0.20 to 0.22 (see 6);
    yellow to blue costs 0.22 to 0.45 (see 7). light blue shows it
    directly: fft.py's own tree, not squashed into an fft, scores
    0.20, the same as red, and is ranked #1 on 10 of 19 sets (red 7,
    yellow 6). more rows and more depth do not rescue the fft (not on
    the chart: on every row, 0.43 at depth 5, 0.42 at depth 10 and
    15). an fft of depth d has only d+1 leaves; fulltree has about
    230.

### Optimization

9.  blue and green are nearly indistinguishable. i.e. for optimization
    ffts can be pre-discretized with minimal/no loss of performance.
10. many treatments achieve similar results: mean gap is 0.28 for
    red, 0.33 yellow, 0.33 blue, 0.34 green (random: 0.54). on the
    easy third of the sets all four are indistinguishable.
11. red does best (ranked #1 on 32 of 43 sets) and after that, no
    method wins in the majority case (yellow 19, blue 15, green 16)
12. more goals is harder for everyone, and blue falls further behind:
    blue's gap to red is 0.03 at 2 goals, 0.06 at 3 and 0.09 at 4+;
    random goes from 0.50 to 0.64. a weak pattern: goal count is
    tangled with domain, the groups are small (20, 12, 11 sets), and
    in the plot sets of every goal count are spread along the whole
    x axis. so this is not broken out on the chart.
13. everything beats the baselines by a wide margin: about 0.2 better
    than random, in every goal group.
14. single runs are noisy: per-run sd is about 0.15 on optimization, so
    one 45-label run can land far from these means.

### Explanation

15. the red results are deprecated for explanation (too many models),
    which means that for regression, i'd go one tree: yellow
    (balsa(1)) or light blue (fulltree), which is as accurate as red
    here and comes from a 300 line code base (see 8). caveats: depth
    10 was picked after looking at these sets, and 230 leaves is not
    much of an explanation.
16. but fft does well in optimization and its code base is very simple
    (unpolluted by optimization trivia). so for optimization and
    explanation, i'd go fft pre-discretized (add stability to the
    conclusion; see 14).

## Tried, did not help

Four variations on blue, all thrown away (code deleted, results kept).
The numbers in 17 are from the chart's 5 x 2 rig, when regression
still trained on at most 512 rows; 18 to 20 are from a rougher rig (128
moot sets, one split per seed).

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
