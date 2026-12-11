# Development log

Decisions that a reader of the code cannot recover from the code alone.

## 2026-12-10: 0.2 lean rewrite

- **Why a rewrite, not a refactor.** The October 2026 audit found that the
  0.1 numerical core is one `stats::ccf()` call and the rest reshapes,
  summarises and plots for a hard-wired two-factor design, with five
  result-changing errors. 0.1.1 fixed those errors in place; 0.2 keeps the
  ideas (per-unit CCF, lag-range asymmetry, strength × asymmetry plane, a
  shuffled-unit null) with a specified, tested core and no dependencies.
- **Lag sign.** `y ~ x`, r(k) = cor(y(t + k), x(t)), k > 0 means x leads y.
  Formula notation makes the direction explicit and readable.
- **Default estimator is Pearson on complete pairs**, not `stats::ccf()`:
  `ccf()` uses each series' overall mean and variance and divides by the full
  length, so r shrinks towards 0 at large lags (by about (n - |k|) / n), and
  with missing frames its numerator and denominator use different time points.
  `method = "ccf"` reproduces 0.1.x exactly for continuity.
- **Time grid** is ported from 0.1.1 with its three rounds of review fixes
  (one step per dataset, each unit on its own grid, warnings for every
  rounding decision).
- **Null is length-matched** (review round 1 of the first 0.2 build): with
  donors of any length, a short recipient paired with a truncated or padded
  donor has a null of a different sample size from the observed pair, so the
  null spread of peak |r| is wrong. Donors now have grids at least as long as
  the recipient, and only their first n points are used.
- **min_obs** (review round 1): very short tracks give peak |r| near 1 by
  chance and dominate means; (unit, pair) with fewer than 10 complete time
  points are dropped with a warning.
- **at_boundary** checks both ends (|peak_lag| == lag_max).
- **Trend warning** (review D5): shared monotone trends make every lag
  correlated; warn when they are common and `transform = "none"`.
- The first 0.2 build was lost with its workspace before delivery; this build
  re-implements it from the spec, AGENTS.md, README and the round-1 review
  findings, with those fixes made from the start.

## 2026-12-10: review round 1 (Fable) of the rebuild

- **The null is now a within-stratum permutation, identity allowed.** The
  first design (each unit draws a donor independently, never itself) gave
  anti-conservative p-values: type I error 0.17 to 0.23 at alpha 0.05 with
  strata of 3 or 4, and 1.00 with strata of 2 (one possible donor, so the
  null had no variance). Replicates of "all cross pairs" vary less than the
  observed statistic, which is not one of them. A uniform permutation that
  can include the identity makes the observed pairing exchangeable with the
  replicates. This replaces invariant 9's "no unit is paired with itself";
  `self` marks the pairings that kept their own x.
- **Pairs are aligned on real time, not grid index.** With offset start
  times, index alignment destroyed shared stimuli and drift in the null and
  credited them to within-cell coupling (p at its minimum in 20 of 20
  simulations with a shared driver and no coupling). Length matching is
  replaced by the overlap window, with warnings when overlaps are short.
- **Peaks need min_obs pairs.** On 20-frame white noise, 20% of peaks were
  at the boundary lag (9.5% expected) and mean |peak_r| was 0.58. Pearson r
  needs `min_obs` pairs at a lag, peaks are taken only where n >= min_obs,
  `peak_n` is reported, and the default lag_max is capped at n_med / 4.
- `ccf_compare()` checks method, transform, min_obs and step as well as
  lag_max, and uses only units present in every replicate.
- `central_mean` uses floor(L / 4 + 0.5): R's round() is half-to-even.

## 2026-12-10: review round 2 (Fable)

Round-1 fixes held (type I error 0.02-0.06 at alpha 0.05 across seven
designs; power 0.98 for r0 at coupling 0.3). Remaining issues fixed:

- The time-range warning used the median overlap, so 2 of 10 offset units
  gave 0.32 rejection silently. It now fires when more than 5% of permuted
  pairs are short.
- One unusable unit (e.g. x mostly missing) removed whole pairs from
  `ccf_compare()`, and the compared unit set depended on `n_rep` and `seed`.
  Eligible units are now fixed per (stratum, pair) before drawing; residual
  failures from missing values are NA rows, not dropped rows.
- Irregular units were aligned by observation index; they are now left out
  of the null with a warning. Sub-step start offsets warn.
- Two-sided p is centred on all n_rep + 1 values (0.062 vs 0.050 at
  n_rep = 19 in a pure Monte Carlo check).
- `at_boundary` is relative to the outermost eligible lag.
- Residual boundary excess on 20-frame white noise at the default lag_max
  (23% of peaks at the boundary vs 18% expected) is inherent to having fewer
  pairs at outer lags; `peak_n` and `at_boundary` let users see it.

## 2026-12-11: pre-whitening

Profiles of 1,095 NRFA catchments rose before lag 0 (r = 0.13 at lag -1 in
flashy catchments). That is rain persistence: today's rain predicts
yesterday's rain, which drove yesterday's flow. Filtering both series with an
AR model of rain removed it (all clusters between -0.07 and 0 at negative
lags) and left the peaks at 0 to +1 day. Added `prewhiten` to
`ccf_profiles()` and `ccf_null()` (default FALSE, so existing results are
unchanged). Tests: FALSE is identical to the default; order 1 equals a
hand-built Yule-Walker AR(1) filter; on AR(0.8) x leading y by 3 the spread at
lag 1 (raw r > 0.5) drops below 0.1 and every peak is at lag 3; settings
mismatches are refused by `ccf_compare()`.
