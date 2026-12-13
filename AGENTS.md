# Instructions for coding agents

reverbr computes cross-correlation profiles and features for paired
biological time series. Read `docs/SPEC.md` before changing anything
under `R/`. The statistical meaning of every output is part of the API.

## Scientific invariants (each has a test; never weaken one silently)

1.  **Lag sign.** For `y ~ x`, r(k) = cor(y(t + k), x(t)). k \> 0 means
    x leads y.
2.  **Swap symmetry.** r for `x ~ y` at lag k equals r for `y ~ x` at
    lag −k, exactly.
3.  **Row order.** Outputs do not depend on the order of input rows.
4.  **Unit identity.** A unit is the combination of the `unit` columns.
    Groups are constant within a unit. A (unit, time) combination that
    occurs twice is an error.
5.  **One time step per dataset.** Each unit is placed on its own grid
    from its own first time point. Units are never aligned on each
    other’s time points. Every rounding or off-step decision gives a
    warning.
6.  **No pooling.** Profiles and features are per (unit, pair). Nothing
    averages across pairs or across units unless the user asks.
7.  **Estimators.** `method = "ccf"` equals
    `stats::ccf(na.action = na.pass)`. `method = "pearson"` equals
    [`stats::cor()`](https://rdrr.io/r/stats/cor.html) on the complete
    pairs at each lag.
8.  **Peak.** The largest \|r\|, with sign kept, and deterministic ties.
9.  **Null.** x is permuted among units within strata by uniform
    permutations (identity allowed), so the test is exact for
    exchangeable units. Pairs are aligned on real time. A seed
    reproduces results and restores the caller’s RNG state.

## Required verification for any change under `R/`

``` sh
Rscript -e 'devtools::test()'                         # all tests pass
Rscript -e 'devtools::check(document = TRUE)'         # 0 errors, 0 warnings, 0 notes
```

- **A numerical change** needs a new or updated spec test with an
  independently computed expected value. Write the test first. The
  expected value never comes from the code under test.
- **Changing a spec test’s expected value** needs a `docs/DEVLOG.md`
  entry saying why, and a `NEWS.md` entry.
- **Changes to `R/grid.R`, `R/estimate.R`, `R/features.R` or
  `R/null.R`** need an independent review, by a reviewer that did not
  write the change, before merge. Review checklist:
  - lag sign
  - grouping and pooling across units or pairs
  - leakage between units
  - boundary lags
  - NA handling
  - normalisation
  - changed aggregation
  - silent failure (a wrong number without a warning)

## Scope

- **Keep it lean.** Imports are `stats` and `utils` only. ggplot2 is a
  Suggests, used only by the two plot functions.
- **Before adding a dependency, an exported function or a feature,**
  write a spec section that names the biological question it serves.
