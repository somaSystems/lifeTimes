# Changelog

## reverb (development version)

- Renamed from lifeTimes: the package is for any pair of time series,
  not only biological ones. Function names are unchanged. A pkgdown
  website with worked examples is at
  <https://somasystems.github.io/lifeTimes/>.
- [`ccf_test()`](https://somasystems.github.io/lifeTimes/reference/ccf_test.md):
  tests a difference in a feature between two groups, paired (`pair_by`)
  or between independent units (`unit`), with a permutation test that
  can shuffle within blocks (`block`), on Fisher z by default. It warns
  when `peak_r` looks like noise (peaks scattered across lags).
- `remove_shared` in
  [`ccf_profiles()`](https://somasystems.github.io/lifeTimes/reference/ccf_profiles.md)
  and
  [`ccf_null()`](https://somasystems.github.io/lifeTimes/reference/ccf_null.md):
  removes the component shared by units of a stratum (e.g. cells in a
  well) before correlating, by regressing each unit on the leave-one-out
  stratum mean. Features report how big the shared part was
  (`shared_r0`, `shared_r2_x`, `shared_r2_y`, `shared_beta_x`,
  `shared_beta_y`).
