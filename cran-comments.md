## R CMD check results

0 errors | 0 warnings | 0 notes

## Test environments

* local: R version 4.6.2 (2026-10-29 ucrt) | Windows 10 x64 x86-64
* win-builder: R-devel, R-release
* CRAN checks: all platforms OK

## Changes

This is a major release. Main changes:

* `s()` has been added to compute the biased standard deviation.
* `assemble_test()` has been added to assemble tests via sampling from question banks. 
* `is_scalar()` has been added to evaluate whether x is a value of length 1.
* `is_scalar_vector()` has been added to evaluate whether an R object is a numeric scalar or vector without NAs.
* `is_num()` has been added to evaluate whether an R object is a numeric vector without NAs.
* `is_nam()` has been added to evaluate whether an R object is a numeric vector with NAs.
* `depress` datasets have been removed.
* `well` datasets have been refined.
* `Scale()` has been renamed as `scalek()` to reduce typing.
* `calc_PRE()` has been renamed as `calc_pre()` to reduce typing.
* `tablek()` is a wrapper of `base::table()` using argument `useNA = "ifany"`.
* `meank()` is a wrapper of `base::mean()` using argument `na.rm = TRUE`.
* `rmean()` is a wrapper of `base::rowMeans()` with `na.rm = TRUE`.
* `sdk()` is a wrapper of `stats::sd()` with `na.rm = TRUE`.

## Dependencies

No new dependencies were added.
