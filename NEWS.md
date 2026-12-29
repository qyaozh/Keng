# Keng 2027.0.0

* `s()` has been added to compute the biased standard deviation.
* `assemble_test()` has been added to assemble tests via sampling from question banks. 
* `is_scalar()` has been added to evaluate whether x is a value of length 1.
* `is_num()` has been added to evaluate whether an R object is a numeric vector without NAs.
* `is_nam()` has been added to evaluate whether an R object is a numeric vector with NAs.
* `is_scalar_vector()` has been added to evaluate whether an R object is a numeric scalar or vector without NAs.
* `depress` datasets have been removed.
* `well` datasets have been refined.
* `Scale()` has been renamed as `scalek()` to reduce typing.
* `calc_PRE()` has been renamed as `calc_pre()` to reduce typing.
* `tablek()` is a wrapper of `base::table()` using argument `useNA = "ifany"`.
* `meank()` is a wrapper of `base::mean()` using argument `na.rm = TRUE`.
* `rmean()` is a wrapper of `base::rowMeans()` with `na.rm = TRUE`.
* `sdk()` is a wrapper of `stats::sd()` with `na.rm = TRUE`.

# Keng 2026.12.1

* `divide()` has been rewritten. Users could determine whether the returned factor is ordered.
* `cut_r()` has been rewritten. Now n could be a vector.
* `dtukey()` has been added to compute the density of the studentized range distribution.

# Keng 2026.9.0

* New data has been added.

# Keng 2026.3.19

* `power_r`, `power_lm()`, `print.Keng_power()`, and `plot.Keng_power()` have been rewritten using `uniroot()`.

# Keng 2026.1.5

* `Scale()` has been rewritten.
* `divide()` has been added to divide a vector into three groups.

# Keng 2025.10.8

* The bug of `length(...)` has been fixed.
* `powered_r()` and `powered_lm()` are used to compute powers, and `power_r()` and `power_lm()` have been rewritten.

# Keng 2025.9.1

* The codes for pick_* tools have been refined.
* `assess_coa()` has been added to assess course objective achievement in Outcome-Based Education.

# Keng 2025.8.16

* `pick_sl()` and `pick_dcb()` have been added to randomly pick numbers for Chinese 
Super Lotto and Double Color Balls.

# Keng 2025.02.05

* Some spelling errors have been corrected.

# Keng 2024.12.15

* `power_r()` has been added to conduct post-hoc and a priori power analysis, and plan the sample size for Pearson's r.
* `power_lm()` has reorganized its output.
* `power_r()` and `power_lm()` return the `Keng_power` class, which has `print()` and `plot()` methods.

# Keng 2024.11.25

* `test_r()` has added Fisher's z.
* `compare_lm()` has added f_squared and post-hoc power.
* `calc_PRE()` has been added to calculate PRE from partial correlation, Cohen's f, or f_squared.
* `power_lm()` has been added to conduct post-hoc and a priori power analysis, and plan the sample size for one or a set of predictors in linear regression.

# Keng 2024.11.17

* Added a `NEWS.md` file to track changes to the package.
* Dataset `depress` is added.
* Format of `compare_lm()`'s output is reorganized.
* Versatile `Scale()` is added. 
