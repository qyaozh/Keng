
<!-- README.md is generated from README.Rmd. Please edit that file -->

# Keng <img src="man/figures/logo.png" align="right" height="139" alt="Keng" />

<!-- badges: start -->

[![GitHub
status](https://img.shields.io/github/r-package/v/qyaozh/Keng)](https://github.com/qyaozh/Keng)
[![CRAN status](https://www.r-pkg.org/badges/version/Keng)![CRAN
downloads](https://cranlogs.r-pkg.org/badges/grand-total/Keng)](https://CRAN.R-project.org/package=Keng)
<!-- badges: end -->

`Keng` is the Wade-Giles romanization of the Chinese character “庚”, and
is also the abbreviation of “Knock Errors off Nice Guesses.” Hope the
functions and data gathered in the `Keng` package help to ease your
life.

## Installation

You can install the development version of `Keng` from
[GitHub](https://github.com/) with:

``` r
# install pak if it is not installed
if (!requireNamespace("pak", quietly = TRUE)) {
  install.packages("pak")
}

# install the developing version of Keng from GitHub
pak::pak("qyaozh/Keng")
```

## Load

Before using the `Keng` package, load it using the `library()` function.

``` r
library(Keng)
```

## List of contents

Here is a list of the data and functions gathered in the `Keng` package.
Their usages are detailed in the documentation.

### Data

Four data sets (i.e., `well`, `well1`, `well2`, `well3`) from the W
(well-being) research.

### Distribution

`dtukey()` computes the density of the studentized range distribution.

### Variable transformation

`scalek()` could standardize the mean and standard deviation of `x`
(including transforming it to its z-score). To change the origin of `x`,
just change its mean.

`divide()` could divide a vector into three groups, using the criterion
of 1 SD, or proportions like 0.27.

`tablek()` is a wrapper of `base::table()` using argument
`useNA = "ifany"`. `table()` is frequently used to check variable
values. `base::table()` does not report `NA`s and does not give any
message either, which is dangerous.

`meank()` is a wrapper of `base::mean()` using argument `na.rm = TRUE`.
`mean()` is frequently used to calculate dimension or scale scores,
where some items often have `NA`s. Typically, the mean of the remaining
items is representative to the dimension score or the scale score.

`rmean()` is a wrapper of `base::rowMeans()` with `na.rm = TRUE`.

`sdk()` is a wrapper of `stats::sd()` with `na.rm = TRUE`.

`s()` computes the biased standard deviation.

### Argument checkers

- `is_scalar()` evaluates whether x is a value of length 1.
- `is_num()` evaluates whether an R object is a numeric vector without
  NAs.
- `is_nam()` evaluates whether an R object is a numeric vector with NAs.
- `is_scalar_vector()` evaluates whether an R object is a numeric scalar
  or vector without NAs.

### Pearson’s r

`cut_r()` gives you the cut-off values of Pearson’s r at the
significance levels of p = 0.1, 0.05, 0.01, and 0.001 with known sample
size n.

`test_r()` tests the significance and compute the post-hoc power of r
with known sample size n.

`powered_r()` conducts post-hoc power analysis with known sample size
n. 

`power_r()` conducts a priori power analysis and plan the sample size
for r.

### The linear model

`compare_lm()` compares `lm()`’s fitted outputs using PRE,
R<sup>2</sup>, f<sup>2</sup>, and post-hoc power.

`calc_pre()` calculates PRE from partial correlation, Cohen’s f, or
f_squared.

`powered_lm()` conducts post-hoc power analysis with known sample size
n.

`power_lm()` conducts a priori power analysis and plans the sample size
for one or a set of predictors in regression analysis.

### The `Keng_power` class

`power_r()` and `power_lm()` return the `Keng_power` class, which has
`print()` and `plot()` methods.

`print()` prints primary but not all contents of the `Keng_power` class.

`plot()` plots the power against sample size for the `Keng_power` class.

### pick\_\* tools

`pick_sl()` and `pick_dcb()` have been added to randomly pick numbers
for Chinese Super Lotto and Double Color Balls.

### Teaching tools

`assess_coa()` calculates course objective achievement based on
students’ grades per session, weights of each session, and weights of
course objectives within each session.

`assemble_test()` assembles tests via sampling from question banks.
