# Save fitted model object to a file

This method calls
[`$materialize()`](https://mc-stan.org/cmdstanr/pr/1348/reference/fit-method-materialize.md)
internally to ensure that all posterior draws and diagnostics are saved
when saving a fitted model object. Because the contents of the CmdStan
output CSV files are only read into R lazily (i.e., as needed), the
`$save_object()` method is the safest way to guarantee that everything
has been read in before saving.

By default objects are saved using
[`base::saveRDS()`](https://rdrr.io/r/base/readRDS.html). If you have a
big object to save, we recommend setting `format = "qs2"`, which is
faster and more memory efficient. Internally this will use
[`qs2::qs_save()`](https://rdrr.io/pkg/qs2/man/qs_save.html) to save the
object and you can read it back into R later with
[`qs2::qs_read()`](https://rdrr.io/pkg/qs2/man/qs_read.html).

## Usage

``` r
save_object(file, format = c("rds", "qs2"), ...)
```

## Arguments

- file:

  (string) Path where the file should be saved.

- format:

  (string) Serialization format for the object. The default is `"rds"`.
  The `"qs2"` format uses
  [`qs2::qs_save()`](https://rdrr.io/pkg/qs2/man/qs_save.html) and
  requires the qs2 package.

- ...:

  Other arguments to pass to
  [`base::saveRDS()`](https://rdrr.io/r/base/readRDS.html) (for
  `format = "rds"`) or
  [`qs2::qs_save()`](https://rdrr.io/pkg/qs2/man/qs_save.html) (for
  `format = "qs2"`).

## Value

The fitted model object, invisibly.

## See also

[`materialize`](https://mc-stan.org/cmdstanr/pr/1348/reference/fit-method-materialize.md)

## Examples

``` r
# \dontrun{
fit <- cmdstanr_example("logistic")

# using default format = "rds"
temp_rds_file <- tempfile(fileext = ".rds")
fit$save_object(file = temp_rds_file)
rm(fit)

fit <- readRDS(temp_rds_file)
fit$summary()
#> # A tibble: 105 × 10
#>    variable      mean  median     sd    mad       q5     q95  rhat ess_bulk
#>    <chr>        <dbl>   <dbl>  <dbl>  <dbl>    <dbl>   <dbl> <dbl>    <dbl>
#>  1 lp__       -66.0   -65.6   1.45   1.24   -68.8    -64.3   1.00     2068.
#>  2 alpha        0.382   0.387 0.213  0.210    0.0248   0.721 1.00     4501.
#>  3 beta[1]     -0.669  -0.664 0.255  0.257   -1.10    -0.263 1.00     4470.
#>  4 beta[2]     -0.268  -0.265 0.224  0.224   -0.638    0.102 1.00     4620.
#>  5 beta[3]      0.671   0.664 0.269  0.265    0.234    1.13  1.00     3776.
#>  6 log_lik[1]  -0.513  -0.507 0.0983 0.0971  -0.683   -0.364 1.00     4269.
#>  7 log_lik[2]  -0.405  -0.389 0.145  0.137   -0.666   -0.197 1.000    4405.
#>  8 log_lik[3]  -0.493  -0.458 0.220  0.201   -0.909   -0.205 1.00     4611.
#>  9 log_lik[4]  -0.455  -0.436 0.152  0.147   -0.728   -0.239 1.000    3852.
#> 10 log_lik[5]  -1.18   -1.17  0.283  0.283   -1.66    -0.742 1.00     4793.
#> # ℹ 95 more rows
#> # ℹ 1 more variable: ess_tail <dbl>

# using format = "qs2"
temp_qs2_file <- tempfile(fileext = ".qs2")
fit$save_object(file = temp_qs2_file, format = "qs2")
rm(fit)

fit <- qs2::qs_read(temp_qs2_file)
fit$summary()
#> # A tibble: 105 × 10
#>    variable      mean  median     sd    mad       q5     q95  rhat ess_bulk
#>    <chr>        <dbl>   <dbl>  <dbl>  <dbl>    <dbl>   <dbl> <dbl>    <dbl>
#>  1 lp__       -66.0   -65.6   1.45   1.24   -68.8    -64.3   1.00     2068.
#>  2 alpha        0.382   0.387 0.213  0.210    0.0248   0.721 1.00     4501.
#>  3 beta[1]     -0.669  -0.664 0.255  0.257   -1.10    -0.263 1.00     4470.
#>  4 beta[2]     -0.268  -0.265 0.224  0.224   -0.638    0.102 1.00     4620.
#>  5 beta[3]      0.671   0.664 0.269  0.265    0.234    1.13  1.00     3776.
#>  6 log_lik[1]  -0.513  -0.507 0.0983 0.0971  -0.683   -0.364 1.00     4269.
#>  7 log_lik[2]  -0.405  -0.389 0.145  0.137   -0.666   -0.197 1.000    4405.
#>  8 log_lik[3]  -0.493  -0.458 0.220  0.201   -0.909   -0.205 1.00     4611.
#>  9 log_lik[4]  -0.455  -0.436 0.152  0.147   -0.728   -0.239 1.000    3852.
#> 10 log_lik[5]  -1.18   -1.17  0.283  0.283   -1.66    -0.742 1.00     4793.
#> # ℹ 95 more rows
#> # ℹ 1 more variable: ess_tail <dbl>
# }
```
