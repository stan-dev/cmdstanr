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

The data file is not part of the saved object. When the data was passed
as a list, the file is in the session's temporary directory, so a fit
that will use the compiled model methods in a later session needs either
`$save_data_file()` first or the data passed to `$init_model_methods()`
after reloading.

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
#>    variable      mean  median     sd    mad       q5      q95  rhat ess_bulk
#>    <chr>        <dbl>   <dbl>  <dbl>  <dbl>    <dbl>    <dbl> <dbl>    <dbl>
#>  1 lp__       -66.0   -65.7   1.41   1.24   -68.6    -64.3    1.00     2139.
#>  2 alpha        0.377   0.375 0.213  0.208    0.0284   0.731  1.00     4392.
#>  3 beta[1]     -0.666  -0.662 0.256  0.255   -1.10    -0.252  1.00     4363.
#>  4 beta[2]     -0.273  -0.272 0.225  0.224   -0.640    0.0899 1.000    3909.
#>  5 beta[3]      0.673   0.671 0.264  0.261    0.250    1.12   1.000    3907.
#>  6 log_lik[1]  -0.516  -0.511 0.0973 0.0968  -0.685   -0.366  1.00     4363.
#>  7 log_lik[2]  -0.405  -0.385 0.147  0.140   -0.684   -0.202  1.000    4617.
#>  8 log_lik[3]  -0.499  -0.465 0.219  0.206   -0.900   -0.210  1.000    3965.
#>  9 log_lik[4]  -0.451  -0.433 0.150  0.150   -0.717   -0.238  1.00     4293.
#> 10 log_lik[5]  -1.18   -1.15  0.279  0.273   -1.67    -0.763  1.00     4064.
#> # ℹ 95 more rows
#> # ℹ 1 more variable: ess_tail <dbl>

# using format = "qs2"
temp_qs2_file <- tempfile(fileext = ".qs2")
fit$save_object(file = temp_qs2_file, format = "qs2")
rm(fit)

fit <- qs2::qs_read(temp_qs2_file)
fit$summary()
#> # A tibble: 105 × 10
#>    variable      mean  median     sd    mad       q5      q95  rhat ess_bulk
#>    <chr>        <dbl>   <dbl>  <dbl>  <dbl>    <dbl>    <dbl> <dbl>    <dbl>
#>  1 lp__       -66.0   -65.7   1.41   1.24   -68.6    -64.3    1.00     2139.
#>  2 alpha        0.377   0.375 0.213  0.208    0.0284   0.731  1.00     4392.
#>  3 beta[1]     -0.666  -0.662 0.256  0.255   -1.10    -0.252  1.00     4363.
#>  4 beta[2]     -0.273  -0.272 0.225  0.224   -0.640    0.0899 1.000    3909.
#>  5 beta[3]      0.673   0.671 0.264  0.261    0.250    1.12   1.000    3907.
#>  6 log_lik[1]  -0.516  -0.511 0.0973 0.0968  -0.685   -0.366  1.00     4363.
#>  7 log_lik[2]  -0.405  -0.385 0.147  0.140   -0.684   -0.202  1.000    4617.
#>  8 log_lik[3]  -0.499  -0.465 0.219  0.206   -0.900   -0.210  1.000    3965.
#>  9 log_lik[4]  -0.451  -0.433 0.150  0.150   -0.717   -0.238  1.00     4293.
#> 10 log_lik[5]  -1.18   -1.15  0.279  0.273   -1.67    -0.763  1.00     4064.
#> # ℹ 95 more rows
#> # ℹ 1 more variable: ess_tail <dbl>
# }
```
