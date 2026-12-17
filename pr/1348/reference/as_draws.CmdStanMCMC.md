# Create a `draws` object from a CmdStanR fitted model object

Create a `draws` object supported by the posterior package. These
methods are just wrappers around CmdStanR's
[`$draws()`](https://mc-stan.org/cmdstanr/pr/1348/reference/fit-method-draws.md)
method provided for convenience.

## Usage

``` r
# S3 method for class 'CmdStanMCMC'
as_draws(x, ...)

# S3 method for class 'CmdStanMLE'
as_draws(x, ...)

# S3 method for class 'CmdStanLaplace'
as_draws(x, ...)

# S3 method for class 'CmdStanVB'
as_draws(x, ...)

# S3 method for class 'CmdStanGQ'
as_draws(x, ...)

# S3 method for class 'CmdStanPathfinder'
as_draws(x, ...)
```

## Arguments

- x:

  A CmdStanR fitted model object.

- ...:

  Optional arguments passed to the
  [`$draws()`](https://mc-stan.org/cmdstanr/pr/1348/reference/fit-method-draws.md)
  method (e.g., `variables`, `inc_warmup`, etc.).

## Value

A `posterior::draws_*` object. The default format depends on the fitted
model class and can be changed using arguments passed through `...`.

## Details

To subset iterations, chains, or draws, use the
[`posterior::subset_draws()`](https://mc-stan.org/posterior/reference/subset_draws.html)
method after creating the `draws` object.

## See also

[`$draws()`](https://mc-stan.org/cmdstanr/pr/1348/reference/fit-method-draws.md)
and
[`posterior::as_draws()`](https://mc-stan.org/posterior/reference/draws.html)

## Examples

``` r
# \dontrun{
fit <- cmdstanr_example()
as_draws(fit)
#> # A draws_array: 1000 iterations, 4 chains, and 105 variables
#> , , variable = lp__
#> 
#>          chain
#> iteration   1   2   3   4
#>         1 -65 -66 -64 -65
#>         2 -65 -65 -64 -66
#>         3 -65 -67 -64 -65
#>         4 -67 -65 -64 -67
#>         5 -67 -64 -65 -65
#> 
#> , , variable = alpha
#> 
#>          chain
#> iteration      1    2    3    4
#>         1  0.539 0.69 0.36 0.54
#>         2  0.138 0.15 0.37 0.63
#>         3  0.595 0.74 0.38 0.74
#>         4 -0.049 0.36 0.38 0.62
#>         5  0.892 0.32 0.29 0.48
#> 
#> , , variable = beta[1]
#> 
#>          chain
#> iteration     1     2     3     4
#>         1 -0.73 -0.66 -0.77 -0.48
#>         2 -0.57 -0.52 -0.49 -0.95
#>         3 -0.78 -0.68 -0.53 -0.76
#>         4 -0.49 -0.72 -0.53 -0.93
#>         5 -0.76 -0.53 -0.40 -0.82
#> 
#> , , variable = beta[2]
#> 
#>          chain
#> iteration      1      2     3      4
#>         1 -0.171 -0.054 -0.30 -0.019
#>         2 -0.266 -0.360 -0.23 -0.167
#>         3 -0.231 -0.456 -0.20 -0.327
#>         4 -0.031 -0.419 -0.20 -0.349
#>         5 -0.067 -0.178 -0.38 -0.270
#> 
#> # ... with 995 more iterations, and 101 more variables

# posterior's as_draws_*() methods will also work
posterior::as_draws_rvars(fit)
#> # A draws_rvars: 1000 iterations, 4 chains, and 4 variables
#> $lp__: rvar<1000,4>[1] mean ± sd:
#> [1] -66 ± 1.4 
#> 
#> $alpha: rvar<1000,4>[1] mean ± sd:
#> [1] 0.38 ± 0.21 
#> 
#> $beta: rvar<1000,4>[3] mean ± sd:
#> [1] -0.67 ± 0.24  -0.27 ± 0.23   0.68 ± 0.28 
#> 
#> $log_lik: rvar<1000,4>[100] mean ± sd:
#>   [1] -0.516 ± 0.098  -0.401 ± 0.149  -0.498 ± 0.219  -0.449 ± 0.151 
#>   [5] -1.183 ± 0.284  -0.590 ± 0.188  -0.639 ± 0.120  -0.278 ± 0.133 
#>   [9] -0.693 ± 0.162  -0.739 ± 0.235  -0.280 ± 0.127  -0.497 ± 0.245 
#>  [13] -0.655 ± 0.202  -0.360 ± 0.171  -0.279 ± 0.108  -0.276 ± 0.087 
#>  [17] -1.592 ± 0.287  -0.480 ± 0.106  -0.232 ± 0.075  -0.112 ± 0.077 
#>  [21] -0.212 ± 0.089  -0.569 ± 0.145  -0.330 ± 0.138  -0.136 ± 0.066 
#>  [25] -0.454 ± 0.118  -1.519 ± 0.338  -0.307 ± 0.123  -0.445 ± 0.083 
#>  [29] -0.724 ± 0.225  -0.695 ± 0.189  -0.487 ± 0.160  -0.424 ± 0.108 
#>  [33] -0.408 ± 0.124  -0.063 ± 0.050  -0.584 ± 0.180  -0.325 ± 0.131 
#>  [37] -0.698 ± 0.226  -0.311 ± 0.146  -0.178 ± 0.108  -0.681 ± 0.125 
#>  [41] -1.130 ± 0.253  -0.931 ± 0.194  -0.412 ± 0.264  -1.175 ± 0.183 
#>  [45] -0.358 ± 0.116  -0.581 ± 0.128  -0.304 ± 0.129  -0.324 ± 0.082 
#>  [49] -0.319 ± 0.080  -1.288 ± 0.329  -0.288 ± 0.093  -0.834 ± 0.142 
#>  [53] -0.402 ± 0.130  -0.370 ± 0.140  -0.384 ± 0.135  -0.321 ± 0.192 
#>  [57] -0.657 ± 0.116  -0.949 ± 0.349  -1.362 ± 0.338  -0.978 ± 0.157 
#>  [61] -0.541 ± 0.098  -0.875 ± 0.315  -0.117 ± 0.073  -0.900 ± 0.248 
#>  [65] -2.018 ± 0.608  -0.508 ± 0.136  -0.277 ± 0.081  -1.060 ± 0.235 
#>  [69] -0.436 ± 0.083  -0.640 ± 0.237  -0.608 ± 0.203  -0.460 ± 0.165 
#>  [73] -1.486 ± 0.362  -0.948 ± 0.193  -1.140 ± 0.387  -0.372 ± 0.138 
#>  [77] -0.877 ± 0.135  -0.489 ± 0.173  -0.763 ± 0.190  -0.541 ± 0.200 
#>  [81] -0.162 ± 0.097  -0.223 ± 0.139  -0.343 ± 0.081  -0.275 ± 0.092 
#>  [85] -0.129 ± 0.074  -1.130 ± 0.323  -0.823 ± 0.126  -0.775 ± 0.236 
#>  [89] -1.281 ± 0.320  -0.260 ± 0.132  -0.384 ± 0.125  -1.499 ± 0.348 
#>  [93] -0.738 ± 0.216  -0.317 ± 0.087  -0.388 ± 0.111  -1.573 ± 0.281 
#>  [97] -0.431 ± 0.100  -1.051 ± 0.366  -0.692 ± 0.138  -0.391 ± 0.096 
#> 
posterior::as_draws_list(fit)
#> # A draws_list: 1000 iterations, 4 chains, and 105 variables
#> 
#> [chain = 1]
#> $lp__
#>  [1] -65 -65 -65 -67 -67 -65 -64 -65 -65 -68
#> 
#> $alpha
#>  [1]  0.539  0.138  0.595 -0.049  0.892  0.030  0.334  0.336  0.660 -0.070
#> 
#> $`beta[1]`
#>  [1] -0.73 -0.57 -0.78 -0.49 -0.76 -0.65 -0.56 -0.92 -0.58 -0.93
#> 
#> $`beta[2]`
#>  [1] -0.171 -0.266 -0.231 -0.031 -0.067 -0.255 -0.211 -0.252 -0.256 -0.314
#> 
#> 
#> [chain = 2]
#> $lp__
#>  [1] -66 -65 -67 -65 -64 -65 -65 -68 -67 -69
#> 
#> $alpha
#>  [1]  0.690  0.146  0.740  0.364  0.325  0.625  0.163 -0.033  0.232  0.427
#> 
#> $`beta[1]`
#>  [1] -0.66 -0.52 -0.68 -0.72 -0.53 -0.91 -0.54 -0.82 -0.79 -0.69
#> 
#> $`beta[2]`
#>  [1] -0.054 -0.360 -0.456 -0.419 -0.178 -0.140 -0.217 -0.144 -0.351 -0.166
#> 
#> # ... with 990 more iterations, and 2 more chains, and 101 more variables
# }
```
