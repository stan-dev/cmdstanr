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
#>         1 -65 -66 -66 -64
#>         2 -66 -66 -66 -65
#>         3 -67 -68 -64 -64
#>         4 -66 -65 -65 -64
#>         5 -68 -65 -64 -66
#> 
#> , , variable = alpha
#> 
#>          chain
#> iteration    1      2    3    4
#>         1 0.44 -0.043 0.21 0.33
#>         2 0.44  0.227 0.52 0.50
#>         3 0.48  0.111 0.30 0.48
#>         4 0.23  0.355 0.38 0.20
#>         5 0.56  0.424 0.26 0.24
#> 
#> , , variable = beta[1]
#> 
#>          chain
#> iteration     1     2     3     4
#>         1 -0.93 -0.60 -0.83 -0.61
#>         2 -0.26 -0.49 -0.47 -0.57
#>         3 -0.21 -1.30 -0.76 -0.63
#>         4 -0.95 -0.86 -0.33 -0.61
#>         5 -0.72 -0.45 -0.81 -0.32
#> 
#> , , variable = beta[2]
#> 
#>          chain
#> iteration      1     2     3     4
#>         1 -0.034 -0.25 -0.26 -0.30
#>         2 -0.603 -0.37  0.16 -0.34
#>         3 -0.587 -0.40 -0.20 -0.12
#>         4 -0.566 -0.39 -0.27 -0.21
#>         5  0.219 -0.15 -0.15 -0.37
#> 
#> # ... with 995 more iterations, and 101 more variables

# posterior's as_draws_*() methods will also work
posterior::as_draws_rvars(fit)
#> # A draws_rvars: 1000 iterations, 4 chains, and 4 variables
#> $lp__: rvar<1000,4>[1] mean ± sd:
#> [1] -66 ± 1.4 
#> 
#> $alpha: rvar<1000,4>[1] mean ± sd:
#> [1] 0.38 ± 0.22 
#> 
#> $beta: rvar<1000,4>[3] mean ± sd:
#> [1] -0.67 ± 0.24  -0.27 ± 0.22   0.68 ± 0.27 
#> 
#> $log_lik: rvar<1000,4>[100] mean ± sd:
#>   [1] -0.514 ± 0.099  -0.404 ± 0.146  -0.497 ± 0.217  -0.451 ± 0.151 
#>   [5] -1.182 ± 0.284  -0.590 ± 0.188  -0.641 ± 0.124  -0.276 ± 0.131 
#>   [9] -0.691 ± 0.164  -0.737 ± 0.232  -0.280 ± 0.124  -0.500 ± 0.238 
#>  [13] -0.656 ± 0.206  -0.359 ± 0.170  -0.279 ± 0.106  -0.274 ± 0.086 
#>  [17] -1.596 ± 0.285  -0.477 ± 0.106  -0.231 ± 0.074  -0.112 ± 0.074 
#>  [21] -0.211 ± 0.087  -0.567 ± 0.145  -0.327 ± 0.136  -0.135 ± 0.064 
#>  [25] -0.456 ± 0.120  -1.525 ± 0.336  -0.306 ± 0.120  -0.444 ± 0.083 
#>  [29] -0.724 ± 0.228  -0.691 ± 0.188  -0.486 ± 0.159  -0.424 ± 0.108 
#>  [33] -0.410 ± 0.125  -0.062 ± 0.048  -0.585 ± 0.184  -0.322 ± 0.128 
#>  [37] -0.698 ± 0.226  -0.312 ± 0.147  -0.178 ± 0.105  -0.678 ± 0.127 
#>  [41] -1.132 ± 0.250  -0.928 ± 0.195  -0.405 ± 0.258  -1.178 ± 0.187 
#>  [45] -0.357 ± 0.116  -0.584 ± 0.128  -0.306 ± 0.127  -0.322 ± 0.081 
#>  [49] -0.318 ± 0.079  -1.295 ± 0.326  -0.286 ± 0.091  -0.837 ± 0.143 
#>  [53] -0.401 ± 0.128  -0.368 ± 0.139  -0.387 ± 0.133  -0.316 ± 0.185 
#>  [57] -0.655 ± 0.118  -0.950 ± 0.351  -1.356 ± 0.337  -0.981 ± 0.159 
#>  [61] -0.539 ± 0.098  -0.880 ± 0.310  -0.116 ± 0.072  -0.905 ± 0.243 
#>  [65] -2.014 ± 0.592  -0.508 ± 0.136  -0.275 ± 0.080  -1.063 ± 0.230 
#>  [69] -0.434 ± 0.084  -0.634 ± 0.231  -0.609 ± 0.207  -0.462 ± 0.168 
#>  [73] -1.481 ± 0.360  -0.950 ± 0.197  -1.147 ± 0.384  -0.371 ± 0.137 
#>  [77] -0.879 ± 0.138  -0.484 ± 0.170  -0.762 ± 0.190  -0.545 ± 0.194 
#>  [81] -0.163 ± 0.097  -0.224 ± 0.135  -0.342 ± 0.080  -0.275 ± 0.090 
#>  [85] -0.129 ± 0.071  -1.122 ± 0.316  -0.826 ± 0.127  -0.776 ± 0.239 
#>  [89] -1.274 ± 0.315  -0.260 ± 0.133  -0.387 ± 0.128  -1.498 ± 0.347 
#>  [93] -0.741 ± 0.218  -0.317 ± 0.086  -0.387 ± 0.110  -1.576 ± 0.283 
#>  [97] -0.429 ± 0.099  -1.052 ± 0.369  -0.696 ± 0.139  -0.389 ± 0.095 
#> 
posterior::as_draws_list(fit)
#> # A draws_list: 1000 iterations, 4 chains, and 105 variables
#> 
#> [chain = 1]
#> $lp__
#>  [1] -65 -66 -67 -66 -68 -67 -65 -66 -67 -68
#> 
#> $alpha
#>  [1]  0.439  0.442  0.481  0.234  0.564  0.417  0.555  0.337 -0.105 -0.094
#> 
#> $`beta[1]`
#>  [1] -0.93 -0.26 -0.21 -0.95 -0.72 -0.51 -0.85 -0.54 -0.69 -0.85
#> 
#> $`beta[2]`
#>  [1] -0.034 -0.603 -0.587 -0.566  0.219  0.080 -0.195 -0.533 -0.197 -0.529
#> 
#> 
#> [chain = 2]
#> $lp__
#>  [1] -66 -66 -68 -65 -65 -65 -65 -66 -68 -67
#> 
#> $alpha
#>  [1] -0.043  0.227  0.111  0.355  0.424  0.339  0.088  0.097  0.151  0.799
#> 
#> $`beta[1]`
#>  [1] -0.60 -0.49 -1.30 -0.86 -0.45 -0.86 -0.67 -0.97 -0.24 -0.76
#> 
#> $`beta[2]`
#>  [1] -0.25 -0.37 -0.40 -0.39 -0.15 -0.45 -0.29 -0.44 -0.54 -0.14
#> 
#> # ... with 990 more iterations, and 2 more chains, and 101 more variables
# }
```
