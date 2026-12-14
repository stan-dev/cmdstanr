# Extract posterior draws

Extract draws or point estimates from fitted model objects using formats
provided by the posterior package. Depending on the fitting method,
these are posterior draws from MCMC, approximate posterior draws from
variational inference, Laplace approximation, or Pathfinder, standalone
generated quantities, or a point estimate from optimization.

The variables include the parameters, transformed parameters, and
generated quantities from the Stan program as well as `lp__`, the target
log density evaluated by Stan, up to an additive constant. See
[`$lp()`](https://mc-stan.org/cmdstanr/pr/1348/reference/fit-method-lp.md)
for details.

## Usage

``` r
draws(
  variables = NULL,
  inc_warmup = FALSE,
  format = getOption("cmdstanr_draws_format")
)
```

## Arguments

- variables:

  (character vector) Optionally, the names of the variables (parameters,
  transformed parameters, and generated quantities) to read in.

  - If `NULL` (the default) then all variables are included.

  - If an empty string (`variables=""`) then none are included.

  - For non-scalar variables all elements or specific elements can be
    selected:

    - `variables = "theta"` selects all elements of `theta`;

    - `variables = c("theta[1]", "theta[3]")` selects only the 1st and
      3rd elements.

- inc_warmup:

  (logical) Should warmup draws be included? Defaults to `FALSE`.
  Ignored except when used with
  [CmdStanMCMC](https://mc-stan.org/cmdstanr/pr/1348/reference/CmdStanMCMC.md)
  objects.

- format:

  (string) The format of the returned draws or point estimates. Must be
  a valid format from the posterior package. The defaults are the
  following.

  - For sampling and generated quantities the default is
    [`"draws_array"`](https://mc-stan.org/posterior/reference/draws_array.html).
    This format keeps the chains separate. To combine the chains use any
    of the other formats (e.g. `"draws_matrix"`).

  - For point estimates from optimization and approximate draws from
    variational inference, Laplace approximation, and Pathfinder the
    default is
    [`"draws_matrix"`](https://mc-stan.org/posterior/reference/draws_matrix.html).

  To use a different format it can be specified as the full name of the
  format from the posterior package (e.g. `format = "draws_df"`) or
  omitting the `"draws_"` prefix (e.g. `format = "df"`).

  **Changing the default format**: To change the default format for an
  entire R session use `options(cmdstanr_draws_format = format)`, where
  `format` is the name (in quotes) of a valid format from the posterior
  package. For example `options(cmdstanr_draws_format = "draws_df")`
  will change the default to a data frame.

  **Note about efficiency**: For models with a large number of
  parameters (20k+) we recommend using the `"draws_list"` format, which
  is the most efficient and RAM friendly when combining draws from
  multiple chains. If speed or memory is not a constraint we recommend
  selecting the format that most suits the coding style of the post
  processing phase.

## Value

Depends on the value of `format`. The defaults are:

- For
  [MCMC](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-sample.md),
  a 3-D
  [`draws_array`](https://mc-stan.org/posterior/reference/draws_array.html)
  object (iteration x chain x variable).

- For standalone [generated
  quantities](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-generate-quantities.md),
  a 3-D
  [`draws_array`](https://mc-stan.org/posterior/reference/draws_array.html)
  object (iteration x chain x variable).

- For [variational
  inference](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-variational.md)
  and [Laplace
  approximation](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-laplace.md),
  a 2-D
  [`draws_matrix`](https://mc-stan.org/posterior/reference/draws_matrix.html)
  object (draw x variable). An additional variable `lp_approx__`
  containing the log density of the corresponding approximation is also
  included.

- For
  [Pathfinder](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-pathfinder.md),
  a 2-D
  [`draws_matrix`](https://mc-stan.org/posterior/reference/draws_matrix.html)
  object (draw x variable). Additional variables `lp_approx__` and
  `path__` are also included, with `path__` identifying the path
  associated with each draw.

- For
  [optimization](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-optimize.md),
  a 1-row
  [`draws_matrix`](https://mc-stan.org/posterior/reference/draws_matrix.html)
  with one column per variable. These are *not* actually draws, just
  point estimates stored in the `draws_matrix` format. See
  [`$mle()`](https://mc-stan.org/cmdstanr/pr/1348/reference/fit-method-mle.md)
  to extract them as a numeric vector.

## Examples

``` r
# \dontrun{
# logistic regression with intercept alpha and coefficients beta
fit <- cmdstanr_example("logistic", method = "sample")

# returned as 3-D array (see ?posterior::draws_array)
draws <- fit$draws()
dim(draws)
#> [1] 1000    4  105
str(draws)
#>  'draws_array' num [1:1000, 1:4, 1:105] -66.2 -66.8 -65.5 -65.1 -65.1 ...
#>  - attr(*, "dimnames")=List of 3
#>   ..$ iteration: chr [1:1000] "1" "2" "3" "4" ...
#>   ..$ chain    : chr [1:4] "1" "2" "3" "4"
#>   ..$ variable : chr [1:105] "lp__" "alpha" "beta[1]" "beta[2]" ...

# can easily convert to other formats (data frame, matrix, list)
# using the posterior package
head(posterior::as_draws_matrix(draws))
#> # A draws_matrix: 6 iterations, 1 chains, and 105 variables
#>     variable
#> draw lp__ alpha beta[1] beta[2] beta[3] log_lik[1] log_lik[2] log_lik[3]
#>    1  -66  0.27   -0.52    0.11    0.31      -0.51      -0.47      -0.32
#>    2  -67  0.49   -0.76   -0.73    1.07      -0.53      -0.32      -0.75
#>    3  -65  0.42   -0.75    0.12    0.57      -0.44      -0.35      -0.22
#>    4  -65  0.33   -0.53   -0.59    0.73      -0.59      -0.43      -0.83
#>    5  -65  0.48   -0.86   -0.14    0.40      -0.42      -0.48      -0.33
#>    6  -68  0.32   -0.30   -0.30    1.24      -0.63      -0.22      -0.51
#> # ... with 97 more variables

# or can specify 'format' argument to avoid manual conversion
# matrix format combines all chains
draws <- fit$draws(format = "matrix")
head(draws)
#> # A draws_matrix: 6 iterations, 1 chains, and 105 variables
#>     variable
#> draw lp__ alpha beta[1] beta[2] beta[3] log_lik[1] log_lik[2] log_lik[3]
#>    1  -66  0.27   -0.52    0.11    0.31      -0.51      -0.47      -0.32
#>    2  -67  0.49   -0.76   -0.73    1.07      -0.53      -0.32      -0.75
#>    3  -65  0.42   -0.75    0.12    0.57      -0.44      -0.35      -0.22
#>    4  -65  0.33   -0.53   -0.59    0.73      -0.59      -0.43      -0.83
#>    5  -65  0.48   -0.86   -0.14    0.40      -0.42      -0.48      -0.33
#>    6  -68  0.32   -0.30   -0.30    1.24      -0.63      -0.22      -0.51
#> # ... with 97 more variables

# can select specific parameters
fit$draws("alpha")
#> # A draws_array: 1000 iterations, 4 chains, and 1 variables
#> , , variable = alpha
#> 
#>          chain
#> iteration    1    2    3      4
#>         1 0.27 0.17 0.34  0.540
#>         2 0.49 0.52 0.32 -0.022
#>         3 0.42 0.41 0.69  0.421
#>         4 0.33 0.31 0.34 -0.163
#>         5 0.48 0.31 0.47  0.587
#> 
#> # ... with 995 more iterations
fit$draws("beta")  # selects entire vector beta
#> # A draws_array: 1000 iterations, 4 chains, and 3 variables
#> , , variable = beta[1]
#> 
#>          chain
#> iteration     1     2     3     4
#>         1 -0.52 -0.64 -0.61 -0.47
#>         2 -0.76 -0.97 -0.16 -0.80
#>         3 -0.75 -1.06 -0.58 -0.78
#>         4 -0.53 -0.78 -0.95 -0.23
#>         5 -0.86 -0.78 -0.91 -0.62
#> 
#> , , variable = beta[2]
#> 
#>          chain
#> iteration     1      2      3      4
#>         1  0.11 -0.479 -0.248  0.055
#>         2 -0.73 -0.299 -0.221 -0.452
#>         3  0.12 -0.254 -0.374  0.036
#>         4 -0.59 -0.072 -0.044 -0.549
#>         5 -0.14 -0.590  0.174 -0.610
#> 
#> , , variable = beta[3]
#> 
#>          chain
#> iteration    1    2    3    4
#>         1 0.31 0.62 0.31 0.65
#>         2 1.07 0.45 0.70 0.83
#>         3 0.57 0.82 1.03 0.59
#>         4 0.73 0.53 0.38 0.67
#>         5 0.40 0.72 0.28 0.86
#> 
#> # ... with 995 more iterations
fit$draws(c("alpha", "beta[2]"))
#> # A draws_array: 1000 iterations, 4 chains, and 2 variables
#> , , variable = alpha
#> 
#>          chain
#> iteration    1    2    3      4
#>         1 0.27 0.17 0.34  0.540
#>         2 0.49 0.52 0.32 -0.022
#>         3 0.42 0.41 0.69  0.421
#>         4 0.33 0.31 0.34 -0.163
#>         5 0.48 0.31 0.47  0.587
#> 
#> , , variable = beta[2]
#> 
#>          chain
#> iteration     1      2      3      4
#>         1  0.11 -0.479 -0.248  0.055
#>         2 -0.73 -0.299 -0.221 -0.452
#>         3  0.12 -0.254 -0.374  0.036
#>         4 -0.59 -0.072 -0.044 -0.549
#>         5 -0.14 -0.590  0.174 -0.610
#> 
#> # ... with 995 more iterations

# can be passed directly to bayesplot plotting functions
bayesplot::color_scheme_set("brightblue")
bayesplot::mcmc_dens(fit$draws(c("alpha", "beta")))

bayesplot::mcmc_scatter(fit$draws(c("beta[1]", "beta[2]")), alpha = 0.3)



# example using variational inference
fit <- cmdstanr_example("logistic", method = "variational")
head(fit$draws("beta")) # a matrix by default
#> # A draws_matrix: 6 iterations, 1 chains, and 3 variables
#>     variable
#> draw beta[1] beta[2] beta[3]
#>    1   -0.69   0.043    0.41
#>    2   -0.95  -0.515    1.25
#>    3   -0.83  -0.268    0.85
#>    4   -1.02  -0.516    0.51
#>    5   -0.32  -0.397    0.74
#>    6   -0.61  -0.331    0.90
head(fit$draws("beta", format = "df"))
#> # A draws_df: 6 iterations, 1 chains, and 3 variables
#>   beta[1] beta[2] beta[3]
#> 1   -0.69   0.043    0.41
#> 2   -0.95  -0.515    1.25
#> 3   -0.83  -0.268    0.85
#> 4   -1.02  -0.516    0.51
#> 5   -0.32  -0.397    0.74
#> 6   -0.61  -0.331    0.90
#> # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
# }
```
