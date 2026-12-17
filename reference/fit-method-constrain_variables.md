# Transform a set of unconstrained parameter values to the constrained scale

The `$constrain_variables()` method transforms input parameters to the
constrained scale.

## Usage

``` r
constrain_variables(
  unconstrained_variables,
  transformed_parameters = TRUE,
  generated_quantities = TRUE
)
```

## Arguments

- unconstrained_variables:

  (numeric) A vector of unconstrained parameters to constrain.

- transformed_parameters:

  (logical) Whether to return transformed parameters implied by
  newly-constrained parameters (defaults to TRUE).

- generated_quantities:

  (logical) Whether to return generated quantities implied by
  newly-constrained parameters (defaults to TRUE).

## Value

A named list with one element per variable. A scalar is a number, an
indexed variable an array with its dimensions, a complex variable an R
complex value, a tuple an unnamed list of its elements, and an array of
tuples a list of those, with a `dim` when the array has more than one
dimension. A zero-size variable has no columns in CmdStan's output and
is omitted here, as it is from `$draws()`. A tuple element with no
columns comes back as `numeric(0)`, whatever shape it was declared with.

## See also

[`log_prob()`](https://mc-stan.org/cmdstanr/reference/fit-method-log_prob.md),
[`grad_log_prob()`](https://mc-stan.org/cmdstanr/reference/fit-method-grad_log_prob.md),
[`unconstrain_variables()`](https://mc-stan.org/cmdstanr/reference/fit-method-unconstrain_variables.md),
[`unconstrain_draws()`](https://mc-stan.org/cmdstanr/reference/fit-method-unconstrain_draws.md),
[`hessian()`](https://mc-stan.org/cmdstanr/reference/fit-method-hessian.md)

## Examples

``` r
# \dontrun{
fit_mcmc <- cmdstanr_example("logistic", method = "sample", force_recompile = TRUE)
fit_mcmc$constrain_variables(unconstrained_variables = c(0.5, 1.2, 1.1, 2.2))
#> ar: creating stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_nvecserial.a
#> ar: creating stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_cvodes.a
#> ar: creating stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_idas.a
#> ar: creating stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_kinsol.a
#> /home/runner/.cmdstan/cmdstan-2.40.0/stan/lib/stan_math/lib/tbb_2020.3/build/Makefile.tbb:28: CONFIG: cfg=release arch=intel64 compiler=gcc target=linux runtime=cc15.2.0_libc2.43_kernel7.0.0
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/spin_rw_mutex.h:22,
#>                  from ../tbb_2020.3/include/tbb/concurrent_hash_map.h:30,
#>                  from ../tbb_2020.3/src/tbb/concurrent_hash_map.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/concurrent_hash_map.h:347:23: warning: ‘template<class _Category, class _Tp, class _Distance, class _Pointer, class _Reference> struct std::iterator’ is deprecated [-Wdeprecated-declarations]
#>   347 |         : public std::iterator<std::forward_iterator_tag,Value>
#>       |                       ^~~~~~~~
#> In file included from /usr/include/c++/15/bits/stl_construct.h:61,
#>                  from /usr/include/c++/15/bits/stl_tempbuf.h:61,
#>                  from /usr/include/c++/15/memory:68,
#>                  from ../tbb_2020.3/include/tbb/tbb_stddef.h:452,
#>                  from ../tbb_2020.3/include/tbb/concurrent_hash_map.h:23:
#> /usr/include/c++/15/bits/stl_iterator_base_types.h:129:34: note: declared here
#>   129 |     struct _GLIBCXX17_DEPRECATED iterator
#>       |                                  ^~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::interface5::internal::hash_map_base::bucket*]’:
#> ../tbb_2020.3/include/tbb/concurrent_hash_map.h:294:31:   required from here
#>   294 |                   && as_atomic(my_table[new_seg]).compare_and_swap(is_allocating, NULL) == NULL )
#>       |                      ~~~~~~~~~^~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::interface5::internal::hash_map_base::bucket*’ to ‘tbb::atomic<tbb::interface5::internal::hash_map_base::bucket*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::interface5::internal::hash_map_base::bucket]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/internal/_concurrent_queue_impl.h:26,
#>                  from ../tbb_2020.3/src/tbb/concurrent_queue.cpp:22:
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../t
#> bb_2020.3/include/tbb/internal/../atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../
#> atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              
#> \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.
#> 3/include/tbb/internal/../atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/_concurrent_queue_impl.h:749:21: warning: ‘template<class _Category, class _Tp, class _Distance, class _Pointer, class _Reference> struct std::iterator’ is deprecated [-Wdeprecated-declarations]
#>   749 |         public std::iterator<std::forward_iterator_tag,Value> {
#>       |                     ^~~~~~~~
#> In file included from /usr/include/c++/15/bits/stl_construct.h:61,
#>                  from /usr/include/c++/15/bits/stl_tempbuf.h:61,
#>                  from /usr/include/c++/15/memory:68,
#>                  from ../tbb_2020.3/include/tbb/tbb_stddef.h:452,
#>                  from ../tbb_2020.3/src/tbb/concurrent_queue.cpp:17:
#> /usr/include/c++/15/bits/stl_iterator_base_types.h:129:34: note: declared here
#>   129 |     struct _GLIBCXX17_DEPRECATED iterator
#>       |                                  ^~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/_concurrent_queue_impl.h:1013:21: warning: ‘template<class _Category, class _Tp, class _Distance, class _Pointer, class _Reference> struct std::iterator’ is deprecated [-Wdeprecated-declarations]
#>  1013 |         public std::iterator<std::forward_iterator_tag,Value> {
#>       |                     ^~~~~~~~
#> /usr/include/c++/15/bits/stl_iterator_base_types.h:129:34: note: declared here
#>   129 |     struct _GLIBCXX17_DEPRECATED iterator
#>       |                                  ^~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/concurrent_vector.h:25,
#>                  from ../tbb_2020.3/src/tbb/concurrent_vector.cpp:23:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       |
#>  ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/dynamic_link.cpp:53:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/cache_aligned_allocator.cpp:21:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/pipeline.h:23,
#>                  from ../tbb_2020.3/src/tbb/pipeline.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/queuing_mutex.h:24,
#>                  from ../tbb_2020.3/src/tbb/queuing_mutex.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:43
#> 7:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/queuing_rw_mutex.h:24,
#>                  from ../tbb_2020.3/src/tbb/queuing_rw_mutex.cpp:21:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       |
#>  ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = unsigned char]’:
#> ../tbb_2020.3/src/tbb/queuing_rw_mutex.cpp:52:21:   required from here
#>    52 |     return as_atomic(my_internal_lock).compare_and_swap<tbb::acquire>(ACQUIRED,RELEASED) == RELEASED;
#>       |            ~~~~~~~~~^~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘unsigned char’ to ‘tbb::atomic<unsigned char>&’ does not use ‘constexpr tbb::atomic<unsigned char>::atomic(unsigned char)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_thread.h:56,
#>                  from ../tbb_2020.3/include/tbb/reader_writer_lock.h:34,
#>                  from ../tbb_2020.3/src/tbb/reader_writer_lock.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       |
#>  ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/include/tbb/tbb_thread.h:265:29:   required from here
#>   265 |             return as_atomic(location.my_id).compare_and_swap(value.my_id, comparand.my_id);
#>       |                    ~~~~~~~~~^~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/spin_rw_mutex.h:22,
#>                  from ../tbb_2020.3/src/tbb/spin_rw_mutex.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = volatile long int]’:
#> ../tbb_2020.3/src/tbb/spin_rw_mutex.cpp:33:36:   required from ‘T tbb::CAS(volatile T&, T, T) [with T = long int]’
#>    33 |     return tbb::internal::as_atomic(addr).compare_and_swap( newv, oldv );
#>       |            ~~~~~~~~~~~~~~~~~~~~~~~~^~~~~~
#> ../tbb_2020.3/src/tbb/spin_rw_mutex.cpp:43:20:   required from here
#>    43 |             if( CAS(state, WRITER, s)==s )
#>       |                 ~~~^~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘volatile long int’ to ‘tbb::atomic<volatile long int>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = volatile long int]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/spin_rw_mutex.h:22,
#>                  from ../tbb_2020.3/src/tbb/x86_rtm_rw_mutex.cpp:19:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       |
#>  ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/spin_mutex.h:28,
#>                  from ../tbb_2020.3/src/tbb/spin_mutex.cpp:18:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_thread.h:56,
#>                  from ../tbb_2020.3/include/tbb/critical_section.h:42,
#>                  from ../tbb_2020.3/src/tbb/critical_section.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>      
#>  | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/include/tbb/tbb_thread.h:265:29:   required from here
#>   265 |             return as_atomic(location.my_id).compare_and_swap(value.my_id, comparand.my_id);
#>       |                    ~~~~~~~~~^~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/mutex.h:43,
#>                  from ../tbb_2020.3/src/tbb/mutex.cpp:20:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/recursive_mutex.h:43,
#>                  from ../tbb_2020.3/src/tbb/recursive_mutex.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>      
#>  | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/compat/../tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/compat/../mutex.h:43,
#>                  from ../tbb_2020.3/include/tbb/compat/condition_variable:71,
#>                  from ../tbb_2020.3/src/tbb/condition_variable.cpp:18:
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/
#> tbb/compat/../atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:495:1: note
#> : in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                             
#>    ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/include/tbb/compat/../tbb_thread.h:265:29:   required from here
#>   265 |             return as_atomic(location.my_id).compare_and_swap(value.my_id, comparand.my_id);
#>       |                    ~~~~~~~~~^~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/tbb_thread.cpp:21:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/include/tbb/tbb_thread.h:265:29:   required from here
#>   265 |             return as_atomic(location.my_id).compare_and_swap(value.my_id, comparand.my_id);
#>       |                    ~~~~~~~~~^~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/concurrent_monitor.h:21,
#>                  from ../tbb_2020.3/src/tbb/concurrent_monitor.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       |
#>  ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/semaphore.h:20,
#>                  from ../tbb_2020.3/src/tbb/semaphore.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/../rml/server/thread_monitor.h:39,
#>                  from ../tbb_2020.3/src/tbb/private_server.cpp:18:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/tbb_misc_ex.cpp:20:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>      
#>  | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/task.cpp:18:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/scheduler.h:20,
#>                  from ../tbb_2020.3/src/tbb/task_group_context.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task_group_context::kind_type]’:
#> ../tbb_2020.3/src/tbb/task_group_context.cpp:171:37:   required from here
#>   171 |             if ( internal::as_atomic(my_kind).fetch_and_store(dying) == detached ) {
#>       |                  ~~~~~~~~~~~~~~~~~~~^~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task_group_context::kind_type’ to ‘tbb::atomic<tbb::task_group_context::kind_type>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = tbb::task_group_context::kind_type]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/src/tbb/task_group_context.cpp:401:48:   required from here
#>   401 |     if ( my_cancellation_requested || as_atomic(my_cancellation_requested).compare_and_swap(1, 0) ) {
#>       |                                       ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/governor.h:23,
#>                  from ../tbb_2020.3/src/tbb/governor.cpp:19:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_202
#> 0.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/market.h:22,
#>                  from ../tbb_2020.3/src/tbb/market.cpp:20:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       |
#>  ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = unsigned int]’:
#> ../tbb_2020.3/src/tbb/market.cpp:118:36:   required from here
#>   118 |                 internal::as_atomic(m->my_workers_soft_limit_to_report).
#>       |                 ~~~~~~~~~~~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘unsigned int’ to ‘tbb::atomic<unsigned int>&’ does not use ‘constexpr tbb::atomic<unsigned int>::atomic(unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = int]’:
#> ../tbb_2020.3/src/tbb/market.cpp:451:18:   required from here
#>   451 |     if( as_atomic(my_total_demand) <= 0 )
#>       |         ~~~~~~~~~^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘int’ to ‘tbb::atomic<int>&’ does not use ‘constexpr tbb::atomic<int>::atomic(int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = arena*]’:
#> ../tbb_2020.3/src/tbb/market.cpp:467:22:   required from here
#>   467 |             as_atomic(pl.next_arena) = a; // a subject for innocent data race under the reader lock
#>       |             ~~~~~~~~~^~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::arena*’ to ‘tbb::atomic<tbb::internal::arena*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::arena]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/src/tbb/market.cpp:722:14:   required from here
#>   722 |     as_atomic( a.my_reload_epoch )
#> .fetch_and_increment<tbb::release>(); // TODO: synch with global reload epoch in order to optimize usage of local reload epoch
#>       |     ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/scheduler.h:20,
#>                  from ../tbb_2020.3/src/tbb/arena.cpp:19:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       |
#>  ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = generic_scheduler*]’:
#> ../tbb_2020.3/src/tbb/arena.cpp:112:30:   required from here
#>   112 |     return !slot && as_atomic( slot ).compare_and_swap( &s, NULL ) == NULL;
#>       |                     ~~~~~~~~~^~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::generic_scheduler*’ to ‘tbb::atomic<tbb::internal::generic_scheduler*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::generic_scheduler]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task*]’:
#> ../tbb_2020.3/src/tbb/arena.cpp:418:24:   required from here
#>   418 |     } while ( as_atomic(my_orphaned_tasks).compare_and_swap(s.my_offloaded_tasks, orphans) != orphans );
#>       |               ~~~~~~~~~^~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task*’ to ‘tbb::atomic<tbb::task*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::task]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = arena*]’:
#> ../tbb_2020.3/src/tbb/arena.cpp:884:17:   required from here
#>   884 |     if(as_atomic(my_arena).compare_and_swap(new_arena, NULL) != NULL) {
#>       |        ~~~~~~~~~^~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::arena*’ to ‘tbb::atomic<tbb::internal::arena*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::arena]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task_group_context*]’:
#> ../tbb_2020.3/src/tbb/arena.cpp:900:18:   required from here
#>   900 |         as_atomic(my_context) = new_arena->my_default_ctx;
#>       |         ~~~~~~~~~^~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task_group_context*’ to ‘tbb::atomic<tbb::task_group_context*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::task_group_context]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = unsigned int]’:
#> ../tbb_2020.3/src/tbb/arena.h:487:23:   required from ‘void tbb::internal::arena::advertise_new_work() [with new_work_type work_type = tbb::internal::arena::work_enqueued]’
#>   487 |         if ( as_atomic(my_market->my_num_workers_soft_limit) == 0 && as_atomic(my_global_concurrency_mode) == false )
#>       |              ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/src/tbb/arena.cpp:441:42:   required from here
#>   441 |         advertise_new_work<work_enqueued>();
#>       |         ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~^~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘unsigned int’ to ‘tbb::atomic<unsigned int>&’ does not use ‘constexpr tbb::atomic<unsigned int>::atomic(unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = bool]’:
#> ../tbb_2020.3/src/tbb/arena.h:487:79:   required from ‘void tbb::internal::arena::advertise_new_work() [with new_work_type work_type = tbb::internal::arena::work_enqueued]’
#>   487 |         if ( as_atomic(my_market->my_num_workers_soft_limit) == 0 && as_atomic(my_global_concurrency_mode) == false )
#>       |                                                                      ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/src/tbb/arena.cpp:441:42:   required from here
#>   441 |         advertise_new_work<work_enqueued>();
#>       |         ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~^~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘bool’ to ‘tbb::atomic<bool>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = bool]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/scheduler.h:20,
#>                  from ../tbb_2020.3/src/tbb/custom_scheduler.h:20,
#>                  from ../tbb_2020.3/src/tbb/scheduler.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>      
#>  | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | 
#> ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task_group_context::kind_type]’:
#> ../tbb_2020.3/src/tbb/scheduler.cpp:274:37:   required from here
#>   274 |             if ( internal::as_atomic(ctx.my_kind).fetch_and_store(task_group_context::detached) == task_group_context::dying )
#>       |                  ~~~~~~~~~~~~~~~~~~~^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task_group_context::kind_type’ to ‘tbb::atomic<tbb::task_group_context::kind_type>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = tbb::task_group_context::kind_type]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task*]’:
#> ../tbb_2020.3/src/tbb/scheduler.cpp:423:22:   required from here
#>   423 |         if( as_atomic(s.my_return_list).compare_and_swap(&t, old )==old ) {
#>       |             ~~~~~~~~~^~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task*’ to ‘tbb::atomic<tbb::task*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::task]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task**]’:
#> ../tbb_2020.3/src/tbb/scheduler.cpp:506:22:   required from here
#>   506 |             as_atomic(my_arena_slot->task_pool).compare_and_swap(LockedTaskPool, my_arena_slot->task_pool_ptr ) == my_arena_slot->task_pool_ptr )
#>       |             ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task**’ to ‘tbb::atomic<tbb::task**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::task*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = unsigned int]’:
#> ../tbb_2020.3/src/tbb/arena.h:487:23:   required from ‘void tbb::internal::arena::advertise_new_work() [with new_work_type work_type = tbb::internal::arena::work_spawned]’
#>   487 |         if ( as_atomic(my_market->my_num_workers_soft_limit) == 0 && as_atomic(my_global_concurrency_mode) == false )
#>       |              ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/src/tbb/scheduler.cpp:716:54:   required from here
#>   716 |     my_arena->advertise_new_work<arena::work_spawned>();
#>       |     ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~^~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘unsigned int’ to ‘tbb::atomic<unsigned int>&’ does not use ‘constexpr tbb::atomic<unsigned int>::atomic(unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = bool]’:
#> ../tbb_2020.3/src/tbb/arena.h:487:79:   required from ‘void tbb::internal::arena::advertise_new_work() [with new_work_type work_type = tbb::internal::arena::work_spawned]’
#>   487 |         if ( as_atomic(my_market->my_num_workers_soft_limit) == 0 && as_atomic(my_global_concurrency_mode) == false )
#>       |                                                                      ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/src/tbb/scheduler.cpp:716:54:   required from here
#>   716 |     my_arena->advertise_new_work<arena::work_spawned>();
#>       |     ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~^~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘bool’ to ‘tbb::atomic<bool>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = bool]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic
#> <T>& tbb::internal::as_atomic(T&) [with T = long int]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:68:27:   required from ‘tbb::task* tbb::internal::task_proxy::extract_task() [with long int from_bit = 1]’
#>    68 |             if ( as_atomic(task_and_tag).compare_and_swap(cleaner_bit, tat) == tat ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~~~~
#> ../tbb_2020.3/src/tbb/scheduler.cpp:987:57:   required from here
#>   987 |     if ( task *t = tp.extract_task<task_proxy::pool_bit>() ) {
#>       |                    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~^~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long int’ to ‘tbb::atomic<long int>&’ does not use ‘constexpr tbb::atomic<long int>::atomic(long int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/observer_proxy.h:22,
#>                  from ../tbb_2020.3/src/tbb/observer_proxy.cpp:21:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_main.h:20,
#>                  from ../tbb_2020.3/src/tbb/tbb_main.cpp:19:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/old/concurrent_vector_v2.h:21,
#>                  from ../tbb_2020.3/src/old/concurrent_vector_v2.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       |
#>  ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/spin_mutex.h:28,
#>                  from ../tbb_2020.3/src/old/concurrent_queue_v2.cpp:19:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/old/spin_rw_mutex_v2.cpp:20:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:43
#> 7:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = volatile long unsigned int]’:
#> ../tbb_2020.3/src/old/spin_rw_mutex_v2.cpp:27:21:   required from here
#>    27 |     return as_atomic(addr).compare_and_swap(newv, oldv) == oldv;
#>       |            ~~~~~~~~~^~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘volatile long unsigned int’ to ‘tbb::atomic<volatile long unsigned int>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = volatile long unsigned int]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/old/task_v2.cpp:25:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: war
#> ning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       |
#>  ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/tbb_misc.cpp:24:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>      
#>  | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | 
#> ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> $alpha
#> [1] 0.5
#> 
#> $beta
#> [1] 1.2 1.1 2.2
#> 
#> $log_lik
#>   [1] -0.671996961 -0.076521408 -0.050097680 -0.859061944 -4.368940350
#>   [6] -0.026348601 -1.399709850 -1.607383090 -0.197580264 -0.161519876
#>  [11] -0.020289680 -0.005109469 -3.391453198 -0.438505774 -0.019831358
#>  [16] -0.320576250 -0.491982174 -0.985897601 -0.760711848 -0.135968222
#>  [21] -0.090365458 -0.289106971 -2.401995550 -0.741279075 -1.130539252
#>  [26] -0.051754355 -0.052810285 -0.592894549 -4.203884680 -1.627902707
#>  [31] -0.086396696 -0.055223416 -0.702223347 -1.437214411 -4.277397542
#>  [36] -3.430371053 -0.029399304 -2.582700752 -0.082096143 -0.613542693
#>  [41] -1.631715761 -0.780555873 -8.456425184 -1.129873174 -0.803760727
#>  [46] -0.375921603 -0.200697408 -1.179516083 -0.288812923 -0.028251618
#>  [51] -2.203830461 -0.542549041 -0.108332542 -1.410224678 -0.176267923
#>  [56] -6.137792581 -0.301999796 -0.002415079 -1.082073078 -0.661755204
#>  [61] -0.906463865 -0.022520669 -0.200599774 -0.088896080 -4.807633540
#>  [66] -0.027891348 -1.129060197 -0.378523990 -0.287530851 -4.083209231
#>  [71] -4.503703248 -2.056130808 -0.409881228 -2.435290917 -0.022311747
#>  [76] -0.310871780 -1.558477854 -3.416918272 -0.143495888 -0.017064658
#>  [81] -1.422948018 -0.019539438 -0.383208393 -0.083042642 -0.216009949
#>  [86] -3.175676338 -0.547416219 -3.767462435 -1.854701489 -3.595218847
#>  [91] -1.713321036 -4.146153592 -1.389571073 -0.344785402 -0.305319997
#>  [96] -1.233113298 -1.753232181 -0.002618034 -0.608156530 -1.329013367
#> 
# }
```
