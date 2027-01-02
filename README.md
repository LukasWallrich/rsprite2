
<!-- README.md is generated from README.Rmd. Please edit that file -->

# rsprite2 - Identify Distributions that Match Reported Sample Parameters <img src='man/figures/logo.png' align="right" style="float:right; height:120px;" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/LukasWallrich/rsprite2/actions/workflows/document-check-and-covr.yaml/badge.svg)](https://github.com/LukasWallrich/rsprite2/actions)
[![Codecov test
coverage](https://codecov.io/gh/LukasWallrich/rsprite2/branch/master/graph/badge.svg)](https://app.codecov.io/gh/LukasWallrich/rsprite2?branch=master)
[![R
badge](https://img.shields.io/badge/Build%20with-♥%20and%20R-blue)](https://github.com/LukasWallrich/rsprite2)
<!-- badges: end -->

This package creates possible distributions based on reported sample
parameters, using the SPRITE algorithm. This can be used to check what
the original sample might have looked like, and thus to understand the
data generation process better. This can help with the identification of
fabricated data or misreported parameters, but also with checking
whether sample characteristics such as floor/ceiling effects might
suggest that findings are spurious.

For that, it implements the SPRITE algorithm proposed by [Heathers et
al. (2018)](https://doi.org/10.7287/peerj.preprints.26968v1). Much of
the code is based on [Nick Brown’s rSPRITE shiny
app](https://github.com/sTeamTraen/rSPRITE), with some extensions. If
you are just interested in interactive use and do not need these
extensions (see advanced usage below), [that Shiny online
app](https://shiny.ieis.tue.nl/sprite/) might be better for you.

The package also includes dedicated functions to run the GRIM and
GRIMMER tests. `GRIM_test()` checks whether a reported mean based on
integers is consistent with a given sample size, while `GRIMMER_test()`
checks whether a reported standard deviation is consistent with a
reported mean and sample size. They can help catch impossible
distributions and reporting errors without running any simulations.

Passing GRIMMER is necessary but does not prove that a sample with the
reported statistics exists, even when scale bounds are supplied. A
successfully reconstructed sample whose statistics and restrictions have
been verified provides a witness of feasibility. Conversely, a failed
SPRITE search does not prove impossibility, and the frequency with which
SPRITE finds a distribution does not estimate the probability that it
was the original sample.

## Installation

rsprite2 can be installed from CRAN with:

``` r
install.packages("rsprite2")
```

Or you might want to install the development version from GitHub:

``` r
install.packages("remotes")
remotes::install_github('LukasWallrich/rsprite2')
```

Version 0.3.0 corrects errors that could give wrong answers in earlier
versions. If you used version 0.2.1 or earlier, please check [which
results are worth
rechecking](https://lukaswallrich.github.io/rsprite2/news/index.html).

## Simple example

To create possible distributions, SPRITE needs the reported mean,
standard deviation, sample size and range of values.

For instance, what distribution of 20 responses on a 1 to 5 scale might
result in a mean of 2.2 and a standard deviation of 1.3?

``` r
library(rsprite2)
sprite_parameters <- set_parameters(mean = 2.2, sd = 1.3, n_obs = 20, min_val = 1, max_val = 5)
find_possible_distribution(sprite_parameters)
#> $outcome
#> [1] "success"
#> 
#> $values
#>  [1] 2 1 4 2 1 4 1 1 2 2 1 4 3 3 1 2 4 1 5 1
#> 
#> $mean
#> [1] 2.25
#> 
#> $sd
#> [1] 1.332785
#> 
#> $iterations
#> [1] 1
```

If these means and standard deviations had been reported to two decimal
places, they might be 2.20 and 1.32. NB: Given that trailing zeroes are
ignored by R, you need to *specify the precision if mean or standard
deviation ends in 0*.

``` r
sprite_parameters <- set_parameters(mean = 2.20, m_prec = 2, sd = 1.32, 
                                    n_obs = 20, min_val = 1, max_val = 5)
find_possible_distribution(sprite_parameters)
#> $outcome
#> [1] "success"
#> 
#> $values
#>  [1] 2 1 2 1 2 1 2 1 2 1 1 5 1 2 3 2 5 2 4 4
#> 
#> $mean
#> [1] 2.2
#> 
#> $sd
#> [1] 1.321881
#> 
#> $iterations
#> [1] 3
```

To find more than one distribution that matches the parameters, you can
use `find_possible_distributions()`

``` r
find_possible_distributions(sprite_parameters, 10)
#> Only 9 matching distributions could be found. You can try again - given that SPRITE is based on random number generation, more distributions might be found then.
#> # A tibble: 9 × 6
#>      id outcome distribution  mean    sd iterations
#>   <int> <chr>   <list>       <dbl> <dbl>      <dbl>
#> 1     1 success <dbl [20]>     2.2  1.32          0
#> 2     2 success <dbl [20]>     2.2  1.32          2
#> 3     3 success <dbl [20]>     2.2  1.32          8
#> 4     4 success <dbl [20]>     2.2  1.32          4
#> 5     5 success <dbl [20]>     2.2  1.32          0
#> 6     6 success <dbl [20]>     2.2  1.32          5
#> 7     7 success <dbl [20]>     2.2  1.32         15
#> 8     8 success <dbl [20]>     2.2  1.32          5
#> 9     9 success <dbl [20]>     2.2  1.32          2
```

They can then be plotted to identify features that are shared across
distributions.

``` r
res <- find_possible_distributions(sprite_parameters, 10)
#> Only 9 matching distributions could be found. You can try again - given that SPRITE is based on random number generation, more distributions might be found then.
plot_distributions(res)
```

<img src="man/figures/README-unnamed-chunk-7-1.png" alt="" width="100%" />

## Advanced features

### Multi-item scales

Often, several Likert-type items are averaged to measure a single
construct (e.g., participants might be asked how happy, satisfied and
fulfilled they are, with the results averaged into a measure of
well-being). Possible resulting distribution can be explored by rsprite2
by specifying the `n_items` parameter.

``` r
sprite_parameters <- set_parameters(mean = 1.95, sd = 1.55, n_obs = 20, 
                                    min_val = 1, max_val = 5, n_items = 3)
find_possible_distribution(sprite_parameters)
#> $outcome
#> [1] "success"
#> 
#> $values
#>  [1] 1.000000 3.333333 1.000000 1.000000 1.000000 1.666667 1.000000 1.000000
#>  [9] 1.000000 5.000000 1.000000 5.000000 1.000000 1.000000 5.000000 1.000000
#> [17] 2.000000 1.000000 1.000000 4.000000
#> 
#> $mean
#> [1] 1.95
#> 
#> $sd
#> [1] 1.553246
#> 
#> $iterations
#> [1] 34
```

### Restrictions

Sometimes, you might know how often certain values should appear in the
distribution. Such restrictions need to be passed to the
`set_parameters()` function as a named list. They can either specify the
exact number of occurrences (`restrictions_exact`) or the minimum number
of occurrences (`restrictions_minimum`) of a specific value.

``` r
sprite_parameters <- set_parameters(mean = 1.95, sd = 1.55, n_obs = 20, 
                                    min_val = 1, max_val = 5, n_items = 3,
                                    restrictions_exact = list("3"=0, "3.67" = 2),
                                    restrictions_minimum = list("1" = 1, "5" = 1))
find_possible_distribution(sprite_parameters)
#> $outcome
#> [1] "success"
#> 
#> $values
#>  [1] 1.666667 1.000000 1.000000 2.000000 1.000000 1.000000 1.000000 1.000000
#>  [9] 1.000000 1.000000 1.000000 1.000000 1.000000 5.000000 5.000000 1.000000
#> [17] 1.000000 5.000000 3.666667 3.666667
#> 
#> $mean
#> [1] 1.95
#> 
#> $sd
#> [1] 1.549476
#> 
#> $iterations
#> [1] 45
```
