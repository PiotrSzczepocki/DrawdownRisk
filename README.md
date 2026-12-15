
<!-- README.md is generated from README.Rmd. Please edit README.Rmd -->

# DrawdownRisk

<!-- badges: start -->

<!-- badges: end -->

## Introduction

The goal of **DrawdownRisk** is to provide tools for computing
drawdown-based risk measures and beta coefficients.

The package implements absolute and percentage drawdowns, Maximum
Drawdown, Average Drawdown, Conditional Drawdown-at-Risk (CDaR),
Expected Regret of Drawdown (ERoD), and drawdown-based beta
coefficients.

Both compounded and uncompounded cumulative return approaches are
supported for absolute drawdown-based measures.

## Implemented measures

### Drawdown measures

| Function             | Description                                 |
|----------------------|---------------------------------------------|
| `drawdown()`         | Calculates the absolute drawdown series.    |
| `max_drawdown()`     | Calculates the maximum absolute drawdown.   |
| `average_drawdown()` | Calculates the average absolute drawdown.   |
| `drawdown_pct()`     | Calculates the percentage drawdown series.  |
| `max_drawdown_pct()` | Calculates the maximum percentage drawdown. |
| `cdar()`             | Calculates Conditional Drawdown-at-Risk.    |
| `erod()`             | Calculates Expected Regret of Drawdown.     |

### Drawdown beta coefficients

| Function      | Description                                       |
|---------------|---------------------------------------------------|
| `erod_beta()` | Calculates the Expected Regret of Drawdown Beta.  |
| `cdar_beta()` | Calculates the Conditional Drawdown-at-Risk Beta. |

The drawdown beta coefficients compare asset and market losses measured
relative to the same market peak. The selection of observations is based
on market drawdowns.

## Installation

You can install the development version of DrawdownRisk from GitHub:

``` r
# install.packages("pak")
pak::pak("PiotrSzczepocki/DrawdownRisk")
```

## Usage

Load the package:

``` r
library(DrawdownRisk)
```

### Absolute drawdowns

Consider the following example of asset returns:

``` r
r <- c(0.05, -0.02, 0.03, -0.04, 0.02)

drawdown(r)
#> [1] 0.00 0.02 0.00 0.04 0.02
max_drawdown(r)
#> [1] 0.04
average_drawdown(r)
#> [1] 0.016
```

By default, cumulative returns are calculated using the cumulative sum
of returns (`compounded = FALSE`). Geometrically compounded returns can
also be used:

``` r
drawdown(r, compounded = TRUE)
#> [1] 0.0000000 0.0210000 0.0000000 0.0423948 0.0220453
max_drawdown(r, compounded = TRUE)
#> [1] 0.0423948
```

### Percentage drawdowns

Percentage drawdowns are calculated using geometrically compounded
simple returns and include the initial investment value of 1:

``` r
drawdown_pct(r)
#> [1] 0.0000 0.0200 0.0000 0.0400 0.0208
max_drawdown_pct(r)
#> [1] 0.04
```

### CDaR and ERoD

The package also provides Conditional Drawdown-at-Risk (CDaR) and
Expected Regret of Drawdown (ERoD):

``` r
cdar(r, alpha = 0.9)
#> [1] 0.04
erod(r, epsilon = 0.01)
#> [1] 0.01
```

The parameter `alpha` determines the fraction of the largest drawdowns
included in CDaR. For example, `alpha = 0.9` corresponds to the largest
10% of drawdowns.

The parameter `epsilon` specifies the drawdown threshold used to
calculate ERoD.

### Drawdown beta coefficients

To illustrate drawdown beta calculations, consider asset and market
returns:

``` r
r_asset <- c(0.02, -0.03, 0.01, -0.04, 0.02,
             0.01, -0.02, 0.03, -0.05, 0.02)

r_market <- c(0.01, -0.02, 0.01, -0.03, 0.01,
              0.01, -0.01, 0.02, -0.04, 0.01)
```

Calculate ERoD Beta:

``` r
erod_beta(r_asset, r_market, epsilon = 1e-6)
#> [1] 1.48
```

Calculate CDaR Beta:

``` r
cdar_beta(r_asset, r_market, alpha = 0.9)
#> [1] 1.4
```

Both functions use the same market peak as the reference point for
measuring asset and market losses.

## References

Chekhlov, A., Uryasev, S., and Zabarankin, M. (2005). Drawdown Measure
in Portfolio Optimization. *International Journal of Theoretical and
Applied Finance*, 8(1), 13-58.

Ding, R. and Uryasev, S. (2022). Drawdown Beta and Portfolio
Optimization. *Quantitative Finance*, 22(7), 1265-1276.
<https://doi.org/10.1080/14697688.2022.2037698>
