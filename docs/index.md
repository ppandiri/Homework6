# Homework6

The **Homework6** package implements an efficient `sparse_numeric` S4
class for representing sparse numeric vectors, along with a full suite
of arithmetic operations, utilities, and statistical methods. It extends
the code from Homework 5 into a fully documented and tested R package.

The package provides: - A memory-efficient sparse vector class
(`sparse_numeric`) - Arithmetic operators: `+`, `-`, `*` - Core sparse
vector methods:  
-
[`sparse_add()`](https://ppandiri.github.io/Homework6/reference/sparse_add.md)  
-
[`sparse_sub()`](https://ppandiri.github.io/Homework6/reference/sparse_sub.md)  
-
[`sparse_mult()`](https://ppandiri.github.io/Homework6/reference/sparse_mult.md)  
-
[`sparse_crossprod()`](https://ppandiri.github.io/Homework6/reference/sparse_crossprod.md)  
- Utility methods:  
- [`mean()`](https://rdrr.io/r/base/mean.html) for sparse vectors
(without densifying)  
- [`norm()`](https://ppandiri.github.io/Homework6/reference/norm.md) for
L2 norm  
-
[`standardize()`](https://ppandiri.github.io/Homework6/reference/standardize.md)
for centering & scaling sparse vectors  
- A custom [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
method for comparing overlapping non-zero entries - Full input
validation via S4 validity checks

This package is fully tested with **testthat**, achieving \>90% test
coverage, and passes all **R CMD check** tests with zero errors,
warnings, or notes.

## Installation

To install the development version directly from GitHub:

``` r
# install.packages("pak")
pak::pak("ppandiri/Homework6")
```

## Example

Below is a basic usage example demonstrating creation, arithmetic, and
utilities:

``` r
library(Homework6)

# create a dense numeric vector
x <- c(0, 1, 0, 3, -2)

# convert to sparse
s <- as(x, "sparse_numeric")

# compute mean without converting to dense
mean(s)

# compute norm
norm(s)

# standardize
standardize(s)

# add two sparse vectors
s + s
```

## Package Website

A pkgdown website can be built using:

``` r
pkgdown::build_site()
```

Once built, it will automatically document: - The `sparse_numeric`
class - All generics and methods - Examples and tests

## GitHub Actions

This repository includes a workflow that automatically runs **R CMD
check** on every push. The badge above reflects the current status.

## Summary

**Homework6** demonstrates how to: - Implement an S4 class  
- Write robust generics and methods  
- Build out a complete R package  
- Add documentation with roxygen2  
- Write thorough unit tests  
- Automate checks with GitHub Actions  
- Deploy a pkgdown website

It is a fully functional example of R package development from scratch.
