
<!-- README.md is generated from README.Rmd. Please edit that file -->

# Homework6

<!-- badges: start -->

[![R-CMD-check](https://github.com/ppandiri/Homework6/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ppandiri/Homework6/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

The **Homework6** package implements an efficient `sparse_numeric` S4
class for representing sparse numeric vectors, along with a full suite
of arithmetic operations, utilities, and statistical methods. It extends
the code from Homework 5 into a fully documented and tested R package.

The package provides: - A sparse vector class (`sparse_numeric`) - It
has the following Arithmetic operators: `+`, `-`, `*` - These operators
are represented by: - `sparse_add()`  
- `sparse_sub()`  
- `sparse_mult()`  
Additionally we have the method: - `sparse_crossprod()`  
- We also have the utility methods:  
- `mean()` which calculates the mean for sparse vectors (without
densifying)  
- `norm()` for L2 norm  
- `standardize()` for centering & scaling sparse vectors  
- A custom `plot()` method for comparing overlapping non-zero entries
