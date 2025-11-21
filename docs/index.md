# Homework6

The **Homework6** package implements an efficient `sparse_numeric` S4
class for representing sparse numeric vectors, along with a full suite
of arithmetic operations, utilities, and statistical methods. It extends
the code from Homework 5 into a fully documented and tested R package.

The package provides: - A sparse vector class (`sparse_numeric`) - It
has the following Arithmetic operators: `+`, `-`, `*` - These operators
are represented by: -
[`sparse_add()`](https://ppandiri.github.io/Homework6/reference/sparse_add.md)  
-
[`sparse_sub()`](https://ppandiri.github.io/Homework6/reference/sparse_sub.md)  
-
[`sparse_mult()`](https://ppandiri.github.io/Homework6/reference/sparse_mult.md)  
Additionally we have the method: -
[`sparse_crossprod()`](https://ppandiri.github.io/Homework6/reference/sparse_crossprod.md)  
- We also have the utility methods:  
- [`mean()`](https://rdrr.io/r/base/mean.html) which calculates the mean
for sparse vectors (without densifying)  
- [`norm()`](https://ppandiri.github.io/Homework6/reference/norm.md) for
L2 norm  
-
[`standardize()`](https://ppandiri.github.io/Homework6/reference/standardize.md)
for centering & scaling sparse vectors  
- A custom [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
method for comparing overlapping non-zero entries
