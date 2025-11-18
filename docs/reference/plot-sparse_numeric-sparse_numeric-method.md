# plot method for sparse_numeric

Plot overlapping non-zero entries of two sparse_numeric vectors.

## Usage

``` r
# S4 method for class 'sparse_numeric,sparse_numeric'
plot(x, y, ...)
```

## Arguments

- x:

  A sparse_numeric object.

- y:

  A sparse_numeric object.

- ...:

  Additional graphical parameters.

## Value

Invisibly returns NULL.

## Details

Produces a scatterplot of values at positions where both vectors have
non-zero entries. If no positions overlap, a placeholder plot is shown.
