# standardize method for sparse_numeric

Standardize a sparse_numeric vector.

## Usage

``` r
# S4 method for class 'sparse_numeric'
standardize(x, ...)
```

## Arguments

- x:

  A sparse_numeric object.

- ...:

  Ignored.

## Value

A sparse_numeric object.

## Details

Computes (x - mean) / sd over all entries including zeros.
