## HW6_test.R

library(testthat)
library(Homework6)

test_that("check validity method exists", {
  expect_false({
    validity_method <- getValidity(getClassDef("sparse_numeric"))
    is.null(validity_method)
  })
})

test_that("check validity method", {
  expect_true({
    x <- new("sparse_numeric",
             value = c(1, 2, 3, 1),
             pos = c(1L, 2L, 3L, 5L),
             length = 5L)
    validObject(x)
  })
})

test_that("check validity method 2", {
  expect_error({
    x <- new("sparse_numeric",
             value = c(1, 2, 3, 1),
             pos = c(1L, 2L, 3L, 5L),
             length = 5L)
    x@length <- 2L
    validObject(x)
  })
})

test_that("check coercion return class", {
  expect_s4_class({
    x <- as(c(0, 0, 0, 1, 2), "sparse_numeric")
  }, "sparse_numeric")
})

test_that("check for show method", {
  expect_no_error({
    getMethod("show", "sparse_numeric")
  })
})

test_that("check for plot method", {
  expect_no_error({
    getMethod("plot", c("sparse_numeric", "sparse_numeric"))
  })
})

test_that("check for + method", {
  expect_no_error({
    getMethod("+", c("sparse_numeric", "sparse_numeric"))
  })
})

test_that("check for - method", {
  expect_no_error({
    getMethod("-", c("sparse_numeric", "sparse_numeric"))
  })
})

test_that("check for * method", {
  expect_no_error({
    getMethod("*", c("sparse_numeric", "sparse_numeric"))
  })
})

test_that("sparse add generic", expect_true(isGeneric("sparse_add")))
test_that("sparse mult generic", expect_true(isGeneric("sparse_mult")))
test_that("sparse sub generic", expect_true(isGeneric("sparse_sub")))
test_that("sparse crossprod generic", expect_true(isGeneric("sparse_crossprod")))

test_that("sparse add formals", {
  expect_true(length(formals(sparse_add)) >= 2L)
})

test_that("sparse mult formals", {
  expect_true(length(formals(sparse_mult)) >= 2L)
})

test_that("sparse sub formals", {
  expect_true(length(formals(sparse_sub)) >= 2L)
})

test_that("sparse crossprod formals", {
  expect_true(length(formals(sparse_crossprod)) >= 2L)
})

test_that("check returned class for add", {
  expect_s4_class({
    x <- as(c(0, 0, 0, 1, 2), "sparse_numeric")
    y <- as(c(1, 1, 0, 0, 4), "sparse_numeric")
    sparse_add(x, y)
  }, "sparse_numeric")
})

test_that("sparse_add", {
  result <- as(c(1, 1, 0, 1, 6), "sparse_numeric")
  expect_equal({
    x <- as(c(0, 0, 0, 1, 2), "sparse_numeric")
    y <- as(c(1, 1, 0, 0, 4), "sparse_numeric")
    sparse_add(x, y)
  }, result)
})

test_that("sparse add dense", {
  result <- as(c(2, 4, 6, 10, 12), "sparse_numeric")
  expect_equal({
    x <- as(c(1, 3, 4, 1, 2), "sparse_numeric")
    y <- as(c(1, 1, 2, 9, 10), "sparse_numeric")
    sparse_add(x, y)
  }, result)
})

test_that("all zero wrong length", {
  expect_error({
    x <- as(rep(0, 10), "sparse_numeric")
    y <- as(rep(0, 9), "sparse_numeric")
    sparse_add(x, y)
  })
})

## ---------------- NEW TESTS FOR HW6 METHODS (mean, norm, standardize) ----------------

test_that("mean generic exists", {
  expect_true(isGeneric("mean"))
})

test_that("mean method for sparse_numeric exists", {
  expect_no_error({
    getMethod("mean", "sparse_numeric")
  })
})

test_that("mean for sparse_numeric matches dense mean", {
  expect_equal({
    x <- c(0, 1, 0, 3, -2)
    s <- as(x, "sparse_numeric")
    methods::selectMethod("mean", "sparse_numeric")(s)
  }, {
    x <- c(0, 1, 0, 3, -2)
    mean(x)
  })
})

test_that("mean for empty sparse_numeric returns NaN", {
  expect_true({
    x <- new("sparse_numeric",
             value = numeric(0),
             pos = integer(0),
             length = 0L)
    m <- methods::selectMethod("mean", "sparse_numeric")(x)
    is.nan(m)
  })
})

test_that("norm generic exists", {
  expect_true(isGeneric("norm"))
})

test_that("norm method for sparse_numeric exists", {
  expect_no_error({
    getMethod("norm", "sparse_numeric")
  })
})

test_that("norm for sparse_numeric matches sqrt(sum(x^2))", {
  expect_equal({
    x <- c(0, 1, -2, 0, 4)
    s <- as(x, "sparse_numeric")
    norm(s)
  }, {
    x <- c(0, 1, -2, 0, 4)
    sqrt(sum(x^2))
  })
})

test_that("standardize generic exists", {
  expect_true(isGeneric("standardize"))
})

test_that("standardize method for sparse_numeric exists", {
  expect_no_error({
    getMethod("standardize", "sparse_numeric")
  })
})

test_that("standardize matches scale() on dense vector", {
  expect_equal({
    x <- c(0, 1, -2, 4, 0, 3)
    s <- as(x, "sparse_numeric")
    as(standardize(s), "numeric")
  }, {
    x <- c(0, 1, -2, 4, 0, 3)
    as.numeric(scale(x))
  })
})

test_that("standardize errors for length <= 1", {
  expect_error({
    x <- new("sparse_numeric",
             value = numeric(0),
             pos = integer(0),
             length = 1L)
    standardize(x)
  })
})

test_that("standardize errors for constant vector", {
  expect_error({
    x <- rep(5, 10)
    s <- as(x, "sparse_numeric")
    standardize(s)
  })
})

test_that("validity fails when positions are not strictly increasing", {
  expect_error({
    x <- new("sparse_numeric",
             value  = c(1, 2),
             pos    = c(2L, 2L),  # duplicate position
             length = 5L)
    validObject(x)
  })
})

test_that("validity fails when positions are out of bounds", {
  expect_error({
    x <- new("sparse_numeric",
             value  = 1,
             pos    = 6L,   # > length
             length = 5L)
    validObject(x)
  })
})

test_that("sparse_mult with no overlapping non-zeros returns all zeros", {
  expect_equal({
    x <- as(c(1, 0, 0, 0), "sparse_numeric")
    y <- as(c(0, 2, 3, 4), "sparse_numeric")
    as(sparse_mult(x, y), "numeric")
  }, {
    rep(0, 4)
  })
})

test_that("sparse_crossprod with no overlapping non-zeros is zero", {
  expect_equal({
    x <- as(c(1, 0, 0, 0), "sparse_numeric")
    y <- as(c(0, 2, 3, 4), "sparse_numeric")
    sparse_crossprod(x, y)
  }, 0)
})

test_that("operator + works the same as sparse_add", {
  expect_equal({
    x <- as(c(0, 0, 1, 2), "sparse_numeric")
    y <- as(c(1, 0, 3, 0), "sparse_numeric")
    x + y
  }, {
    x <- as(c(0, 0, 1, 2), "sparse_numeric")
    y <- as(c(1, 0, 3, 0), "sparse_numeric")
    sparse_add(x, y)
  })
})

test_that("operator - works the same as sparse_sub", {
  expect_equal({
    x <- as(c(0, 0, 1, 2), "sparse_numeric")
    y <- as(c(1, 0, 3, 0), "sparse_numeric")
    x - y
  }, {
    x <- as(c(0, 0, 1, 2), "sparse_numeric")
    y <- as(c(1, 0, 3, 0), "sparse_numeric")
    sparse_sub(x, y)
  })
})

test_that("operator * works the same as sparse_mult", {
  expect_equal({
    x <- as(c(0, 2, 1, 0), "sparse_numeric")
    y <- as(c(3, 0, 4, 0), "sparse_numeric")
    x * y
  }, {
    x <- as(c(0, 2, 1, 0), "sparse_numeric")
    y <- as(c(3, 0, 4, 0), "sparse_numeric")
    sparse_mult(x, y)
  })
})

test_that("length method returns correct value", {
  x <- c(0, 1, 0, 3, 0, 5)
  s <- as(x, "sparse_numeric")
  expect_equal(length(s), length(x))
})

test_that("show method runs and prints without error", {
  s <- as(c(0, 1, 0, 3), "sparse_numeric")
  expect_no_error(show(s))
})

test_that("plot method runs without error when there is overlap", {
  expect_no_error({
    x <- as(c(0, 1, 2, 0), "sparse_numeric")
    y <- as(c(0, 2, 3, 0), "sparse_numeric")
    methods::selectMethod("plot", c("sparse_numeric", "sparse_numeric"))(x, y)
  })
})

test_that("plot method runs without error when there is no overlap", {
  expect_no_error({
    x <- as(c(1, 0, 0, 0), "sparse_numeric")
    y <- as(c(0, 2, 3, 4), "sparse_numeric")
    methods::selectMethod("plot", c("sparse_numeric", "sparse_numeric"))(x, y)
  })
})

test_that("standardize branch where all entries are non-zero is covered", {
  expect_equal({
    x <- c(1, 2, 3, 4, 5)
    s <- as(x, "sparse_numeric")
    as(standardize(s), "numeric")
  }, {
    x <- c(1, 2, 3, 4, 5)
    as.numeric(scale(x))
  })
})