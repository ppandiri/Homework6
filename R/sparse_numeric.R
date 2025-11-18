#' Internal imports for sparseNumeric package
#'
#' @name sparseNumeric-internal
#' @keywords internal
#' @import methods
#' @importFrom graphics plot
NULL

#' sparse_numeric S4 class
#'
#' @description S4 class representing a sparse numeric vector.
#'
#' @slot value Numeric vector of non-zero values.
#' @slot pos Integer vector giving the positions of non-zero values.
#' @slot length Integer giving the total length of the full vector.
#'
#' @exportClass sparse_numeric
setClass(
  Class = "sparse_numeric",
  slots = c(
    value  = "numeric",
    pos    = "integer",
    length = "integer"
  )
)

setValidity("sparse_numeric", function(object) {
  if (length(object@length) != 1L)
    return("The length slot must be a single integer.")
  if (object@length < 0L)
    return("The length must be non-negative.")
  if (length(object@value) != length(object@pos))
    return("value and pos must have the same length.")
  if (length(object@pos) > 0L) {
    if (any(object@pos < 1L) || any(object@pos > object@length))
      return("Positions must fall within 1:length.")
    if (any(diff(object@pos) <= 0L))
      return("Positions must be strictly increasing.")
  }
  TRUE
})

#' Coerce numeric to sparse_numeric
#'
#' @name coerce-numeric-sparse_numeric
#' @description Convert a dense numeric vector to a sparse_numeric vector.
#'
#' @param from A numeric vector.
#'
#' @return A sparse_numeric object.
#'
#' @aliases coerce,numeric,sparse_numeric-method
#' @exportMethod coerce
setAs("numeric", "sparse_numeric", function(from) {
  nz <- which(from != 0)
  new("sparse_numeric",
      value  = from[nz],
      pos    = as.integer(nz),
      length = as.integer(length(from)))
})

#' Coerce sparse_numeric to numeric
#'
#' @name coerce-sparse_numeric-numeric
#' @description Convert a sparse_numeric vector to a dense numeric vector.
#'
#' @param from A sparse_numeric object.
#'
#' @return A numeric vector.
#'
#' @aliases coerce,sparse_numeric,numeric-method
#' @exportMethod coerce
setAs("sparse_numeric", "numeric", function(from) {
  out <- numeric(from@length)
  if (length(from@pos) > 0L) out[from@pos] <- from@value
  out
})


#' sparse_add generic
#'
#' @name sparse_add
#' @description Generic for sparse vector addition.
#'
#' @param x A sparse_numeric object.
#' @param y A sparse_numeric object.
#'
#' @export
setGeneric("sparse_add", function(x, y) standardGeneric("sparse_add"))

#' sparse_sub generic
#'
#' @name sparse_sub
#' @description Generic for sparse vector subtraction.
#'
#' @param x A sparse_numeric object.
#' @param y A sparse_numeric object.
#'
#' @export
setGeneric("sparse_sub", function(x, y) standardGeneric("sparse_sub"))

#' sparse_mult generic
#'
#' @name sparse_mult
#' @description Generic for sparse vector elementwise multiplication.
#'
#' @param x A sparse_numeric object.
#' @param y A sparse_numeric object.
#'
#' @export
setGeneric("sparse_mult", function(x, y) standardGeneric("sparse_mult"))

#' sparse_crossprod generic
#'
#' @name sparse_crossprod
#' @description Generic for sparse vector crossproduct (dot product).
#'
#' @param x A sparse_numeric object.
#' @param y A sparse_numeric object.
#'
#' @export
setGeneric("sparse_crossprod", function(x, y) standardGeneric("sparse_crossprod"))

#' sparse_add method for sparse_numeric
#'
#' @description Add two sparse_numeric vectors.
#'
#' @param x A sparse_numeric object.
#' @param y A sparse_numeric object.
#'
#' @return A sparse_numeric object containing the sum.
#'
#' @exportMethod sparse_add
setMethod("sparse_add",
          signature(x = "sparse_numeric", y = "sparse_numeric"),
          function(x, y) {
            if (x@length != y@length) stop("length mismatch.")
            all_pos <- sort(unique(c(x@pos, y@pos)))
            xv <- numeric(length(all_pos))
            yv <- numeric(length(all_pos))
            xv[match(x@pos, all_pos)] <- x@value
            yv[match(y@pos, all_pos)] <- y@value
            val <- xv + yv
            keep <- val != 0
            new("sparse_numeric",
                value  = val[keep],
                pos    = as.integer(all_pos[keep]),
                length = x@length)
          })

#' sparse_sub method for sparse_numeric
#'
#' @description Subtract one sparse_numeric vector from another.
#'
#' @param x A sparse_numeric object.
#' @param y A sparse_numeric object.
#'
#' @return A sparse_numeric object containing the difference.
#'
#' @exportMethod sparse_sub
setMethod("sparse_sub",
          signature(x = "sparse_numeric", y = "sparse_numeric"),
          function(x, y) {
            if (x@length != y@length) stop("length mismatch.")
            all_pos <- sort(unique(c(x@pos, y@pos)))
            xv <- numeric(length(all_pos))
            yv <- numeric(length(all_pos))
            xv[match(x@pos, all_pos)] <- x@value
            yv[match(y@pos, all_pos)] <- y@value
            val <- xv - yv
            keep <- val != 0
            new("sparse_numeric",
                value  = val[keep],
                pos    = as.integer(all_pos[keep]),
                length = x@length)
          })

#' sparse_mult method for sparse_numeric
#'
#' @description Multiply two sparse_numeric vectors elementwise.
#'
#' @param x A sparse_numeric object.
#' @param y A sparse_numeric object.
#'
#' @return A sparse_numeric object with elementwise products.
#'
#' @exportMethod sparse_mult
setMethod("sparse_mult",
          signature(x = "sparse_numeric", y = "sparse_numeric"),
          function(x, y) {
            if (x@length != y@length) stop("length mismatch.")
            common <- intersect(x@pos, y@pos)
            if (length(common) == 0L)
              return(new("sparse_numeric",
                         value  = numeric(0),
                         pos    = integer(0),
                         length = x@length))
            xv <- x@value[match(common, x@pos)]
            yv <- y@value[match(common, y@pos)]
            val <- xv * yv
            keep <- val != 0
            new("sparse_numeric",
                value  = val[keep],
                pos    = as.integer(common[keep]),
                length = x@length)
          })

#' sparse_crossprod method for sparse_numeric
#'
#' @description Compute the sparse crossproduct (dot product).
#'
#' @param x A sparse_numeric object.
#' @param y A sparse_numeric object.
#'
#' @return A numeric scalar.
#'
#' @exportMethod sparse_crossprod
setMethod("sparse_crossprod",
          signature(x = "sparse_numeric", y = "sparse_numeric"),
          function(x, y) {
            if (x@length != y@length) stop("length mismatch.")
            common <- intersect(x@pos, y@pos)
            if (length(common) == 0L) return(0)
            sum(x@value[match(common, x@pos)] *
                  y@value[match(common, y@pos)])
          })

#' '+' method for sparse_numeric
#'
#' @description Add two sparse_numeric objects using the + operator.
#'
#' @param e1 A sparse_numeric object.
#' @param e2 A sparse_numeric object.
#'
#' @return A sparse_numeric object.
#'
#' @exportMethod +
setMethod("+", signature(e1 = "sparse_numeric", e2 = "sparse_numeric"),
          function(e1, e2) sparse_add(e1, e2))

#' '-' method for sparse_numeric
#'
#' @description Subtract two sparse_numeric objects using the - operator.
#'
#' @param e1 A sparse_numeric object.
#' @param e2 A sparse_numeric object.
#'
#' @return A sparse_numeric object.
#'
#' @exportMethod -
setMethod("-", signature(e1 = "sparse_numeric", e2 = "sparse_numeric"),
          function(e1, e2) sparse_sub(e1, e2))

#' '*' method for sparse_numeric
#'
#' @description Multiply two sparse_numeric objects using the * operator.
#'
#' @param e1 A sparse_numeric object.
#' @param e2 A sparse_numeric object.
#'
#' @return A sparse_numeric object.
#'
#' @exportMethod *
setMethod("*", signature(e1 = "sparse_numeric", e2 = "sparse_numeric"),
          function(e1, e2) sparse_mult(e1, e2))

#' show method for sparse_numeric
#'
#' @description Show method for sparse_numeric objects.
#'
#' @param object A sparse_numeric object.
#'
#' @return Invisibly returns NULL after printing a summary.
#'
#' @exportMethod show
setMethod("show", "sparse_numeric", function(object) {
  cat("An object of class sparse_numeric\n")
  cat("Length:", object@length, "\n")
  cat("Non-zero entries:", length(object@value), "\n")
  if (length(object@value) > 0L)
    print(data.frame(pos = object@pos, value = object@value), row.names = FALSE)
})

#' plot method for sparse_numeric
#'
#' @description Plot overlapping non-zero entries of two sparse_numeric vectors.
#'
#' @details Produces a scatterplot of values at positions where both vectors
#' have non-zero entries. If no positions overlap, a placeholder plot is shown.
#'
#' @param x A sparse_numeric object.
#' @param y A sparse_numeric object.
#' @param ... Additional graphical parameters.
#'
#' @return Invisibly returns NULL.
#'
#' @exportMethod plot
setMethod("plot",
          signature(x = "sparse_numeric", y = "sparse_numeric"),
          function(x, y, ...) {
            if (x@length != y@length) stop("length mismatch.")
            common <- intersect(x@pos, y@pos)
            if (length(common) == 0L) {
              plot(NA, xlim = c(0, 1), ylim = c(0, 1))
              return(invisible(NULL))
            }
            xv <- x@value[match(common, x@pos)]
            yv <- y@value[match(common, y@pos)]
            plot(xv, yv, ...)
            invisible(NULL)
          })

#' length method for sparse_numeric
#'
#' @description Length of a sparse_numeric object.
#'
#' @param x A sparse_numeric object.
#'
#' @return Integer length.
#'
#' @exportMethod length
setMethod("length", "sparse_numeric", function(x) x@length)

#' mean method for sparse_numeric
#'
#' @description Mean of a sparse_numeric vector, including zero entries.
#'
#' @param x A sparse_numeric object.
#' @param ... Ignored.
#'
#' @return A numeric scalar.
#'
#' @exportMethod mean
setMethod("mean", "sparse_numeric", function(x, ...) {
  if (x@length == 0L) return(NaN)
  sum(x@value) / x@length
})

#' norm generic
#'
#' @name norm
#' @description Generic for computing a norm.
#'
#' @param x An object.
#' @param ... Additional arguments.
#'
#' @export
setGeneric("norm", function(x, ...) standardGeneric("norm"))

#' norm method for sparse_numeric
#'
#' @description Euclidean (L2) norm of a sparse_numeric vector.
#'
#' @param x A sparse_numeric object.
#' @param ... Ignored.
#'
#' @return A numeric scalar giving the norm.
#'
#' @exportMethod norm
setMethod("norm", "sparse_numeric", function(x, ...) {
  sqrt(sum(x@value^2))
})

#' standardize generic
#'
#' @name standardize
#' @description Generic for standardizing an object.
#'
#' @param x An object.
#' @param ... Additional arguments.
#'
#' @export
setGeneric("standardize", function(x, ...) standardGeneric("standardize"))

#' standardize method for sparse_numeric
#'
#' @description Standardize a sparse_numeric vector.
#'
#' @details Computes (x - mean) / sd over all entries including zeros.
#'
#' @param x A sparse_numeric object.
#' @param ... Ignored.
#'
#' @return A sparse_numeric object.
#'
#' @exportMethod standardize
setMethod("standardize", "sparse_numeric", function(x, ...) {
  n <- x@length
  if (n <= 1L) stop("Cannot standardize length <= 1.")
  
  mu <- sum(x@value) / n
  sumsq <- sum(x@value^2)
  ss <- sumsq - n * mu^2
  if (ss < 0) ss <- 0
  sd <- sqrt(ss / (n - 1))
  if (sd == 0) stop("Standard deviation is zero.")
  
  pos <- x@pos
  val <- x@value
  
  nz_std   <- (val - mu) / sd
  zero_std <- (-mu) / sd
  
  if (length(pos) < n) {
    zeros     <- setdiff(seq_len(n), pos)
    values    <- c(nz_std, rep(zero_std, length(zeros)))
    positions <- c(pos, zeros)
  } else {
    values    <- nz_std
    positions <- pos
  }
  
  keep      <- values != 0
  values    <- values[keep]
  positions <- positions[keep]
  
  ord       <- order(positions)
  positions <- positions[ord]
  values    <- values[ord]
  
  new("sparse_numeric",
      value  = values,
      pos    = as.integer(positions),
      length = n)
})
