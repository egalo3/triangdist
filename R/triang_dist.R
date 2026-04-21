#' Triangular Density
#' @param x quantiles
#' @param min lower limit (a)
#' @param max upper limit (b)
#' @param mode mode (c)
#' @return density
#' @export
dtriang <- function(x, min, max, mode) {
  if (any(min >= max)) stop("min must be less than max")
  if (any(mode < min | mode > max)) stop("mode must be in [min, max]")

  h <- 2 / (max - min)
  res <- numeric(length(x))

  for (i in seq_along(x)) {
    if (x[i] < min[i] || x[i] > max[i]) {
      res[i] <- 0
    } else if (mode[i] == min[i]) {
      # Caso especial: modo en el límite inferior
      if (x[i] == min[i]) {
        res[i] <- h[i]
      } else {
        res[i] <- h[i] * (max[i] - x[i]) / (max[i] - min[i])
      }
    } else if (mode[i] == max[i]) {
      # Caso especial: modo en el límite superior
      if (x[i] == max[i]) {
        res[i] <- h[i]
      } else {
        res[i] <- h[i] * (x[i] - min[i]) / (max[i] - min[i])
      }
    } else if (x[i] <= mode[i]) {
      res[i] <- h[i] * (x[i] - min[i]) / (mode[i] - min[i])
    } else {
      res[i] <- h[i] * (max[i] - x[i]) / (max[i] - mode[i])
    }
  }
  res
}

#' Triangular CDF
#' @param q quantiles
#' @param min lower limit
#' @param max upper limit
#' @param mode mode
#' @return cumulative probability
#' @export
ptriang <- function(q, min, max, mode) {
  if (any(min >= max)) stop("min must be less than max")
  if (any(mode < min | mode > max)) stop("mode must be in [min, max]")

  res <- numeric(length(q))

  for (i in seq_along(q)) {
    if (q[i] <= min[i]) {
      res[i] <- 0
    } else if (q[i] >= max[i]) {
      res[i] <- 1
    } else if (mode[i] == min[i]) {
      # Triangular con modo en el mínimo (decreciente)
      res[i] <- 1 - (max[i] - q[i])^2 / ((max[i] - min[i])^2)
    } else if (mode[i] == max[i]) {
      # Triangular con modo en el máximo (creciente)
      res[i] <- (q[i] - min[i])^2 / ((max[i] - min[i])^2)
    } else if (q[i] <= mode[i]) {
      res[i] <- (q[i] - min[i])^2 / ((max[i] - min[i]) * (mode[i] - min[i]))
    } else {
      res[i] <- 1 - (max[i] - q[i])^2 / ((max[i] - min[i]) * (max[i] - mode[i]))
    }
  }
  res
}

#' Triangular Quantile Function
#' @param p probabilities
#' @param min lower limit
#' @param max upper limit
#' @param mode mode
#' @return quantiles
#' @export
qtriang <- function(p, min, max, mode) {
  if (any(p < 0 | p > 1)) stop("p must be in [0,1]")
  if (any(min >= max)) stop("min must be less than max")
  if (any(mode < min | mode > max)) stop("mode must be in [min, max]")

  n <- max(length(p), length(min), length(max), length(mode))
  p <- rep(p, length.out = n)
  min <- rep(min, length.out = n)
  max <- rep(max, length.out = n)
  mode <- rep(mode, length.out = n)

  res <- numeric(n)

  for (i in seq_len(n)) {
    if (p[i] == 0) {
      res[i] <- min[i]
    } else if (p[i] == 1) {
      res[i] <- max[i]
    } else if (mode[i] == min[i]) {
      res[i] <- max[i] - sqrt((1 - p[i]) * (max[i] - min[i])^2)
    } else if (mode[i] == max[i]) {
      res[i] <- min[i] + sqrt(p[i] * (max[i] - min[i])^2)
    } else {
      denom <- max[i] - min[i]
      p_mode <- (mode[i] - min[i]) / denom
      if (p[i] <= p_mode) {
        res[i] <- min[i] + sqrt(p[i] * denom * (mode[i] - min[i]))
      } else {
        res[i] <- max[i] - sqrt((1 - p[i]) * denom * (max[i] - mode[i]))
      }
    }
  }
  res
}

#' Triangular Random Generation
#' @param n number of observations
#' @param min lower limit
#' @param max upper limit
#' @param mode mode
#' @return random sample
#' @export
rtriang <- function(n, min, max, mode) {
  u <- runif(n)
  qtriang(u, min, max, mode)
}
