epanechnikov <- function(u) 0.75 * (abs(u) <= 1) * (1 - u^2)

local_polynomial <- function(x, y, h, degree = 1, derivative = 0) {
  grid <- sort(x)
  vapply(grid, function(center) {
    near <- abs(x - center) < h
    d <- x[near] - center
    design <- outer(d, 0:degree, "^")
    weighted <- (epanechnikov(d / h) / h) * design
    (solve(t(design) %*% weighted) %*% t(weighted) %*% y[near])[derivative + 1]
  }, 0)
}

cagc <- function(x, y) {
  data <- cbind(x, y)
  curve <- princurve::principal_curve(data)
  lambda <- curve$lambda
  span <- diff(range(lambda))
  widest <- 2 * max(diff(sort(lambda)))
  position <- order(curve$ord)

  h <- max(span / 10, widest)
  slope <- lapply(1:2, function(j) local_polynomial(lambda, curve$s[, j], h, degree = 2, derivative = 1))
  alpha <- atan2(slope[[1]], slope[[2]])[position]

  error <- rowSums((data - curve$s)^2)
  h <- 2.214 * KernSmooth::dpill(lambda, error, trim = 0.01)
  if (is.na(h)) h <- span / 5
  residual <- pmax(local_polynomial(lambda, error, max(h, widest))[position], 0)

  total <- var(lambda)
  v1 <- total * cos(alpha)^2 + residual * sin(alpha)^2
  v2 <- total * sin(alpha)^2 + residual * cos(alpha)^2
  covariance <- (total - residual) * sin(alpha) * cos(alpha)
  sqrt(mean((covariance / sqrt(v1 * v2))^2))
}
