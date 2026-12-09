copula_density_distance <- function(x, y, m = 200) {
  n <- length(x)
  u <- rank(x) / (n + 1)
  v <- rank(y) / (n + 1)
  h <- 0.25 * n^(-1 / 4)
  grid <- seq_len(m) / (m + 1)
  density <- matrix(0, m, m)
  for (k in seq_len(n)) {
    rows <- abs(u[k] - grid) <= h
    cols <- abs(v[k] - grid) <= h
    density[rows, cols] <- density[rows, cols] + 1
  }
  sum(abs(density / (4 * n * h^2) - 1)) / (2 * m^2)
}

minimum_distance <- function(n) {
  k <- ceiling(0.5 * n^(-1 / 4) * (n + 1))
  y <- unlist(lapply(seq_len(k), function(i) i + k * (0:floor(n / k))))
  copula_density_distance(seq_len(n), y[y <= n])
}

copula_bounds <- new.env()

copula_correlation <- function(x, y) {
  n <- length(x)
  key <- as.character(n)
  if (is.null(copula_bounds[[key]])) {
    copula_bounds[[key]] <- c(minimum_distance(n), copula_density_distance(seq_len(n), seq_len(n)))
  }
  bounds <- copula_bounds[[key]]
  (copula_density_distance(x, y) - bounds[1]) / (bounds[2] - bounds[1])
}
