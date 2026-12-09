relative_distance <- function(cop, product, lower, upper) {
  if (cop > product) {
    (cop - product) / (upper - product)
  } else if (cop < product) {
    (product - cop) / (product - lower)
  } else {
    0
  }
}

copula_statistic <- function(x, y) {
  n <- length(x)
  o <- order(x, y)
  u <- rank(x[o], ties.method = "random") / (n + 1)
  v <- rank(y[o], ties.method = "random") / (n + 1)
  cop <- vapply(seq_len(n), function(i) sum(u[i] >= u[1:i] & v[i] >= v[1:i]) / (n + 1), 0)
  upper <- pmin(u, v)
  lower <- pmax(u + v - 1, 0)
  product <- u * v
  same <- function(a, b) round(a, 2) == round(b, 2)
  at_bound <- function(i) cop[i] == upper[i] || cop[i] == lower[i]

  previous <- if (cop[1] == product[1] && !at_bound(1) && cop[1] != cop[2]) 0 else 1
  independent <- mean(abs(diff(cop))) > 0.12
  score <- 0
  domain <- cop[1]
  for (i in 2:n) {
    domain <- c(domain, cop[i])
    size <- length(domain)
    if (is.unsorted(domain) && is.unsorted(rev(domain))) {
      p <- i - 1
      j <- if (cop[p] == cop[i - 2]) i - 2 else p
      w <- relative_distance(cop[j], product[j], lower[j], upper[j])
      if (size > 4) {
        on_bound <- same(cop[p], upper[p]) || same(cop[p], lower[p]) || cop[p] == 1 / (n + 1)
        flat <- cop[i] == cop[i - 2] || cop[p] == cop[i - 2]
        degenerate <- same(product[p], upper[p]) || same(product[p], lower[p])
        if (on_bound || flat || degenerate) w <- 1
      }
      if (same(cop[p], product[p]) && independent) w <- 0
      score <- score + (size - 1) * (w + previous) / 2
      previous <- w
      domain <- cop[i]
    } else if (i == n) {
      w <- relative_distance(cop[i], product[i], lower[i], upper[i])
      if (at_bound(i - 1) && size >= 4) w <- 1
      score <- score + (size - 1) * (w + previous) / 2
    }
  }
  (score + 1) / n
}
