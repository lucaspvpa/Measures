canova_statistic <- function(x, y, shuffles = 100) {
  squared_steps <- function(o) sum(diff(y[o])^2)
  w <- if (anyDuplicated(x)) {
    mean(replicate(shuffles, squared_steps(order(rank(x, ties.method = "random")))))
  } else {
    squared_steps(order(x))
  }
  1 - w / (2 * var(y) * (length(y) - 1))
}
