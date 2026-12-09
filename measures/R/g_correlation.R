g_correlation <- function(x, y, train_ratio = 0.6) {
  n <- length(x)
  train <- sample(seq_len(n), floor(train_ratio * n))
  threshold <- median(y[train])
  sorted <- sort(x[train])
  cuts <- (head(sorted, -1) + tail(sorted, -1)) / 2
  x <- x[-train]
  y <- y[-train]
  hits <- vapply(cuts, function(cut) sum(x <= cut & y < threshold) + sum(x > cut & y > threshold), 0)
  max(hits, length(x) - hits) / length(x)
}
