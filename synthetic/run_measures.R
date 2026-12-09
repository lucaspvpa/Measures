library(parallel)

script <- normalizePath(sub("--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)), winslash = "/")
HERE <- dirname(script)
ROOT <- dirname(HERE)
DATA <- Sys.getenv("GRN_DATA", file.path(ROOT, "data"))
SOURCES <- list.files(file.path(ROOT, "measures", "R"), "[.]R$", full.names = TRUE)
SOURCES <- SOURCES[basename(SOURCES) != "run_network.R"]
TARGETS <- c("y", "y_noise_0.3", "y_noise_0.65", "y_noise_1.0", "y_noise_1.65")
for (path in SOURCES) source(path)

args <- commandArgs(trailingOnly = TRUE)
opts <- list(n = "50", replicates = "1000", jobs = as.character(max(1, detectCores() - 1)), functions = "")
while (length(args) && startsWith(args[1], "--")) {
  opts[[substring(args[1], 3)]] <- args[2]
  args <- args[-(1:2)]
}

find_members <- function(n) {
  archives <- list.files(file.path(HERE, "data"), sprintf("^simulated_n%s(_.*)?[.]zip$", n), full.names = TRUE)
  do.call(rbind, lapply(archives, function(path) {
    member <- unzip(path, list = TRUE)$Name
    data.frame(archive = path, member = member, name = sub("[.]csv$", "", basename(member)))
  }))
}

measure_replicate <- function(block, name) {
  f <- if (name == "RMD") rmd else if (name == "TIC") tic_test else MEASURES[[name]]
  if (startsWith(name, "Maximum")) f <- function(x, y) MEASURES[[name]](y, x)
  set.seed(block$simulation[1])
  size <- if (name == "RMD") length(RMD) else 2
  lapply(TARGETS, function(target) {
    result <- NA
    sink <- capture.output(
      result <- tryCatch(as.numeric(f(block$x, block[[target]])), error = function(e) NA)
    )
    c(result, rep(NA, size))[seq_len(size)]
  })
}

write_result <- function(values, folder, name) {
  if (all(is.na(values[TARGETS]))) return(invisible())
  path <- file.path(DATA, "synthetic", paste0("n", opts$n), folder)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  write.csv(values, file.path(path, paste0(name, ".csv")), row.names = FALSE)
}

members <- find_members(opts$n)
if (nzchar(opts$functions)) members <- members[members$name %in% strsplit(opts$functions, ",")[[1]], ]
cluster <- makeCluster(as.integer(opts$jobs))
invisible(clusterCall(cluster, function(paths) for (path in paths) source(path), SOURCES))
clusterExport(cluster, "TARGETS")

run_measure <- function(name) {
  outputs <- if (name == "RMD") paste0("RMD_", RMD) else rep(name, 2)
  folders <- if (name == "RMD") rep("measure", length(RMD)) else c("measure", "test")
  tables <- vector("list", length(outputs))
  for (i in seq_len(nrow(members))) {
    data <- read.csv(unz(members$archive[i], members$member[i]), check.names = FALSE)
    data <- data[data$simulation < as.integer(opts$replicates), ]
    blocks <- split(data, data$simulation)
    rows <- parLapply(cluster, blocks, measure_replicate, name)
    for (k in seq_along(outputs)) {
      values <- t(vapply(rows, function(row) vapply(row, `[`, 0, k), numeric(length(TARGETS))))
      colnames(values) <- TARGETS
      part <- data.frame(`function` = members$name[i], simulation = as.integer(names(blocks)), values, check.names = FALSE)
      tables[[k]] <- rbind(tables[[k]], part)
    }
  }
  for (k in seq_along(outputs)) write_result(tables[[k]], folders[k], outputs[k])
  cat(name, "\n")
}

names <- setdiff(names(MEASURES), DISCRETE)
for (name in if (length(args)) args else c(names, "RMD", "TIC")) run_measure(name)
stopCluster(cluster)
