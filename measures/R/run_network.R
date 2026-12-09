library(parallel)

TFS <- c(ecoli = 334, insilico = 195)
SEED <- 42

script <- normalizePath(sub("--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)), winslash = "/")
HERE <- dirname(script)
DATA <- Sys.getenv("GRN_DATA", file.path(dirname(dirname(HERE)), "data"))
SOURCES <- setdiff(list.files(HERE, "[.]R$", full.names = TRUE), script)
for (path in SOURCES) source(path)

parse_args <- function(args) {
  opts <- list(network = "ecoli", jobs = max(1, detectCores() - 1), tfs = Inf, targets = Inf, pairs = Inf)
  opts$pvalues <- "--pvalues" %in% args
  args <- args[args != "--pvalues"]
  while (length(args) && startsWith(args[1], "--")) {
    name <- substring(args[1], 3)
    opts[[name]] <- if (is.numeric(opts[[name]])) as.numeric(args[2]) else args[2]
    args <- args[-(1:2)]
  }
  opts$measures <- args
  opts
}

index <- function(gene) as.integer(sub("G", "", gene))
pair_seed <- function(tf, gene) SEED + 100000 * index(tf) + index(gene)

read_table <- function(network, filename) {
  as.data.frame(read.delim(file.path(DATA, network, filename), check.names = FALSE))
}

score_row <- function(tf, name, genes, size) {
  x <- EXPRESSION[[tf]]
  is_test <- name %in% STATISTICS
  f <- if (is_test) STATISTIC else if (name == "RMD") rmd else MEASURES[[name]]
  values <- lapply(seq_along(genes), function(j) {
    if (genes[j] == tf) return(rep(if (is_test) NA else 1, size))
    set.seed(if (is_test) j else pair_seed(tf, genes[j]))
    result <- NULL
    sink <- capture.output(result <- tryCatch(as.numeric(f(x, EXPRESSION[[genes[j]]])), error = function(e) NA))
    c(result, rep(NA, size))[seq_len(size)]
  })
  do.call(rbind, values)
}

start_cluster <- function(jobs, variables) {
  cluster <- makeCluster(jobs)
  clusterCall(cluster, function(paths) for (path in paths) source(path), SOURCES)
  clusterExport(cluster, variables)
  cluster
}

score_matrix <- function(name, opts) {
  filename <- if (name %in% DISCRETE) "expression_discrete.tsv" else "expression.tsv"
  EXPRESSION <<- read_table(opts$network, filename)
  positive <- opts$network == "insilico" || name %in% c(STATISTICS, "RMD", "average_Local_Density_Gap")
  genes <- if (positive) readLines(file.path(DATA, opts$network, "targets.txt")) else names(EXPRESSION)
  genes <- head(genes, min(length(genes), opts$targets))
  tfs <- paste0("G", seq_len(min(TFS[[opts$network]], opts$tfs)))
  if (name %in% STATISTICS) STATISTIC <<- statistic_function(name, EXPRESSION[["G92"]], EXPRESSION[["G2"]])

  outputs <- if (name == "RMD") paste0("RMD_", RMD) else c(name, paste0(name, "_significance"))
  variables <- c("EXPRESSION", "SEED", "index", "pair_seed", "score_row", if (name %in% STATISTICS) "STATISTIC")
  cluster <- start_cluster(min(opts$jobs, length(tfs)), variables)
  rows <- parLapplyLB(cluster, tfs, score_row, name, genes, length(outputs), chunk.size = 1)
  stopCluster(cluster)
  for (k in seq_along(outputs)) {
    values <- do.call(rbind, lapply(rows, function(row) row[, k]))
    empty <- all(is.na(values) | values == 1)
    if (empty && k == 1) warning(name, " returned no values", call. = FALSE)
    if (empty) next
    colnames(values) <- genes
    table <- cbind(TF = tfs, as.data.frame(values, check.names = FALSE))
    writexl::write_xlsx(table, file.path(opts$output, paste0("Result_", outputs[k], ".xlsx")))
  }
}

test_pair <- function(i, name) {
  tf <- PAIRS$TF[i]
  gene <- PAIRS$target[i]
  set.seed(pair_seed(tf, gene))
  tryCatch(as.numeric(TESTS[[name]](EXPRESSION[[tf]], EXPRESSION[[gene]])), error = function(e) NA)
}

test_pairs <- function(name, opts) {
  EXPRESSION <<- read_table(opts$network, "expression.tsv")
  gold <- read_table(opts$network, "gold_standard.tsv")
  gold <- gold[gold$label == 1 & gold$TF != gold$target, ]
  PAIRS <<- head(gold, min(nrow(gold), opts$pairs))
  cluster <- start_cluster(min(opts$jobs, nrow(PAIRS)), c("EXPRESSION", "PAIRS", "SEED", "index", "pair_seed"))
  p <- unlist(parLapplyLB(cluster, seq_len(nrow(PAIRS)), test_pair, name, chunk.size = 1))
  stopCluster(cluster)
  table <- data.frame(Fator = PAIRS$TF, Gene = PAIRS$target, p_value = p)
  writexl::write_xlsx(table, file.path(opts$output, paste0("Result_", name, "_significance.xlsx")))
}

opts <- parse_args(commandArgs(trailingOnly = TRUE))
if (is.null(opts$output)) {
  opts$output <- file.path(DATA, opts$network, if (opts$pvalues) "pairs" else "scores")
}
dir.create(opts$output, recursive = TRUE, showWarnings = FALSE)
run <- if (opts$pvalues) test_pairs else score_matrix
everything <- if (opts$pvalues) names(TESTS) else c(names(MEASURES), "RMD", STATISTICS)
for (name in if (length(opts$measures)) opts$measures else everything) {
  run(name, opts)
  cat(name, "\n")
}
