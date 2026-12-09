options(repos = c(CRAN = "https://packagemanager.posit.co/cran/2026-12-01"), timeout = 600)

cran <- c(
  "acepack", "Ball", "correlation", "DescTools", "FORD", "ggplot2", "KernSmooth", "lancor", "minerva", "princurve", "qad",
  "RDM", "remotes", "Taba", "testforDEP", "wdm", "writexl", "XICOR"
)
archive <- "https://cran.r-project.org/src/contrib/Archive"
archived <- c(
  HHG = file.path(archive, "HHG/HHG_2.3.7.tar.gz"),
  independence = file.path(archive, "independence/independence_1.0.1.tar.gz"),
  GiniDecompLY = file.path(archive, "GiniDecompLY/GiniDecompLY_1.0.1.tar.gz")
)
github <- c(
  aLDG = "JINJINT/aLDG@6565ff125bf799fa3e943db34414a3b942d220d0",
  canova = "liyistat/canova@5f0ea84eb25e53b6f13f3abaeb687db96c56fd79",
  rcd = "liyi-1989/rcd@30f9c19fe81e51c56dc48199f5c3fb2a98736fef"
)
local <- c(nlcor = "nlcor_2.3.tar.gz", rankPatterns = "rankPatterns_1.0.tar.gz")

script <- sub("--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
folder <- if (length(script)) dirname(script) else "."
missing <- function(packages) packages[!vapply(packages, requireNamespace, TRUE, quietly = TRUE)]

install.packages(missing(cran))
for (p in missing(names(archived))) try(remotes::install_url(archived[[p]], upgrade = "never"))
for (p in missing(names(github))) try(remotes::install_github(github[[p]], upgrade = "never"))
for (p in missing(names(local))) install.packages(file.path(folder, local[[p]]), repos = NULL, type = "source")

failed <- missing(c(cran, names(archived), names(github), names(local)))
if (length(failed)) stop("packages not installed: ", paste(failed, collapse = ", "))
message("all packages installed")
