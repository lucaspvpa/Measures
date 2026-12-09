MEASURES <- list(
  "Maximum_Correlation_Coefficient_(ACE)" = function(x, y) {
    test <- acepack::acetest(cbind(y, x))
    c(test$ace, test$pval)
  },
  Blomqvist = function(x, y) {
    test <- correlation::cor_test(data.frame(x, y), "x", "y", method = "blomqvist", ci = 0.95, verbose = FALSE)
    c(test$r, test$p)
  },
  gini = function(x, y) GiniDecompLY::gini_corr(x, y),
  Maximal_Information_Coefficient = function(x, y) minerva::mine_stat(x, y, alpha = 0.6, C = 15, measure = "mic"),
  Generalized_Maximal_Information_Coefficient = function(x, y) {
    minerva::mine_stat(x, y, alpha = 0.6, C = 15, measure = "gmic")
  },
  RCD = function(x, y) rcd::rcd(x, y, method = "kde"),
  taba = function(x, y) taba(x, y, "taba"),
  tabwil = function(x, y) taba(x, y, "tabwil"),
  tabwil_rank = function(x, y) taba(x, y, "tabwilrank"),
  W2 = function(x, y) {
    test <- rankPatterns::incSubseq_pval(x, y, k = 9, m = 1000, ysign = "both")
    c(test$coexp_meas, test$p_val)
  },
  XI_correlation = function(x, y) {
    test <- XICOR::xicor(x, y, pvalue = TRUE)
    c(test$xi, test$pval)
  },
  average_Local_Density_Gap = function(x, y) aLDG::bidep(x, y, methods = "aLDG")[[1]],
  ball_correlation = function(x, y) c(Ball::bcor(x, y), Ball::bcov.test(x, y)$p.value),
  bergsma_dassios_tau = function(x, y) {
    test <- independence::tau.star.test(x, y)
    c(1.5 * test$Tn, test$p.value)
  },
  hoeffding_D = function(x, y) {
    test <- independence::hoeffding.D.test(x, y)
    c(30 * test$Dn, test$p.value)
  },
  hoeffding_refined = function(x, y) {
    test <- independence::hoeffding.refined.test(x, y)
    c(90 * test$Rn, test$p.value)
  },
  integrated_rsquare_dependence = function(x, y) FORD::irdc_simple(y, x),
  lancaster_correlation = function(x, y) {
    test <- lancor::lcor.test(x, y)
    c(test$lcor, test$pval)
  },
  nlcor = function(x, y) {
    test <- nlcor::nlcor(x, y, plt = FALSE)
    c(test$cor.estimate, test$adjusted.p.value)
  },
  qad = function(x, y) {
    test <- qad::qad(x, y, print = FALSE)
    c(test$`q(X,Y)`, test$results$p.values[1])
  },
  copula_correlation = function(x, y) copula_correlation(x, y),
  copula_statistic = function(x, y) copula_statistic(x, y),
  Correlation_principal_curve = function(x, y) cagc(x, y),
  gcorrelation = function(x, y) g_correlation(x, y),
  GoodmanKruskalTau = function(x, y) DescTools::GoodmanKruskalTau(y, x),
  GoodmanKruskalGamma = function(x, y) DescTools::GoodmanKruskalGamma(x, y)
)

RMD <- c("spearman", "kendall", "dss", "bkr", "zeta1")

rmd <- function(x, y) {
  values <- RDM::rdm(cbind(x, y), method = "all", bandwidth_method = "cv", bandwidth_parameter = c(0.25, 0.5))
  unlist(values[RMD])
}

taba <- function(x, y, method) {
  test <- Taba::taba.test(x, y, method = method)
  c(test$correlation, test$p.value)
}

DISCRETE <- c("GoodmanKruskalTau", "GoodmanKruskalGamma")

TEST_FOR_DEP <- c(Kallenberg_V = "V", Kallenberg_TS2 = "TS2", Vexler = "VEXLER", EL = "EL")
P_OPTIONS <- list(list(p.opt = "table"), list(p.opt = "dist"), list(p.opt = "MC", num.MC = 100))

dependence_statistic <- function(x, y, test, option) {
  as.numeric(do.call(testforDEP::testforDEP, c(list(x = x, y = y, test = test), option))@TS)
}

working_option <- function(x, y, test) {
  for (option in P_OPTIONS) {
    value <- tryCatch(dependence_statistic(x, y, test, option), error = function(e) NULL)
    if (!is.null(value)) return(option)
  }
  list()
}

STATISTICS <- c(names(TEST_FOR_DEP), "CANOVA", "TIC")

statistic_function <- function(name, x, y) {
  if (name == "CANOVA") return(canova_statistic)
  if (name == "TIC") return(tic)
  test <- TEST_FOR_DEP[[name]]
  option <- working_option(x, y, test)
  function(x, y) dependence_statistic(x, y, test, option)
}

tic <- function(x, y) minerva::mine(x, y)$TIC

tic_test <- function(x, y, permutations = 1000) {
  observed <- tic(x, y)
  count <- sum(replicate(permutations, tic(x, sample(y)) >= observed))
  c(observed, (count + 1) / (permutations + 1))
}

TESTS <- list(
  TIC = function(x, y) tic_test(x, y)[2],
  CANOVA = function(x, y) canova::canova(x, y)[1],
  EL = function(x, y) testforDEP::testforDEP(x, y, test = "EL")@p_value,
  Vexler = function(x, y) testforDEP::testforDEP(x, y, test = "VEXLER")@p_value,
  Kallenberg_V = function(x, y) testforDEP::testforDEP(x, y, test = "V")@p_value,
  Kallenberg_TS2 = function(x, y) testforDEP::testforDEP(x, y, test = "TS2")@p_value
)
