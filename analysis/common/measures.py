CAGC = "Correlation_principal_curve"
SIGNED = {"bergsma_dassios_tau", "hoeffding_D", "hoeffding_refined"}

TESTS = {
    "CANOVA": "CANOVA",
    "EL": "Empirical likelihood",
    "HHG": "HHG",
    "KMERF": "KMERF",
    "Kallenberg_TS2": "Kallenberg TS2",
    "Kallenberg_V": "Kallenberg V",
    "MGC": "MGC",
    "TIC": "TIC",
    "Vexler": "Vexler",
}

FAMILIES = {
    "Rank": {
        "spearman": "Spearman ρ",
        "kendalltau": "Kendall τ",
        "hoeffding_D": "Hoeffding D",
        "hoeffding_refined": "Hoeffding (refined)",
        "Blomqvist": "Blomqvist β",
        "GoodmanKruskalGamma": "Goodman–Kruskal γ",
        "bergsma_dassios_tau": "Bergsma–Dassios τ*",
        "tabwil_rank": "TaBaWil (rank)",
        "XI_correlation": "Chatterjee ξ",
        "lancaster_correlation": "Lancaster correlation",
        "gcorrelation": "G-correlation",
        "integrated_rsquare_dependence": "IRD",
        "W2": "W2",
    },
    "Covariance": {
        "pearson": "Pearson r",
        "Maximum_Correlation_Coefficient_(ACE)": "Maximal correlation (ACE)",
        "gini": "Gini correlation",
        "Correlation_principal_curve": "CAGC (principal curve)",
        "ball_correlation": "Ball correlation",
        "taba": "TaBa",
        "tabwil": "TaBaWil",
        "nlcor": "nlcor",
    },
    "Information theory": {
        "mutual_information_discrete": "Mutual information (disc.)",
        "Maximal_Information_Coefficient": "MIC",
        "Generalized_Maximal_Information_Coefficient": "GMIC",
        "Linfoot_correlation": "Linfoot correlation",
    },
    "Copula": {
        "Randomized_Dependence_Coefficient": "RDC",
        "copula_correlation": "Copula correlation",
        "copula_statistic": "Copula statistic",
        "RCD": "RCD",
        "qad": "qad",
        "RMD_bkr": "RMD (BKR)",
        "RMD_dss": "RMD (DSS)",
        "RMD_kendall": "RMD (Kendall)",
        "RMD_spearman": "RMD (Spearman)",
        "RMD_zeta1": "RMD (ζ1)",
    },
    "Kernel / distance": {
        "Hilbert_Schmidt_Independence_Criterion": "HSIC",
        "Distance_Correlation_euclidian": "Distance correlation",
    },
    "Other": {
        "GoodmanKruskalTau": "Goodman–Kruskal τ",
        "average_Local_Density_Gap": "aLDG",
    },
}

ALIASES = {
    "ACE": "Maximum_Correlation_Coefficient_(ACE)",
    "CorGC": "Correlation_principal_curve",
    "GMIC": "Generalized_Maximal_Information_Coefficient",
    "HSIC_gaussian": "Hilbert_Schmidt_Independence_Criterion",
    "Linfoot correlation": "Linfoot_correlation",
    "XICOR": "XI_correlation",
    "aLDG": "average_Local_Density_Gap",
    "ball": "ball_correlation",
    "ccor": "copula_correlation",
    "gcor": "gcorrelation",
    "irdc": "integrated_rsquare_dependence",
    "lancor": "lancaster_correlation",
}

LABELS = {m: label for members in FAMILIES.values() for m, label in members.items()} | TESTS
FAMILY = {m: family for family, members in FAMILIES.items() for m in members}
