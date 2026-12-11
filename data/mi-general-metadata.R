list(B = 3000L, seed = 20261165L, m = 20L, maxit = 10L, scenario = "General",
    config = list(n = 1000L, mu = c(BMI = 27, SBP = 135), sigma = c(BMI = 4,
    SBP = 15), rho = 0.6, seed_data = 20261124L, seed_missing = structure(20261125:20261127, names = c("MCAR",
    "MAR", "MNAR")), seed_impute = structure(20261135:20261137, names = c("MCAR",
    "MAR", "MNAR")), p_mcar = 0.35, mar = c(intercept = -13,
    BMI = 0.45), mnar = c(intercept = -17.1, SBP = 0.12)), general = list(
        seed_age = 20261158L, seed_missing = 20261159L, age = c(mean = 50,
        sd = 12), cor_age = c(BMI = 0.2, SBP = 0.5), m_sbp = c(intercept = 5.55,
        age = -0.125), m_bmi = c(intercept = -7.4, age = 0.12
        ), seed_fcs = structure(20261160:20261163, names = c("MAR",
        "FCS", "FCS+A", "trace")), m = 20L, maxit = 10L), methods = "Full; CC (per variable, D44); ML (BMI, SBP) and ML+A (BMI, SBP, AGE): numerical maximum of observed likelihood, Wald CI from numerical Hessian (log-Cholesky), delta method; FCS and FCS+A: mice_norm (norm), Rubin rules, Barnard-Rubin df",
    RNG = c("Mersenne-Twister", "Inversion", "Rejection"), R = "R version 4.6.1 (2026-06-24)")
