list(config = list(seed_age = 20261158L, seed_missing = 20261159L,
    age = c(mean = 50, sd = 12), cor_age = c(BMI = 0.2, SBP = 0.5
    ), m_sbp = c(intercept = 5.55, age = -0.125), m_bmi = c(intercept = -7.4,
    age = 0.12), seed_fcs = structure(20261160:20261163, names = c("MAR",
    "FCS", "FCS+A", "trace")), m = 20L, maxit = 10L), loadings = c(a1 = 0.2,
a2 = 0.475, a3 = 0.85695682505013), truth = list(mu = c(BMI = 27,
SBP = 135, AGE = 50), sbp_given_bmi_age = c(intercept = 57.5260416666667,
BMI = 1.953125, AGE = 0.494791666666667), sbp_given_bmi_age_sd = 10.4955347648417,
    age_given_bmi = c(intercept = 33.8, BMI = 0.6), partial_cor_age_sbp = 0.484794844925837),
    Sigma = structure(c(16, 36, 9.6, 36, 225, 90, 9.6, 90, 144
    ), dim = c(3L, 3L)), imputation = "mice_norm(): norm (Bayesian linear regression), m = 20, maxit = 10 (general), maxit = 1 (MAR, one incomplete variable)",
    RNG = c("Mersenne-Twister", "Inversion", "Rejection"), R = "R version 4.6.1 (2026-06-24)")
