# Monte Carlo для блока множественной импутации (D105). Отдельно от run_simulation():
# свои seed и файлы; прежние результаты не меняются. В каждой репликации заново
# порождаются данные, маски и шум импутации; методы сравниваются на общих данных.
# Требует r/example.R, r/advanced.R, r/simulation.R (normal_ml, ml_intervals, interval_summary)
# и r/mi.R.

mi_record <- function(rep, method, est, ci, extra = list()) {
  data.frame(replication = rep, method = method, as.list(est), as.list(ci), extra, check.names = FALSE)
}

# Сводка по параметрам в формате simulation-summary.csv (для bias_flags()):
# среднее, смещение, эмпирическая SD и MCSE среднего.
mi_summary <- function(raw, truth, B, scenario) {
  out <- list(); k <- 0L
  for (m in unique(raw$method)) for (p in names(truth)) {
    v <- raw[raw$method == m, p]; k <- k + 1L
    out[[k]] <- data.frame(scenario = scenario, method = m, parameter = p, B = B, truth = truth[[p]],
      mean = mean(v), bias = mean(v) - truth[[p]], empirical_se = sd(v), mcse_mean = sd(v) / sqrt(B))
  }
  do.call(rbind, out)
}

# Доля дисперсии, связанная с пропусками (λ), по репликациям – только для FCS.
mi_lambda_summary <- function(raw, scenario) {
  cols <- grep('^lambda_', names(raw), value = TRUE)
  d <- raw[!is.na(raw[[cols[1]]]), ]
  do.call(rbind, lapply(unique(d$method), function(m) do.call(rbind, lapply(cols, function(cl)
    data.frame(scenario = scenario, method = m, parameter = sub('^lambda_', '', cl),
               mean_lambda = mean(d[d$method == m, cl]),
               mean_fmi = mean(d[d$method == m, sub('^lambda_', 'fmi_', cl)]))))))
}

fcs_extra <- function(pooled) {
  pars <- names(pooled$pooled)
  c(setNames(as.list(vapply(pars, function(p) pooled$pooled[[p]][['lambda']], 0)), paste0('lambda_', pars)),
    setNames(as.list(vapply(pars, function(p) pooled$pooled[[p]][['fmi']], 0)), paste0('fmi_', pars)))
}
no_fcs_extra <- function() {
  pars <- c('mean_SBP', 'correlation', 'slope_SBP', 'slope_BMI')
  as.list(setNames(rep(NA_real_, 8), c(paste0('lambda_', pars), paste0('fmi_', pars))))
}

# Часть A: MAR сквозного примера (пропуски только в САД, logit = −13 + 0.45 × ИМТ).
# CD – полные данные; SRI – как в run_simulation() (одно заполнение, обычные интервалы);
# ML – явное решение и интервалы Вальда (ml_intervals); FCS – norm, m = 20, один проход.
run_mi_simulation_simple <- function(B = 3000L, seed = 20261164L, m = 20L, cfg = example_config()) {
  stopifnot(B >= 2000 || B < 100)  # B < 100 – только для оценки времени
  RNGkind('Mersenne-Twister', 'Inversion', 'Rejection'); set.seed(seed)
  records <- vector('list', B * 4); pos <- 0L
  for (rep in seq_len(B)) {
    z <- rnorm(cfg$n)
    x <- cfg$mu[['BMI']] + cfg$sigma[['BMI']] * z
    y <- cfg$mu[['SBP']] + cfg$sigma[['SBP']] * (cfg$rho * z + sqrt(1 - cfg$rho^2) * rnorm(cfg$n))
    M <- rbinom(cfg$n, 1, plogis(cfg$mar[[1]] + cfg$mar[[2]] * x)) == 1
    d <- data.frame(BMI = x, SBP = ifelse(M, NA, y))
    full <- analyse_pair(x, y)
    fit <- lm(SBP ~ BMI, d)
    ys <- y; ys[M] <- drop(cbind(1, x[M]) %*% coef(fit)) + rnorm(sum(M), sd = sigma(fit))
    sri <- analyse_pair(x, ys)
    ml <- normal_ml(d)
    fcs <- pool_mice(mice_norm(d, m = m, maxit = 1L))
    out <- list(
      mi_record(rep, 'Full', full$est, single_intervals(full), no_fcs_extra()),
      mi_record(rep, 'stochastic', sri$est, single_intervals(sri), no_fcs_extra()),
      mi_record(rep, 'ML', ml$parameters, ml_intervals(d, ml), no_fcs_extra()),
      mi_record(rep, 'FCS', fcs$est, fcs$ci, fcs_extra(fcs)))
    for (r in out) { pos <- pos + 1L; records[[pos]] <- cbind(r, n_obs = sum(!M)) }
    if (rep %% 250 == 0) message('MI simple: ', rep, ' / ', B)
  }
  raw <- do.call(rbind, records); raw$scenario <- 'MAR'
  truth <- population_parameters(cfg)
  list(raw = raw, summary = mi_summary(raw, truth, B, 'MAR'),
       intervals = interval_summary(raw, truth, B), lambda = mi_lambda_summary(raw, 'MAR'),
       metadata = list(B = B, seed = seed, m = m, maxit = 1L, scenario = 'MAR', config = cfg,
         methods = 'Full (complete data), stochastic (SRI, one fill, fixed parameters), ML (analytic, Wald CI from observed information), FCS (mice_norm: norm, m imputations, Rubin rules, Barnard-Rubin df)',
         RNG = RNGkind(), R = R.version.string))
}

# Часть B–C: общий паттерн, возраст – вспомогательная переменная (D105).
# CD; CC – полные случаи по переменным (D44); ML – двумерная нормальная модель (ИМТ, САД);
# ML+A – трехмерная с возрастом; FCS – mice_norm по (ИМТ, САД); FCS+A – по (ИМТ, САД, возраст).
run_mi_simulation_general <- function(B = 3000L, seed = 20261165L, m = 20L, maxit = 10L,
                                      cfg = example_config(), g = general_config()) {
  stopifnot(B >= 2000 || B < 100)
  RNGkind('Mersenne-Twister', 'Inversion', 'Rejection'); set.seed(seed)
  a <- age_loadings(cfg, g)
  records <- vector('list', B * 6); pos <- 0L
  for (rep in seq_len(B)) {
    z1 <- rnorm(cfg$n); z2 <- rnorm(cfg$n); z3 <- rnorm(cfg$n)
    x <- cfg$mu[['BMI']] + cfg$sigma[['BMI']] * z1
    y <- cfg$mu[['SBP']] + cfg$sigma[['SBP']] * (cfg$rho * z1 + sqrt(1 - cfg$rho^2) * z2)
    age <- g$age[['mean']] + g$age[['sd']] * (a[['a1']] * z1 + a[['a2']] * z2 + a[['a3']] * z3)
    m_sbp <- rbinom(cfg$n, 1, plogis(g$m_sbp[['intercept']] + g$m_sbp[['age']] * age)) == 1
    m_bmi <- rbinom(cfg$n, 1, plogis(g$m_bmi[['intercept']] + g$m_bmi[['age']] * age)) == 1
    d <- data.frame(BMI = ifelse(m_bmi, NA, x), SBP = ifelse(m_sbp, NA, y), AGE = age)
    full <- analyse_pair(x, y)
    cc <- estimate_cc_general(d)
    ml2 <- normal_ml_general(d[c('BMI', 'SBP')]); ml3 <- normal_ml_general(d)
    fcs2 <- pool_mice(mice_norm(d[c('BMI', 'SBP')], m = m, maxit = maxit))
    fcs3 <- pool_mice(mice_norm(d, m = m, maxit = maxit))
    out <- list(
      mi_record(rep, 'Full', full$est, single_intervals(full), no_fcs_extra()),
      mi_record(rep, 'CC', cc$est, cc$ci, no_fcs_extra()),
      mi_record(rep, 'ML', ml2$parameters, ml_intervals_general(d[c('BMI', 'SBP')], ml2), no_fcs_extra()),
      mi_record(rep, 'ML+A', ml3$parameters, ml_intervals_general(d, ml3), no_fcs_extra()),
      mi_record(rep, 'FCS', fcs2$est, fcs2$ci, fcs_extra(fcs2)),
      mi_record(rep, 'FCS+A', fcs3$est, fcs3$ci, fcs_extra(fcs3)))
    for (r in out) {
      pos <- pos + 1L
      records[[pos]] <- cbind(r, n_complete = sum(!m_sbp & !m_bmi), n_no_sbp = sum(m_sbp & !m_bmi),
                              n_no_bmi = sum(!m_sbp & m_bmi), n_none = sum(m_sbp & m_bmi))
    }
    if (rep %% 100 == 0) message('MI general: ', rep, ' / ', B)
  }
  raw <- do.call(rbind, records); raw$scenario <- 'General'
  truth <- population_parameters(cfg)
  list(raw = raw, summary = mi_summary(raw, truth, B, 'General'),
       intervals = interval_summary(raw, truth, B), lambda = mi_lambda_summary(raw, 'General'),
       metadata = list(B = B, seed = seed, m = m, maxit = maxit, scenario = 'General', config = cfg, general = g,
         methods = 'Full; CC (per variable, D44); ML (BMI, SBP) and ML+A (BMI, SBP, AGE): numerical maximum of observed likelihood, Wald CI from numerical Hessian (log-Cholesky), delta method; FCS and FCS+A: mice_norm (norm), Rubin rules, Barnard-Rubin df',
         RNG = RNGkind(), R = R.version.string))
}

export_mi_simulation <- function(sim, prefix, path = 'data') {
  write.csv(sim$summary, file.path(path, paste0(prefix, '-summary.csv')), row.names = FALSE, na = 'NA')
  write.csv(sim$intervals, file.path(path, paste0(prefix, '-intervals.csv')), row.names = FALSE, na = 'NA')
  write.csv(sim$lambda, file.path(path, paste0(prefix, '-lambda.csv')), row.names = FALSE, na = 'NA')
  con <- gzfile(file.path(path, paste0(prefix, '-replicates.csv.gz')), 'wt')
  tryCatch(write.csv(sim$raw, con, row.names = FALSE, na = 'NA'), finally = close(con))
  writeLines(sub(' +$', '', capture.output(dput(sim$metadata))), file.path(path, paste0(prefix, '-metadata.R')))
}
