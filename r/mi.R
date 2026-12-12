# Множественная импутация и пример с общим паттерном пропусков (D105). Только base R.
# Сквозная выборка ИМТ–САД не меняется: z1, z2 воспроизводятся тем же seed и тем же
# порядком вызовов генератора, что в make_example(); сама make_example() не изменена.
# Функции со случайностью восстанавливают состояние генератора сессии (with_seed),
# чтобы расчеты при сборке не сдвигали случайные числа других слайдов.

with_seed <- function(seed, expr) {
  old <- if (exists('.Random.seed', globalenv())) get('.Random.seed', globalenv()) else NULL
  on.exit(if (is.null(old)) rm('.Random.seed', envir = globalenv())
          else assign('.Random.seed', old, globalenv()))
  RNGkind('Mersenne-Twister', 'Inversion', 'Rejection')
  set.seed(seed)
  expr
}

# Возраст A ~ N(50, 12²), cor(A, ИМТ) = 0.2, cor(A, САД) = 0.5. A строится по z1, z2
# сквозного примера и новому независимому z3: A = 50 + 12 (a1 z1 + a2 z2 + a3 z3).
# Маски зависят только от возраста, розыгрыши независимы при данном возрасте (D105).
general_config <- function() {
  list(seed_age = 20261158L, seed_missing = 20261159L,
       age = c(mean = 50, sd = 12), cor_age = c(BMI = .2, SBP = .5),
       m_sbp = c(intercept = 5.55, age = -.125),   # чаще у молодых
       m_bmi = c(intercept = -7.40, age = .120),   # чаще у пожилых
       seed_fcs = c(MAR = 20261160L, FCS = 20261161L, `FCS+A` = 20261162L, trace = 20261163L),
       m = 20L, maxit = 10L)
}

# Нагрузки возраста на z1, z2, z3 по заданным корреляциям.
age_loadings <- function(cfg = example_config(), g = general_config()) {
  a1 <- g$cor_age[['BMI']]
  a2 <- (g$cor_age[['SBP']] - cfg$rho * a1) / sqrt(1 - cfg$rho^2)
  c(a1 = a1, a2 = a2, a3 = sqrt(1 - a1^2 - a2^2))
}

# Истинные значения трехмерной модели (ИМТ, САД, возраст), выведенные из параметров.
general_truth <- function(cfg = example_config(), g = general_config()) {
  s <- c(cfg$sigma[['BMI']], cfg$sigma[['SBP']], g$age[['sd']])
  R <- diag(3)
  R[1, 2] <- R[2, 1] <- cfg$rho
  R[1, 3] <- R[3, 1] <- g$cor_age[['BMI']]
  R[2, 3] <- R[3, 2] <- g$cor_age[['SBP']]
  S <- R * tcrossprod(s)
  mu <- c(BMI = cfg$mu[['BMI']], SBP = cfg$mu[['SBP']], AGE = g$age[['mean']])
  dimnames(S) <- list(names(mu), names(mu))
  # E(САД | ИМТ, A): коэффициенты Σ_{(X,A)}⁻¹ Σ_{(X,A),Y}.
  b <- solve(S[c(1, 3), c(1, 3)], S[c(1, 3), 2])
  b0 <- mu[['SBP']] - sum(b * mu[c(1, 3)])
  resid_var <- S[2, 2] - sum(S[2, c(1, 3)] * b)
  b_age_bmi <- S[3, 1] / S[1, 1]
  partial <- (R[2, 3] - R[1, 2] * R[1, 3]) / sqrt((1 - R[1, 2]^2) * (1 - R[1, 3]^2))
  list(mu = mu, Sigma = S,
       sbp_given_bmi_age = c(intercept = b0, BMI = b[[1]], AGE = b[[2]]),
       sbp_given_bmi_age_sd = sqrt(resid_var),
       age_given_bmi = c(intercept = mu[['AGE']] - b_age_bmi * mu[['BMI']], BMI = b_age_bmi),
       partial_cor_age_sbp = partial)
}

make_general_example <- function(ex, g = general_config()) {
  cfg <- ex$config; n <- cfg$n
  z <- with_seed(cfg$seed_data, list(z1 = rnorm(n), z2 = rnorm(n)))
  BMI <- cfg$mu[['BMI']] + cfg$sigma[['BMI']] * z$z1
  SBP <- cfg$mu[['SBP']] + cfg$sigma[['SBP']] * (cfg$rho * z$z1 + sqrt(1 - cfg$rho^2) * z$z2)
  stopifnot(identical(BMI, ex$complete$BMI), identical(SBP, ex$complete$SBP))
  z3 <- with_seed(g$seed_age, rnorm(n))
  a <- age_loadings(cfg, g)
  AGE <- g$age[['mean']] + g$age[['sd']] * (a[['a1']] * z$z1 + a[['a2']] * z$z2 + a[['a3']] * z3)
  p_sbp <- plogis(g$m_sbp[['intercept']] + g$m_sbp[['age']] * AGE)
  p_bmi <- plogis(g$m_bmi[['intercept']] + g$m_bmi[['age']] * AGE)
  masks <- with_seed(g$seed_missing, list(SBP = rbinom(n, 1, p_sbp) == 1L,
                                           BMI = rbinom(n, 1, p_bmi) == 1L))
  complete <- data.frame(id = seq_len(n), BMI = BMI, SBP = SBP, AGE = AGE)
  observed <- complete
  observed$BMI[masks$BMI] <- NA_real_
  observed$SBP[masks$SBP] <- NA_real_
  type <- factor(ifelse(masks$BMI, ifelse(masks$SBP, 'none', 'no_bmi'), ifelse(masks$SBP, 'no_sbp', 'complete')),
                 levels = c('complete', 'no_sbp', 'no_bmi', 'none'))
  list(config = g, complete = complete, observed = observed, masks = masks,
       probabilities = list(SBP = p_sbp, BMI = p_bmi), type = type,
       truth = ex$truth, joint = general_truth(cfg, g))
}

# --- Анализ одной полной (или заполненной) таблицы -------------------------------------
# Девять параметров сквозного примера и величины для 95% ДИ: оценка q, ее дисперсия u и
# степени свободы анализа полных данных df_com. Корреляция – на шкале z Фишера (u = 1/(n − 3),
# нормальное приближение, df_com = Inf). Интервалы те же, что в run_simulation():
# t для среднего (n − 1) и наклонов (n − 2), Фишер для корреляции.
analyse_pair <- function(x, y) {
  n <- length(x); mx <- mean(x); my <- mean(y)
  vx <- var(x); vy <- var(y); cv <- cov(x, y)
  b <- cv / vx; a <- cv / vy; r <- cv / sqrt(vx * vy)
  s2y <- (n - 1) * (vy - cv^2 / vx) / (n - 2)
  s2x <- (n - 1) * (vx - cv^2 / vy) / (n - 2)
  list(est = c(mean_BMI = mx, mean_SBP = my, sd_BMI = sqrt(vx), sd_SBP = sqrt(vy), correlation = r,
               intercept_SBP = my - b * mx, slope_SBP = b, intercept_BMI = mx - a * my, slope_BMI = a),
       q = c(mean_SBP = my, correlation = atanh(r), slope_SBP = b, slope_BMI = a),
       u = c(mean_SBP = vy / n, correlation = 1 / (n - 3),
             slope_SBP = s2y / ((n - 1) * vx), slope_BMI = s2x / ((n - 1) * vy)),
       df_com = c(mean_SBP = n - 1, correlation = Inf, slope_SBP = n - 2, slope_BMI = n - 2))
}

# Интервал по одной таблице: t (среднее, наклоны) или z (корреляция, обратно через tanh).
single_intervals <- function(an) {
  out <- numeric(0)
  for (p in names(an$q)) {
    crit <- if (is.finite(an$df_com[[p]])) qt(.975, an$df_com[[p]]) else qnorm(.975)
    ci <- an$q[[p]] + c(-1, 1) * crit * sqrt(an$u[[p]])
    if (p == 'correlation') ci <- tanh(ci)
    out[paste0(c('lo_', 'hi_'), p)] <- ci
  }
  out
}

# --- Правила Рубина -------------------------------------------------------------------
# Скалярный случай: q, u – оценки и их дисперсии в m импутированных наборах Ḋ_ℓ; df_com – степени свободы
# анализа полных данных. ν по Barnard и Rubin (1999); при df_com = Inf – ν_old (Rubin 1987).
pool_rubin <- function(q, u, df_com = Inf, level = .95) {
  m <- length(q); stopifnot(m >= 2, length(u) == m)
  qbar <- mean(q); W <- mean(u); B <- var(q)
  T <- W + (1 + 1/m) * B
  r <- (1 + 1/m) * B / W
  lambda <- (1 + 1/m) * B / T
  nu_old <- if (lambda > 0) (m - 1) / lambda^2 else Inf
  nu_obs <- if (is.finite(df_com)) (df_com + 1) / (df_com + 3) * df_com * (1 - lambda) else Inf
  nu <- if (is.finite(nu_obs)) nu_old * nu_obs / (nu_old + nu_obs) else nu_old
  fmi <- (r + 2 / (nu + 3)) / (1 + r)
  half <- qt(1 - (1 - level) / 2, nu) * sqrt(T)
  c(m = m, qbar = qbar, W = W, B = B, T = T, r = r, lambda = lambda, nu_old = nu_old,
    nu_obs = nu_obs, nu = nu, fmi = fmi, lo = qbar - half, hi = qbar + half)
}

# Многомерный случай: Q – матрица m × k оценок, U – список m ковариационных матриц k × k.
# D1 (Li, Raghunathan, Rubin 1991): одинаковая доля потери информации для всех компонент.
pool_rubin_mv <- function(Q, U, theta0 = rep(0, ncol(Q))) {
  Q <- as.matrix(Q); m <- nrow(Q); k <- ncol(Q)
  qbar <- colMeans(Q); W <- Reduce(`+`, U) / m; B <- cov(Q)
  T <- W + (1 + 1/m) * B
  rbar <- (1 + 1/m) * sum(diag(B %*% solve(W))) / k
  Tt <- (1 + rbar) * W
  dev <- qbar - theta0
  D1 <- drop(t(dev) %*% solve(Tt, dev)) / k
  tt <- k * (m - 1)
  nu1 <- if (tt > 4) 4 + (tt - 4) * (1 + (1 - 2/tt) / rbar)^2 else tt * (1 + 1/k) * (1 + 1/rbar)^2 / 2
  list(qbar = qbar, W = W, B = B, T = T, rbar = rbar, Ttilde = Tt, D1 = D1, k = k, nu1 = nu1,
       p = pf(D1, k, nu1, lower.tail = FALSE))
}

# Объединение девяти параметров одной модели по m заполненным таблицам: точечные оценки –
# средние по Ḋ_ℓ (корреляция – через z Фишера, SD – простое среднее); интервалы для
# четырех параметров – по правилам Рубина со степенями свободы Barnard–Rubin.
pool_pairs <- function(analyses) {
  est <- t(vapply(analyses, `[[`, numeric(9), 'est'))
  point <- colMeans(est)
  point[['correlation']] <- tanh(mean(atanh(est[, 'correlation'])))
  pars <- names(analyses[[1]]$q)
  pooled <- lapply(setNames(pars, pars), function(p)
    pool_rubin(vapply(analyses, function(a) a$q[[p]], 0), vapply(analyses, function(a) a$u[[p]], 0),
               analyses[[1]]$df_com[[p]]))
  ci <- numeric(0)
  for (p in pars) {
    r <- pooled[[p]][c('lo', 'hi')]
    if (p == 'correlation') r <- tanh(r)
    ci[paste0(c('lo_', 'hi_'), p)] <- r
  }
  list(est = point, ci = ci, pooled = pooled, copies = est)
}

# --- Импутация: нормальная линейная регрессия (метод norm в mice) ------------------------
# Одна выборка из апостериорного распределения (обозначения с точкой – van Buuren, D110):
# σ̇² = RSS / ġ, ġ ~ χ²(n_obs − k); β̇ ~ N(β̂, σ̇² (XᵀX)⁻¹); ẏ = Xβ̇ + ε̇, ε̇ ~ N(0, σ̇²). X, β̂ и RSS – по строкам, где y наблюдается; X с единичным столбцом.
# Порядок выборок: χ², затем β̇, затем ε̇ – как в mice:::.norm.draw. Без ridge-поправки:
# в mice 3.19.0 она добавляется, только если XᵀX не удалось обратить (в FIMD, Algorithm 3.1, – всегда).
impute_norm <- function(y, X, miss) {
  Xo <- X[!miss, , drop = FALSE]
  qx <- qr(Xo)
  stopifnot(qx$rank == ncol(X), all(qx$pivot == seq_len(ncol(X))))
  beta <- qr.coef(qx, y[!miss])
  rss <- sum(qr.resid(qx, y[!miss])^2)
  sigma2 <- rss / rchisq(1, nrow(Xo) - ncol(Xo))
  beta_star <- beta + sqrt(sigma2) * backsolve(qr.R(qx), rnorm(ncol(Xo)))
  y[miss] <- drop(X[miss, , drop = FALSE] %*% beta_star) + rnorm(sum(miss), 0, sqrt(sigma2))
  attr(y, 'beta_hat') <- beta
  y
}

# MICE с методом norm для всех неполных переменных (алгоритм слайда mice-algorithm):
# шаг 0 – случайные наблюдаемые значения той же переменной; затем maxit итераций по
# неполным переменным слева направо; m независимых цепочек. Предикторы каждой регрессии –
# все остальные столбцы d (их текущие значения). При keep_trace сохраняются по итерациям:
# среднее заполненных САД, корреляция ИМТ–САД среди строк с заполнениями, β̂ каждой
# регрессии и (для первой цепочки) сами таблицы. seed = NULL – без собственного seed
# (Monte Carlo: генератор задан один раз на весь эксперимент).
mice_norm <- function(d, m = 20L, maxit = 10L, seed = NULL, keep_trace = FALSE) {
  Y <- as.matrix(d); miss <- is.na(Y)
  incomplete <- which(colSums(miss) > 0)
  any_imp <- rowSums(miss[, intersect(c('BMI', 'SBP'), colnames(Y)), drop = FALSE]) > 0
  run <- function(expr) if (is.null(seed)) expr else with_seed(seed, expr)
  run({
    imps <- vector('list', m); trace <- list(); states <- list(); betas <- list()
    for (l in seq_len(m)) {
      Z <- Y
      for (j in incomplete) Z[miss[, j], j] <- sample(Y[!miss[, j], j], sum(miss[, j]), replace = TRUE)
      record <- function(t) {
        trace[[length(trace) + 1]] <<- data.frame(chain = l, iteration = t,
          mean_SBP = if ('SBP' %in% colnames(Z)) mean(Z[miss[, 'SBP'], 'SBP']) else NA_real_,
          cor_imputed = cor(Z[any_imp, 'BMI'], Z[any_imp, 'SBP']))
        if (l == 1) states[[as.character(t)]] <<- Z
      }
      if (keep_trace) record(0)
      for (t in seq_len(maxit)) {
        for (j in incomplete) {
          filled <- impute_norm(Y[, j], cbind(1, Z[, -j, drop = FALSE]), miss[, j])
          if (keep_trace) betas[[length(betas) + 1]] <- data.frame(chain = l, iteration = t,
            variable = colnames(Y)[j], term = seq_along(attr(filled, 'beta_hat')),
            beta_hat = unname(attr(filled, 'beta_hat')))
          Z[, j] <- filled
        }
        if (keep_trace) record(t)
      }
      imps[[l]] <- as.data.frame(Z)
    }
    list(imputations = imps, miss = miss, m = m, maxit = maxit, seed = seed,
         trace = if (keep_trace) do.call(rbind, trace),
         states = if (keep_trace) states, betas = if (keep_trace) do.call(rbind, betas))
  })
}

# Анализ САД ~ ИМТ (и обратной регрессии) в каждой заполненной таблице и объединение.
pool_mice <- function(imp) pool_pairs(lapply(imp$imputations, function(z) analyse_pair(z$BMI, z$SBP)))

# --- PMM: иллюстрация выбора доноров (D138; FIMD §3.4.2, Algorithm 3.3, Type 1 – как в mice) ----
# Одна строка i MAR-выборки с пропущенным САД – ИМТ ближе всего к bmi0. β̂ и β̇ – по строкам
# с наблюдаемым САД, как в impute_norm() (тот же порядок выборок: χ², затем β̇; impute_norm()
# не меняется, чтобы не сдвигать прежние расчеты). Расстояния |X⁽ᵏ⁾β̂ − X⁽ⁱ⁾β̇| по наблюдаемым
# строкам k; d ближайших доноров (равенства – случайно); случайный донор; импутация – его
# наблюдаемый САД. Только для рисунка слайда pmm, в таблицах и Monte Carlo не участвует.
pmm_example <- function(ex, seed = 20261166L, d = 5L, bmi0 = 30) {
  dat <- ex$observed$MAR; miss <- is.na(dat$SBP)
  X <- cbind(1, dat$BMI); y <- dat$SBP
  i <- which(miss)[which.min(abs(dat$BMI[miss] - bmi0))]
  with_seed(seed, {
    Xo <- X[!miss, , drop = FALSE]; qx <- qr(Xo)
    beta_hat <- qr.coef(qx, y[!miss])
    rss <- sum(qr.resid(qx, y[!miss])^2)
    sigma2 <- rss / rchisq(1, nrow(Xo) - ncol(Xo))
    beta_dot <- beta_hat + sqrt(sigma2) * backsolve(qr.R(qx), rnorm(ncol(Xo)))
    obs <- which(!miss)
    pred_obs <- drop(X[obs, , drop = FALSE] %*% beta_hat)
    pred_i <- sum(X[i, ] * beta_dot)
    dist <- abs(pred_obs - pred_i)
    donors <- obs[order(dist, runif(length(dist)))[seq_len(d)]]
    chosen <- donors[sample.int(d, 1L)]
    list(row = i, bmi = dat$BMI[i], hidden = ex$complete$SBP[i], pred_i = pred_i,
         beta_hat = beta_hat, beta_dot = beta_dot, sigma_dot = sqrt(sigma2),
         donors = donors, donor_dist = dist[match(donors, obs)], chosen = chosen,
         imputed = y[chosen], data = dat, miss = miss, hidden_all = ex$complete$SBP,
         seed = seed, d = d, bmi0 = bmi0)
  })
}

# --- ММП многомерной нормальной модели при произвольном паттерне --------------------------
# Наблюдаемое log L: сумма по строкам логарифмов маргинальных плотностей наблюдаемых
# переменных (интеграл по пропущенным – маргинальная нормальная плотность).
# Строки без единого наблюдаемого значения в правдоподобие не входят.
pattern_groups <- function(Y) {
  R <- !is.na(Y)
  keep <- rowSums(R) > 0
  key <- apply(R[keep, , drop = FALSE] * 1L, 1, paste, collapse = '')
  idx <- which(keep)
  lapply(split(idx, key), function(i) list(rows = i, obs = R[i[1], ]))
}

normal_loglik_general <- function(Y, mu, S, groups = pattern_groups(Y)) {
  ll <- 0
  for (g in groups) {
    o <- g$obs
    L <- chol(S[o, o, drop = FALSE])
    Z <- backsolve(L, t(sweep(Y[g$rows, o, drop = FALSE], 2, mu[o])), transpose = TRUE)
    ll <- ll - .5 * sum(Z^2) - length(g$rows) * (sum(log(diag(L))) + sum(o) * log(2 * pi) / 2)
  }
  ll
}

# Максимум наблюдаемого правдоподобия численно: итерации условных ожиданий достаточных
# статистик по паттернам до сходимости (на слайдах способ не называется – «численная
# максимизация»). Проверки: градиент log L в найденной точке близок к нулю (тест), при
# пропусках только в САД результат совпадает с явным решением normal_ml().
normal_ml_general <- function(d, tol = 1e-10, maxit = 10000L) {
  Y <- as.matrix(d)
  groups <- pattern_groups(Y)
  rows <- unlist(lapply(groups, `[[`, 'rows')); n <- length(rows); p <- ncol(Y)
  mu <- colMeans(Y, na.rm = TRUE)
  S <- diag(apply(Y, 2, var, na.rm = TRUE), p)
  for (k in seq_len(maxit)) {
    T1 <- numeric(p); T2 <- matrix(0, p, p)
    for (g in groups) {
      o <- g$obs; mi <- !o; ng <- length(g$rows)
      Yh <- Y[g$rows, , drop = FALSE]
      C <- matrix(0, p, p)
      if (any(mi)) {
        Bc <- S[mi, o, drop = FALSE] %*% solve(S[o, o, drop = FALSE])
        Yh[, mi] <- sweep(sweep(Yh[, o, drop = FALSE], 2, mu[o]) %*% t(Bc), 2, mu[mi], '+')
        C[mi, mi] <- S[mi, mi, drop = FALSE] - Bc %*% S[o, mi, drop = FALSE]
      }
      T1 <- T1 + colSums(Yh); T2 <- T2 + crossprod(Yh) + ng * C
    }
    mu_new <- T1 / n; S_new <- T2 / n - tcrossprod(mu_new)
    delta <- max(abs(c(mu_new - mu, S_new - S)))
    mu <- mu_new; S <- S_new
    if (delta < tol) break
  }
  if (k == maxit) stop('normal_ml_general: no convergence')
  names(mu) <- colnames(Y); dimnames(S) <- list(colnames(Y), colnames(Y))
  list(mu = mu, S = S, parameters = moment_parameters(mu[c('BMI', 'SBP')], S[c('BMI', 'SBP'), c('BMI', 'SBP')]),
       loglik = normal_loglik_general(Y, mu, S, groups), iterations = k, n_used = n, groups = groups)
}

# Параметризация φ = (μ, нижний треугольник разложения Холецкого L с логарифмом диагонали),
# Σ = L Lᵀ. Взаимно однозначна, без ограничений – удобна для численного гессиана.
chol_pack <- function(mu, S) {
  L <- t(chol(S)); diag(L) <- log(diag(L))
  c(mu, L[lower.tri(L, diag = TRUE)])
}
chol_unpack <- function(phi, p) {
  L <- matrix(0, p, p); L[lower.tri(L, diag = TRUE)] <- phi[-seq_len(p)]
  diag(L) <- exp(diag(L))
  list(mu = phi[seq_len(p)], S = L %*% t(L))
}

# ДИ Вальда по наблюдаемой информации (численный гессиан −log L, optimHess без случайных
# чисел), функции параметров – дельта-методом с численным градиентом; корреляция – на шкале atanh.
ml_intervals_general <- function(d, ml = normal_ml_general(d)) {
  Y <- as.matrix(d); p <- ncol(Y); groups <- ml$groups
  nll <- function(phi) { s <- chol_unpack(phi, p); -normal_loglik_general(Y, s$mu, s$S, groups) }
  phi <- chol_pack(ml$mu, ml$S)
  V <- solve(optimHess(phi, nll))
  i <- match(c('BMI', 'SBP'), colnames(Y))
  targets <- list(
    mean_SBP = function(f) f[i[2]],
    correlation = function(f) { S <- chol_unpack(f, p)$S; atanh(S[i[1], i[2]] / sqrt(S[i[1], i[1]] * S[i[2], i[2]])) },
    slope_SBP = function(f) { S <- chol_unpack(f, p)$S; S[i[1], i[2]] / S[i[1], i[1]] },
    slope_BMI = function(f) { S <- chol_unpack(f, p)$S; S[i[1], i[2]] / S[i[2], i[2]] })
  z <- qnorm(.975); out <- numeric(0); se <- numeric(0)
  for (nm in names(targets)) {
    g <- targets[[nm]]; est <- g(phi)
    grad <- vapply(seq_along(phi), function(j) {
      h <- 1e-6 * max(1, abs(phi[j])); e <- replace(numeric(length(phi)), j, h)
      (g(phi + e) - g(phi - e)) / (2 * h)
    }, 0)
    se[nm] <- sqrt(drop(t(grad) %*% V %*% grad))
    ci <- est + c(-1, 1) * z * se[nm]
    if (nm == 'correlation') ci <- tanh(ci)
    out[paste0(c('lo_', 'hi_'), nm)] <- ci
  }
  attr(out, 'se') <- se
  out
}

# Полные случаи по переменным (D44) для примера с общим паттерном: параметры одной
# переменной – по всем ее наблюдаемым значениям, корреляция и регрессии – по строкам,
# где наблюдаются и ИМТ, и САД. Интервалы: t по наблюдаемым САД (среднее) и по полным парам.
estimate_cc_general <- function(d) {
  ok <- !is.na(d$BMI) & !is.na(d$SBP)
  an <- analyse_pair(d$BMI[ok], d$SBP[ok])
  est <- an$est
  est[c('mean_BMI', 'sd_BMI')] <- c(mean(d$BMI, na.rm = TRUE), sd(d$BMI, na.rm = TRUE))
  est[c('mean_SBP', 'sd_SBP')] <- c(mean(d$SBP, na.rm = TRUE), sd(d$SBP, na.rm = TRUE))
  ys <- d$SBP[!is.na(d$SBP)]
  an$q[['mean_SBP']] <- mean(ys); an$u[['mean_SBP']] <- var(ys) / length(ys)
  an$df_com[['mean_SBP']] <- length(ys) - 1
  list(est = est, ci = single_intervals(an), n_pairs = sum(ok))
}

# --- Расчеты для слайдов -------------------------------------------------------------
make_mi <- function(ex, adv, g = general_config()) {
  # Часть A: та же MAR-выборка (пропуски только в САД), norm, m = 20. Одна неполная
  # переменная: регрессия САД на ИМТ не зависит от итераций, достаточно одного прохода.
  mar <- ex$observed$MAR[c('BMI', 'SBP')]
  simple_imp <- mice_norm(mar, m = g$m, maxit = 1L, seed = g$seed_fcs[['MAR']])
  simple <- pool_mice(simple_imp)
  # Пример с общим паттерном.
  ge <- make_general_example(ex, g)
  d2 <- ge$observed[c('BMI', 'SBP')]; d3 <- ge$observed[c('BMI', 'SBP', 'AGE')]
  ml2 <- normal_ml_general(d2); ml3 <- normal_ml_general(d3)
  fcs2 <- mice_norm(d2, m = g$m, maxit = g$maxit, seed = g$seed_fcs[['FCS']])
  fcs3 <- mice_norm(d3, m = g$m, maxit = g$maxit, seed = g$seed_fcs[['FCS+A']])
  # Трассы – по числу импутаций m (D131); первые цепочки те же, что при прежних m = 5.
  trace <- mice_norm(d3, m = g$m, maxit = g$maxit, seed = g$seed_fcs[['trace']], keep_trace = TRUE)
  # Многомерные правила для θ = (β0, β1) модели САД ~ ИМТ в части A.
  coefs <- lapply(simple_imp$imputations, function(z) {
    fit <- lm(SBP ~ BMI, z); list(q = coef(fit), U = vcov(fit))
  })
  mv <- pool_rubin_mv(t(vapply(coefs, `[[`, numeric(2), 'q')), lapply(coefs, `[[`, 'U'))
  list(config = g, simple_imp = simple_imp, simple = simple, simple_mv = mv, ml_mar = adv$ml,
       general = ge, cc = estimate_cc_general(ge$observed), ml2 = ml2, ml3 = ml3,
       fcs2 = pool_mice(fcs2), fcs3 = pool_mice(fcs3), trace = trace)
}

export_mi <- function(mi, path = 'data') {
  save_csv <- function(x, f) write.csv(x, file.path(path, f), row.names = FALSE, na = 'NA')
  ge <- mi$general
  save_csv(cbind(ge$complete, M_BMI = as.integer(ge$masks$BMI), M_SBP = as.integer(ge$masks$SBP),
                 p_BMI = ge$probabilities$BMI, p_SBP = ge$probabilities$SBP), 'general-example.csv')
  est <- rbind(CC = mi$cc$est, ML = mi$ml2$parameters, `ML+A` = mi$ml3$parameters,
               FCS = mi$fcs2$est, `FCS+A` = mi$fcs3$est)
  save_csv(data.frame(method = rownames(est), est, check.names = FALSE), 'general-estimates.csv')
  copies <- data.frame(imputation = seq_len(nrow(mi$simple$copies)), mi$simple$copies,
                       u_mean_SBP = vapply(mi$simple_imp$imputations, function(z) var(z$SBP) / nrow(z), 0))
  save_csv(copies, 'mi-simple-copies.csv')
  save_csv(mi$trace$trace, 'mice-trace.csv')
  meta <- list(config = mi$config, loadings = age_loadings(),
               truth = mi$general$joint[c('mu', 'sbp_given_bmi_age', 'sbp_given_bmi_age_sd',
                                         'age_given_bmi', 'partial_cor_age_sbp')],
               Sigma = unname(mi$general$joint$Sigma),
               imputation = 'mice_norm(): norm (Bayesian linear regression), m = 20, maxit = 10 (general), maxit = 1 (MAR, one incomplete variable)',
               RNG = c('Mersenne-Twister', 'Inversion', 'Rejection'), R = R.version.string)
  writeLines(sub(' +$', '', capture.output(dput(meta))), file.path(path, 'mi-metadata.R'))
  invisible(mi)
}
