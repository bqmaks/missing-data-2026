# Проверки блока множественной импутации (D105). Запуск из корня: Rscript tests/validate_mi.R
source('r/example.R'); source('r/advanced.R'); source('r/simulation.R'); source('r/mi.R')
close <- function(x, y, tol = 1e-6) stopifnot(max(abs(unname(x) - unname(y))) < tol)
has_mice <- requireNamespace('mice', quietly = TRUE)
if (!has_mice) message('Пакет mice не установлен: сверки с mice пропущены.')

# 1. Прежние файлы data/ побайтно не изменились (эталон – коммит fb19347, без README).
ref <- read.table('tests/data-checksums.md5', col.names = c('md5', 'file'), stringsAsFactors = FALSE)
now <- unname(tools::md5sum(ref$file))
if (any(now != ref$md5)) stop('Изменены файлы data/: ', paste(ref$file[now != ref$md5], collapse = ', '))

# 2. Новый пример: ИМТ и САД – те же 1000 пар; истинные значения из параметров.
ex <- make_example(); adv <- make_advanced(ex)
rng_before <- .Random.seed
ge <- make_general_example(ex)
stopifnot(identical(.Random.seed, rng_before))  # with_seed не сдвигает генератор сессии
stopifnot(identical(ge$complete$BMI, ex$complete$BMI), identical(ge$complete$SBP, ex$complete$SBP),
          identical(ge$observed$AGE, ge$complete$AGE), !anyNA(ge$complete),
          identical(is.na(ge$observed$SBP), ge$masks$SBP), identical(is.na(ge$observed$BMI), ge$masks$BMI))
j <- ge$joint
close(cor(ge$complete[c('BMI', 'SBP', 'AGE')]), cov2cor(j$Sigma), .1)
close(j$sbp_given_bmi_age, c(57.526, 1.9531, .49479), 1e-3)
close(j$sbp_given_bmi_age_sd, 10.4955, 1e-4)
close(j$age_given_bmi, c(33.8, .6), 1e-12)
close(j$partial_cor_age_sbp, .4848, 1e-4)
close(j$sbp_given_bmi_age[['BMI']] + j$sbp_given_bmi_age[['AGE']] * j$age_given_bmi[['BMI']], 2.25, 1e-12)
close(sum(age_loadings()^2), 1, 1e-12)
# Доли типов строк близки к ожидаемым (интегрирование по A ~ N(50, 12²)).
g <- general_config()
pr <- function(f) integrate(function(a) f(a) * dnorm(a, 50, 12), -Inf, Inf)$value
ps <- function(a) plogis(g$m_sbp[['intercept']] + g$m_sbp[['age']] * a)
pb <- function(a) plogis(g$m_bmi[['intercept']] + g$m_bmi[['age']] * a)
expected <- c(complete = pr(function(a) (1 - ps(a)) * (1 - pb(a))), no_sbp = pr(function(a) ps(a) * (1 - pb(a))),
              no_bmi = pr(function(a) (1 - ps(a)) * pb(a)), none = pr(function(a) ps(a) * pb(a)))
close(expected, c(.407, .328, .215, .049), .005)
close(prop.table(table(ge$type))[names(expected)], expected, .05)

# 3. ММП при произвольном паттерне.
mar <- ex$observed$MAR[c('BMI', 'SBP')]
mlg <- normal_ml_general(mar)
close(mlg$parameters, adv$ml$parameters, 1e-6)
full <- as.matrix(ex$complete[c('BMI', 'SBP')])
mlf <- normal_ml_general(full)
close(mlf$mu, colMeans(full), 1e-10)
close(mlf$S, cov(full) * (nrow(full) - 1) / nrow(full), 1e-8)
d3 <- ge$observed[c('BMI', 'SBP', 'AGE')]
ml3 <- normal_ml_general(d3)
ll <- function(phi) { s <- chol_unpack(phi, 3); normal_loglik_general(as.matrix(d3), s$mu, s$S) }
phi <- chol_pack(ml3$mu, ml3$S)
grad <- vapply(seq_along(phi), function(i) { e <- replace(numeric(length(phi)), i, 1e-5)
  (ll(phi + e) - ll(phi - e)) / 2e-5 }, 0)
stopifnot(max(abs(grad)) < 1e-3)
safe_nll <- function(p) tryCatch(-ll(p), error = function(e) 1e10)  # большой шаг BFGS → не-PD Σ
opt <- optim(phi + .02, safe_nll, method = 'BFGS', control = list(reltol = 1e-14, maxit = 2000))
stopifnot(opt$convergence == 0, -opt$value <= ml3$loglik + 1e-6)
close(chol_unpack(opt$par, 3)$mu, ml3$mu, 1e-3)
# Интервалы Вальда для двумерного случая совпадают с прежней функцией ml_intervals().
close(ml_intervals_general(mar, mlg), ml_intervals(ex$observed$MAR), 1e-4)

# 4. Правила Рубина.
set.seed(1); q <- rnorm(7, 10, 2); u <- runif(7, 1, 2)
p1 <- pool_rubin(q, u, df_com = 50)
m <- 7; B <- sum((q - mean(q))^2) / (m - 1); W <- mean(u); T <- W + B + B / m
lam <- (B + B / m) / T; nu_old <- (m - 1) / lam^2; nu_obs <- 51 / 53 * 50 * (1 - lam)
close(p1[c('qbar', 'W', 'B', 'T', 'lambda', 'nu')], c(mean(q), W, B, T, lam, nu_old * nu_obs / (nu_old + nu_obs)), 1e-12)
close(p1[['r']], lam / (1 - lam), 1e-12)
close(pool_rubin(q, u)[['nu']], (m - 1) * (1 + 1 / ((1 + 1/m) * B / W))^2, 1e-9)
if (has_mice) {
  ms <- mice::pool.scalar(q, u, n = 51, k = 1)
  close(p1[c('qbar', 'W', 'B', 'T', 'nu', 'fmi', 'r')], c(ms$qbar, ms$ubar, ms$b, ms$t, ms$df, ms$fmi, ms$r), 1e-10)
}
imp <- mice_norm(d3, m = 10L, maxit = 5L, seed = 11L)
f1 <- lapply(imp$imputations, function(z) lm(SBP ~ BMI + AGE, z))
mv1 <- pool_rubin_mv(matrix(vapply(f1, function(f) coef(f)[[2]], 0), ncol = 1), lapply(f1, function(f) vcov(f)[2, 2, drop = FALSE]), 2)
sc <- pool_rubin(vapply(f1, function(f) coef(f)[[2]], 0), vapply(f1, function(f) vcov(f)[2, 2], 0))
close(mv1$D1, ((sc[['qbar']] - 2) / sqrt(sc[['T']]))^2, 1e-10)   # k = 1: D1 = t²
Q2 <- t(vapply(f1, function(f) coef(f)[2:3], numeric(2))); U2 <- lapply(f1, function(f) vcov(f)[2:3, 2:3])
mv2 <- pool_rubin_mv(Q2, U2)
W2 <- Reduce(`+`, U2) / 10; B2 <- cov(Q2); rb <- (1 + 1/10) * sum(diag(B2 %*% solve(W2))) / 2
close(c(mv2$rbar, mv2$D1), c(rb, drop(t(colMeans(Q2)) %*% solve((1 + rb) * W2) %*% colMeans(Q2)) / 2), 1e-8)
if (has_mice) {
  f0 <- lapply(imp$imputations, function(z) lm(SBP ~ 1, z))
  md <- mice::D1(mice::as.mira(f1), mice::as.mira(f0))$result
  # Статистика и r̄ совпадают; df2 в mice – с поправкой Reiter (2007) при известном dfcom.
  close(c(md[1, 'F.value'], md[1, 'RIV']), c(mv2$D1, mv2$rbar), 1e-8)
}

# 5. Импутация: наблюдаемые значения не меняются; при одной неполной переменной регрессия
# не зависит от итераций; фиксированный seed воспроизводит результат.
for (z in imp$imputations) {
  o <- !imp$miss
  stopifnot(!anyNA(z), all(as.matrix(z)[o] == as.matrix(d3)[o]))
}
one <- mice_norm(mar, m = 3L, maxit = 4L, seed = 5L, keep_trace = TRUE)
b <- one$betas
for (l in 1:3) for (k in 1:2) stopifnot(diff(range(b$beta_hat[b$chain == l & b$term == k])) < 1e-12)
stopifnot(identical(mice_norm(d3, m = 2L, maxit = 3L, seed = 9L)$imputations,
                    mice_norm(d3, m = 2L, maxit = 3L, seed = 9L)$imputations))
set.seed(3); y <- c(rnorm(20), rep(NA, 5)); X <- cbind(1, rnorm(25))
yy <- impute_norm(y, X, is.na(y)); stopifnot(identical(yy[1:20], y[1:20]), !anyNA(yy))

# 6. Сверка с mice(method = "norm") на примере с общим паттерном: объединенные оценки
# различаются в пределах шума Монте-Карло (ошибка среднего по m копиям – sqrt(B/m)).
if (has_mice) {
  a <- pool_mice(mice_norm(d3, m = 20L, maxit = 10L, seed = 20L))
  mm <- mice::mice(d3, method = 'norm', m = 20, maxit = 10, seed = 20, printFlag = FALSE)
  bm <- pool_pairs(lapply(seq_len(20), function(l) { z <- mice::complete(mm, l); analyse_pair(z$BMI, z$SBP) }))
  for (p in c('mean_SBP', 'slope_SBP')) {
    x1 <- a$pooled[[p]]; x2 <- bm$pooled[[p]]
    stopifnot(abs(x1[['qbar']] - x2[['qbar']]) < 4 * sqrt(x1[['B']] / 20 + x2[['B']] / 20))
  }
}

# 7. Monte Carlo (если файлы созданы): пересчет сводок из репликаций и контрольные свойства.
# PMM (D138, рисунок слайда pmm): доноры – d наблюдаемых строк с наименьшим |X⁽ᵏ⁾β̂ − X⁽ⁱ⁾β̇|,
# импутация – наблюдаемый САД одного из них; генератор сессии не сдвигается.
rng_before <- .Random.seed
pm <- pmm_example(ex)
stopifnot(identical(.Random.seed, rng_before), is.na(pm$data$SBP[pm$row]), length(pm$donors) == pm$d,
          all(!pm$miss[pm$donors]), pm$chosen %in% pm$donors, pm$imputed == pm$data$SBP[pm$chosen])
obs <- which(!pm$miss)
dist <- abs(drop(cbind(1, pm$data$BMI[obs]) %*% pm$beta_hat) - sum(c(1, pm$bmi) * pm$beta_dot))
stopifnot(max(dist[match(pm$donors, obs)]) <= sort(dist)[pm$d] + 1e-12,
          isTRUE(all.equal(unname(pm$beta_hat), unname(coef(lm(SBP ~ BMI, pm$data))))))

check_mc <- function(prefix, n_methods) {
  s <- read.csv(file.path('data', paste0(prefix, '-summary.csv')))
  iv <- read.csv(file.path('data', paste0(prefix, '-intervals.csv')))
  r <- read.csv(gzfile(file.path('data', paste0(prefix, '-replicates.csv.gz'))), check.names = FALSE)
  B <- unique(s$B); stopifnot(length(B) == 1, B >= 2000, nrow(r) == B * n_methods)
  for (i in seq_len(nrow(s))) {
    v <- r[r$method == s$method[i], s$parameter[i]]
    close(mean(v) - s$truth[i], s$bias[i], 1e-10); close(sd(v) / sqrt(B), s$mcse_mean[i], 1e-10)
  }
  for (i in seq_len(nrow(iv))) {
    d <- r[r$method == iv$method[i], ]
    lo <- d[[paste0('lo_', iv$parameter[i])]]; hi <- d[[paste0('hi_', iv$parameter[i])]]
    close(mean(lo <= iv$truth[i] & iv$truth[i] <= hi), iv$coverage[i], 1e-10)
  }
  cd <- iv[iv$method == 'Full', ]
  stopifnot(all(abs(cd$coverage - .95) < 4 * sqrt(.95 * .05 / B)))
  list(s = s, iv = iv)
}
within <- function(s, method, p, k = 3) {
  r <- s[s$method == method & s$parameter == p, ]; abs(r$bias) < k * r$mcse_mean
}
if (file.exists('data/mi-simple-summary.csv')) {
  a <- check_mc('mi-simple', 4)
  stopifnot(within(a$s, 'FCS', 'mean_SBP'), within(a$s, 'FCS', 'slope_SBP'), within(a$s, 'ML', 'mean_SBP'))
  f <- a$iv[a$iv$method == 'FCS' & a$iv$parameter %in% c('mean_SBP', 'slope_SBP'), ]
  stopifnot(all(abs(f$coverage - .95) < .02))
} else message('data/mi-simple-*.csv нет: запустите scripts/generate_mi_simulation.R')
if (file.exists('data/mi-general-summary.csv')) {
  a <- check_mc('mi-general', 6)
  stopifnot(within(a$s, 'ML+A', 'mean_SBP'), within(a$s, 'FCS+A', 'mean_SBP'))
  # Наклон ML+A и FCS+A: смещение печатается для отчета (оговорка 3.3 поручения), без stopifnot.
  print(a$s[a$s$parameter == 'slope_SBP', c('method', 'bias', 'mcse_mean')], digits = 3)
} else message('data/mi-general-*.csv нет: запустите scripts/generate_mi_simulation.R')

cat('OK: data/ не изменены; пример с общим паттерном и истинные значения; ММП при общем паттерне;',
    'правила Рубина (скалярные и D1); импутация norm и MICE; пример PMM;',
    if (has_mice) 'сверка с mice;' else 'mice не установлен;', 'Monte Carlo.\n')
