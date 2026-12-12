# Отображение блока множественной импутации (D105): таблицы и рисунки новых слайдов.
# Расчеты – r/mi.R и r/simulation-mi.R; стиль – как в r/slides.R (D21, D37, D39, D42, D66).

# Таблица покрытия и средней ширины 95% ДИ для выбранных методов и параметров (стиль
# uncertainty_table(), без цвета – D66, «Покрытие (%)» – D93). methods: код → индекс θ̂.
# sim – сводка Monte Carlo со смещением: смещенные пары «метод – параметр» бледнее (D109).
mi_uncertainty_table <- function(iv, methods, pars = c('mean_SBP', 'slope_SBP'), scenario = unique(iv$scenario),
                                 sim = NULL) {
  labels <- c(mean_SBP = '\\mu_{\\text{САД}}', correlation = '\\rho_{XY}',
              slope_SBP = '\\beta_{\\text{САД}\\mid\\text{ИМТ}}', slope_BMI = '\\beta_{\\text{ИМТ}\\mid\\text{САД}}')
  digits <- c(mean_SBP = 2, correlation = 3, slope_SBP = 3, slope_BMI = 4)
  cat('\n```{=html}\n<table class="estimates uncertainty-table"><thead><tr><th rowspan="2">Метод</th>',
      paste0('<th colspan="2">', theta_tex(labels[pars]), '</th>', collapse = ''), '</tr><tr>',
      strrep('<th>Покрытие (%)</th><th>Ширина</th>', length(pars)), '</tr></thead><tbody>', sep = '')
  for (m in names(methods)) {
    cells <- vapply(pars, function(p) {
      r <- iv[iv$scenario == scenario & iv$method == m & iv$parameter == p, ]
      stopifnot(nrow(r) == 1)
      td <- if (cell_biased(sim, m, scenario, p)) '<td class="biased-dim">' else '<td>'
      paste0(td, fmt(100 * r$coverage, 1), '</td>', td, fmt(r$mean_width, digits[[p]]), '</td>')
    }, character(1))
    cat('<tr><th scope="row">', theta_tex(paste0('\\boldsymbol{\\hat\\theta}_{\\mathbf{', methods[[m]], '}}')),
        '</th>', paste(cells, collapse = ''), '</tr>', sep = '')
  }
  cat('</tbody></table>\n```\n')
}

# Оценки μ_САД по импутированным наборам Ḋ_ℓ части A: θ̂_ℓ, U_ℓ и 95% ДИ по каждому Ḋ_ℓ (t, n − 1).
copy_stats <- function(mi) {
  z <- mi$simple_imp$imputations
  q <- vapply(z, function(d) mean(d$SBP), 0)
  u <- vapply(z, function(d) var(d$SBP) / nrow(d), 0)
  h <- qt(.975, nrow(z[[1]]) - 1) * sqrt(u)
  data.frame(l = seq_along(q), q = q, u = u, lo = q - h, hi = q + h)
}

# Первые k наборов Ḋ_ℓ и итог правил Рубина (экран «Rubin's rules», μ_САД, m = 20).
# Горизонтальная таблица: Ḋ_ℓ по столбцам, строки ℓ, θ̂_ℓ, U_ℓ – чтобы поместиться под формулами.
rubin_copies_table <- function(mi, k = 5) {
  cs <- copy_stats(mi); p <- mi$simple$pooled$mean_SBP; m <- nrow(cs)
  # x – значения для Ḋ_ℓ, ℓ = 1, …, k и m: между ними столбец «…».
  row <- function(head, x) paste0('<tr><th scope="row">', head, '</th>',
                                  paste0('<td>', x[-length(x)], '</td>', collapse = ''),
                                  '<td>…</td><td>', x[length(x)], '</td></tr>')
  idx <- c(1:k, m)
  head <- paste0('<tr><th>\\(\\ell\\)</th>', paste0('<th>', c(1:k, '…', m), '</th>', collapse = ''), '</tr>')
  cat('\n```{=html}\n<table class="estimates rubin-copies"><thead>', head, '</thead><tbody>',
      row('\\(\\widehat\\theta_\\ell\\)', fmt(cs$q[idx], 2)),
      row('\\(U_\\ell\\)', fmt(cs$u[idx], 3)),
      '</tbody></table>\n```\n', sep = '')
  invisible(p)
}

# Рисунок: 20 оценок μ_САД с 95% ДИ по Ḋ_ℓ (красные – по импутированным данным, D39)
# и объединенная оценка с интервалом по T (толстая красная); тонкая черная – истина.
plot_rubin_copies <- function(mi, ex) {
  old <- par(no.readonly = TRUE); on.exit(par(old))
  cs <- copy_stats(mi); p <- mi$simple$pooled$mean_SBP; m <- nrow(cs)
  red <- course_colors[['imputed']]
  par(mar = c(4.2, 7.6, .8, .8), mgp = c(2.8, .8, 0), family = 'sans', cex = 1.05)
  y <- c(rev(seq_len(m)) + 1.6, 0)
  xr <- range(cs$lo, cs$hi, p[['lo']], p[['hi']], ex$truth[['mean_SBP']]) + c(-.15, .15)
  plot(NA, xlim = xr, ylim = c(-.8, m + 2.4), yaxt = 'n', xlab = 'САД (мм рт. ст.)', ylab = '', bty = 'l', las = 1)
  grid(ny = NA, col = '#eeeeee')
  axis(2, at = c(y[1], y[m], 0), labels = c('ℓ = 1', paste0('ℓ = ', m), 'Объединенная'),
       las = 1, tick = FALSE, cex.axis = .95)
  segments(cs$lo, y[1:m], cs$hi, y[1:m], col = adjustcolor(red, .6), lwd = 1.6)
  points(cs$q, y[1:m], pch = 16, cex = .8, col = red)
  segments(p[['lo']], 0, p[['hi']], 0, col = red, lwd = estimate_lwd + 1)
  points(p[['qbar']], 0, pch = 16, cex = 1.5, col = red)
  abline(v = ex$truth[['mean_SBP']], col = truth_color, lwd = truth_lwd)
}

# Сетка паттерна примера с общим паттерном: четыре типа строк, высота строки пропорциональна
# их числу; справа – число строк и доля. Синий – наблюдается, красный – пропуск (D21).
general_pattern_svg <- function(ge, width = 640, height = 560) {
  counts <- table(ge$type)
  M <- rbind(complete = c(0, 0, 0), no_sbp = c(0, 1, 0), no_bmi = c(1, 0, 0), none = c(1, 1, 0))
  header <- 58; left <- 10; colw <- 118; gap <- 5; textx <- left + 3 * colw + 26
  avail <- height - header - 10 - gap * 3
  h <- avail * as.numeric(counts) / sum(counts)
  cat('<svg class="pattern-panel general-pattern" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 ', width, ' ', height,
      '" role="img" aria-label="Четыре типа строк: полные, без САД, без ИМТ, без обоих; синий – наблюдается, красный – пропуск">\n', sep = '')
  for (j in 1:3) cat(sprintf('<text class="pattern-col" x="%.1f" y="40" text-anchor="middle">%s</text>\n',
                             left + (j - 1) * colw + (colw - gap) / 2, c('ИМТ', 'САД', 'Возраст')[j]))
  y <- header
  for (i in seq_len(nrow(M))) {
    for (j in 1:3) cat(sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" fill="%s"/>\n',
                               left + (j - 1) * colw, y, colw - gap, h[i],
                               course_colors[[if (M[i, j]) 'missing' else 'observed']]))
    cat(sprintf('<text class="pattern-count" x="%.1f" y="%.1f" dominant-baseline="central">%d (%s%%)</text>\n',
                textx, y + h[i] / 2, counts[[i]], fmt(100 * counts[[i]] / sum(counts), 1)))
    y <- y + h[i] + gap
  }
  cat('</svg>\n')
}

# Диаграмма рассеяния примера с общим паттерном: полные пары синие; скрытые значения
# красные, тип строки – формой маркера (× – нет САД, + – нет ИМТ, ◇ – нет обоих);
# rug: синие – наблюдаемые значения, красные – пропуски; тонкие черные – истинные регрессии.
plot_general_example <- function(mi, ex) {
  old <- par(no.readonly = TRUE); on.exit(par(old))
  ge <- mi$general; d <- ge$complete; tp <- ge$type
  blue <- course_colors[['observed']]; red <- course_colors[['missing']]
  par(mar = c(4.2, 4.7, .6, .7), mgp = c(2.8, .8, 0), family = 'sans', pty = 's')
  plot(d$BMI, d$SBP, type = 'n', xlab = 'ИМТ (кг/м²)', ylab = 'САД (мм рт. ст.)',
       xlim = range(d$BMI) + c(-.4, .4), ylim = range(d$SBP) + c(-3, 3), bty = 'l', las = 1)
  grid(col = '#eeeeee')
  ok <- tp == 'complete'
  points(d$BMI[ok], d$SBP[ok], pch = 16, cex = .65, col = adjustcolor(blue, .5))
  shapes <- c(no_sbp = 4, no_bmi = 3, none = 5)
  for (k in names(shapes)) points(d$BMI[tp == k], d$SBP[tp == k], pch = shapes[[k]], cex = .65, col = red)
  rc <- function(col) adjustcolor(col, .45)
  rug(d$BMI[!ge$masks$BMI], side = 1, ticksize = .025, lwd = .6, col = rc(blue))
  rug(d$BMI[ge$masks$BMI], side = 1, ticksize = .025, lwd = .6, col = rc(red))
  rug(d$SBP[!ge$masks$SBP], side = 2, ticksize = .025, lwd = .6, col = rc(blue))
  rug(d$SBP[ge$masks$SBP], side = 2, ticksize = .025, lwd = .6, col = rc(red))
  tr <- ex$truth
  abline(tr[['intercept_SBP']], tr[['slope_SBP']], col = truth_color, lwd = truth_lwd)
  abline(a = -tr[['intercept_BMI']] / tr[['slope_BMI']], b = 1 / tr[['slope_BMI']], col = truth_color, lwd = truth_lwd)
  legend('topleft', c('нет САД', 'нет ИМТ', 'нет обоих'), pch = shapes, col = red, bty = 'n', cex = .95)
}

# Три пары переменных примера с общим паттерном (П14, D113): ИМТ–САД, Возраст–ИМТ,
# Возраст–САД, возраст по оси X. Только точки и rug, без линий. Как scatter() на слайдах
# механизмов: синие точки – строки, где наблюдаются обе переменные пары; красные крестики –
# скрытые значения строк с пропуском хотя бы одной из двух. Rug: синие – наблюдаемые
# значения, красные – пропуски на месте скрытых значений (D44, D67); возраст наблюдается всегда.
plot_general_pairs <- function(mi) {
  old <- par(no.readonly = TRUE); on.exit(par(old))
  ge <- mi$general; d <- ge$complete
  blue <- course_colors[['observed']]; red <- course_colors[['missing']]
  miss <- list(BMI = ge$masks$BMI, SBP = ge$masks$SBP, AGE = rep(FALSE, nrow(d)))
  lab <- c(BMI = 'ИМТ (кг/м²)', SBP = 'САД (мм рт. ст.)', AGE = 'Возраст (лет)')
  pad <- c(BMI = .4, SBP = 3, AGE = 1)
  lim <- function(v) range(d[[v]]) + c(-1, 1) * pad[[v]]
  par(mfrow = c(1, 3), mar = c(4.2, 4.7, .6, .7), mgp = c(2.8, .8, 0), family = 'sans', cex = 1, pty = 's')
  for (p in list(c('BMI', 'SBP'), c('AGE', 'BMI'), c('AGE', 'SBP'))) {
    x <- d[[p[1]]]; y <- d[[p[2]]]; hid <- miss[[p[1]]] | miss[[p[2]]]
    plot(x, y, type = 'n', xlab = lab[[p[1]]], ylab = lab[[p[2]]], xlim = lim(p[1]), ylim = lim(p[2]),
         bty = 'l', las = 1)
    grid(col = '#eeeeee')
    points(x[hid], y[hid], pch = 4, cex = .6, col = red)
    points(x[!hid], y[!hid], pch = 16, cex = .65, col = adjustcolor(blue, .5))
    for (k in 1:2) {
      v <- p[k]; m <- miss[[v]]
      rug(d[[v]][!m], side = k, ticksize = .025, lwd = .6, col = adjustcolor(blue, .35))
      if (any(m)) rug(d[[v]][m], side = k, ticksize = .025, lwd = .6, col = adjustcolor(red, .55))
    }
  }
}

# PMM (D138): MAR-выборка сквозного примера. Синие точки – полные пары (0.3), толстая синяя –
# E(САД | ИМТ) по полным парам (β̂); серый пунктир – ИМТ строки i с пропущенным САД; крупные
# синие точки – d доноров (ближайшие предсказания X⁽ᵏ⁾β̂ к X⁽ⁱ⁾β̇; при одном предикторе – ближайшие
# ИМТ), выбранный донор красный: его наблюдаемый САД – импутация ẏ⁽ⁱ⁾. Предсказание X⁽ⁱ⁾β̇ не
# рисуется: оно почти совпадает с САД двух доноров (число – в заметках). Rug: ИМТ синий
# (наблюдается всегда), САД – синие наблюдаемые, красные пропуски на месте скрытых значений (D67).
plot_pmm <- function(pm) {
  old <- par(no.readonly = TRUE); on.exit(par(old))
  d <- pm$data; miss <- pm$miss
  blue <- course_colors[['observed']]; red <- course_colors[['imputed']]
  par(mar = c(4.2, 4.7, .6, .7), mgp = c(2.8, .8, 0), family = 'sans', cex = 1.05, pty = 's')
  plot(d$BMI, pm$hidden_all, type = 'n', xlab = 'ИМТ (кг/м²)', ylab = 'САД (мм рт. ст.)',
       xlim = range(d$BMI) + c(-.4, .4), ylim = range(pm$hidden_all) + c(-3, 3), bty = 'l', las = 1)
  grid(col = '#eeeeee')
  points(d$BMI[!miss], d$SBP[!miss], pch = 16, cex = .65, col = adjustcolor(blue, .3))
  rug(d$BMI, side = 1, ticksize = .025, lwd = .6, col = adjustcolor(blue, .35))
  rug(d$SBP[!miss], side = 2, ticksize = .025, lwd = .6, col = adjustcolor(blue, .35))
  rug(pm$hidden_all[miss], side = 2, ticksize = .025, lwd = .6, col = adjustcolor(red, .55))
  abline(pm$beta_hat[1], pm$beta_hat[2], col = blue, lwd = estimate_lwd)
  abline(v = pm$bmi, col = '#9AA1A9', lty = 2, lwd = 1.4)
  other <- setdiff(pm$donors, pm$chosen)
  points(d$BMI[other], d$SBP[other], pch = 21, cex = 1.8, lwd = 1.2, col = 'white', bg = blue)
  points(d$BMI[pm$chosen], d$SBP[pm$chosen], pch = 21, cex = 1.9, lwd = 1.2, col = 'white', bg = red)
}

# Итерации MICE на примере с общим паттерном (keep_trace): верхний ряд – первая цепочка
# после шага 0 и итераций 1, 2, maxit; нижний ряд – трассы всех m цепочек (тонкие линии, D131).
plot_mice_iterations <- function(mi, show = c(0, 1, 2, 10)) {
  old <- par(no.readonly = TRUE); on.exit(par(old))
  tr <- mi$trace; ge <- mi$general; miss <- tr$miss
  blue <- course_colors[['observed']]; red <- course_colors[['imputed']]
  layout(matrix(c(1:4, 5, 5, 6, 6), 2, byrow = TRUE), heights = c(1, .82))
  par(family = 'sans', mgp = c(2.4, .7, 0), las = 1, cex = 1)
  ok <- !miss[, 'BMI'] & !miss[, 'SBP']
  shapes <- list(no_sbp = 17, no_bmi = 15, none = 18)
  xl <- range(sapply(tr$states, function(z) range(z[, 'BMI']))); yl <- range(sapply(tr$states, function(z) range(z[, 'SBP'])))
  for (k in show) {
    z <- tr$states[[as.character(k)]]
    par(mar = c(3.8, if (k == show[1]) 4.2 else 2.2, 2.4, .5))
    plot(z[ok, 'BMI'], z[ok, 'SBP'], pch = 16, cex = .45, col = adjustcolor(blue, .3), xlim = xl, ylim = yl,
         xlab = 'ИМТ', ylab = if (k == show[1]) 'САД' else '', yaxt = if (k == show[1]) 's' else 'n', bty = 'l',
         main = if (k == 0) 'Шаг 0' else paste('Итерация', k), font.main = 1, cex.main = 1.15)
    for (s in names(shapes)) {
      i <- ge$type == s
      points(z[i, 'BMI'], z[i, 'SBP'], pch = shapes[[s]], cex = .5, col = adjustcolor(red, .75))
    }
  }
  chains <- split(tr$trace, tr$trace$chain)
  reds <- colorRampPalette(c(red, '#F0A8C0'))(length(chains))
  panel <- function(col, ylab, truth) {
    yr <- range(tr$trace[[col]], truth)
    plot(NA, xlim = range(tr$trace$iteration), ylim = yr, xlab = 'Итерация', ylab = ylab, bty = 'l')
    for (i in seq_along(chains)) lines(chains[[i]]$iteration, chains[[i]][[col]], col = reds[i], lwd = .9)
  }
  par(mar = c(3.9, 5.2, .8, .8))
  panel('mean_SBP', 'Среднее импутированных\nзначений САД', NULL)
  par(mar = c(3.9, 5.2, .8, .8))
  panel('cor_imputed', 'Корреляция ИМТ–САД\nв строках с пропусками', NULL)
}

# Схема Impute – Analyze – Pool: неполная таблица → m импутированных наборов Ḋ_ℓ → m оценок → одна оценка.
mi_pipeline_svg <- function(gaps = c(100, 90, 85), fragments = FALSE) {
  blue <- course_colors[['observed']]; red <- course_colors[['missing']]
  M <- rbind(c(0, 0), c(0, 1), c(1, 0), c(0, 0), c(0, 1), c(0, 0))
  grid <- function(x0, y0, filled, cw = 34, ch = 16, gap = 3) {
    out <- character(0)
    for (i in seq_len(nrow(M))) for (j in seq_len(ncol(M))) {
      mis <- M[i, j] == 1
      fill <- if (!mis) blue else if (filled) red else '#ffffff'
      stroke <- if (mis) sprintf(' stroke="%s" stroke-width="2"%s', red, if (filled) '' else ' stroke-dasharray="4 3"') else ''
      out <- c(out, sprintf('<rect x="%.1f" y="%.1f" width="%d" height="%d" fill="%s"%s/>',
                            x0 + (j - 1) * (cw + gap), y0 + (i - 1) * (ch + gap), cw - 2, ch - 2, fill, stroke))
    }
    paste(out, collapse = '\n')
  }
  arrow <- function(x1, y1, x2, y2) sprintf('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="#555" stroke-width="2.5" marker-end="url(#mi-arrow)"/>', x1, y1, x2, y2)
  # Левые края столбцов схемы; gaps – добавка к длине стрелок между столбцами (D126: схема шире).
  x_imp <- 260 + gaps[1]; x_th <- 465 + sum(gaps[1:2]); x_pool <- 652 + sum(gaps)
  width <- x_pool + 108
  rows_y <- c(20, 160, 330); labels <- c('1', '2', 'm')
  # Концы стрелок к объединенной оценке разведены по вертикали, наконечники не перекрываются (D127).
  pool_dy <- c(-20, 0, 20); pool_dx <- c(-6, -12, -6)
  # Исходящие стрелки начинаются в 12 единицах от конца подписи θ̂_ℓ, U_ℓ (у «m» подпись шире).
  out_dx <- c(85, 85, 95)
  base <- c(
    '<defs><marker id="mi-arrow" viewBox="0 0 10 10" refX="10" refY="5" markerWidth="6" markerHeight="6" orient="auto"><path d="M0,0 L10,5 L0,10 z" fill="#555"/></marker></defs>',
    # Подписи по центру своих элементов; «Неполные данные» – над исходной таблицей в две строки.
    '<text class="mi-step" x="74" y="112" text-anchor="middle">Неполные</text>',
    '<text class="mi-step" x="74" y="144" text-anchor="middle">данные</text>',
    grid(40, 160, FALSE))
  # Три этапа: Impute (наборы Ḋ_ℓ и стрелки к ним), Analyze (оценки), Pool (объединение).
  impute <- sprintf('<text class="mi-step" x="%.1f" y="-6" text-anchor="middle">Impute</text>', x_imp + 35)
  analyze <- sprintf('<text class="mi-step" x="%.1f" y="-6" text-anchor="middle">Analyze</text>', x_th + 50)
  pool <- sprintf('<text class="mi-step" x="%.1f" y="-6" text-anchor="middle">Pool</text>', x_pool + 18)
  for (k in 1:3) {
    y0 <- rows_y[k]
    impute <- c(impute, arrow(125, 215, x_imp - 10, y0 + 55), grid(x_imp, y0, TRUE))
    analyze <- c(analyze, arrow(x_imp + 80, y0 + 55, x_th - 10, y0 + 55),
              # Крышка – отдельный знак над θ (комбинируемый U+0302 шрифт сдвигает, D95).
              sprintf('<text class="mi-math" x="%.1f" y="%.1f">θ<tspan dy="8" font-size="22">%s</tspan><tspan dy="-8">, U</tspan><tspan dy="8" font-size="22">%s</tspan></text>',
                      x_th, y0 + 64, labels[k], labels[k]),
              sprintf('<text class="mi-math" x="%.1f" y="%.1f">ˆ</text>', x_th + 2, y0 + 50))
    pool <- c(pool, arrow(x_th + out_dx[k], y0 + 55, x_pool + pool_dx[k], 215 + pool_dy[k]))
  }
  impute <- c(impute, sprintf('<text class="mi-dots" x="%.1f" y="318">⋮</text>', x_imp + 32))
  pool <- c(pool, sprintf('<text class="mi-math" x="%.1f" y="224">θ, T</text>', x_pool),
            sprintf('<line x1="%.1f" y1="198" x2="%.1f" y2="198" stroke="#1a1a1a" stroke-width="2"/>', x_pool + 1, x_pool + 15))
  # fragments = TRUE: этапы – фрагменты Reveal с номерами 1–3, синхронно с текстом и кодом слайда (D127).
  stage <- function(x, k) if (fragments) c(sprintf('<g class="fragment mi-stage" data-fragment-index="%d">', k), x, '</g>') else x
  body <- c(base, stage(impute, 1), stage(analyze, 2), stage(pool, 3))
  cat(sprintf('<svg class="mi-pipeline" xmlns="http://www.w3.org/2000/svg" viewBox="0 -40 %d 480" role="img" aria-label="Схема множественной импутации: неполная таблица, m импутированных наборов данных, m оценок, одна объединенная оценка">\n', width),
      paste(body, collapse = '\n'), '\n</svg>\n', sep = '')
}
