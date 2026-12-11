# Отображение блока множественной импутации (D105): таблицы и рисунки новых слайдов.
# Расчеты – r/mi.R и r/simulation-mi.R; стиль – как в r/slides.R (D21, D37, D39, D42, D66).

# Таблица покрытия и средней ширины 95% ДИ для выбранных методов и параметров (стиль
# uncertainty_table(), без цвета – D66, «Покрытие (%)» – D93). methods: код → индекс θ̂.
mi_uncertainty_table <- function(iv, methods, pars = c('mean_SBP', 'slope_SBP'), scenario = unique(iv$scenario)) {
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
      paste0('<td>', fmt(100 * r$coverage, 1), '</td><td>', fmt(r$mean_width, digits[[p]]), '</td>')
    }, character(1))
    cat('<tr><th scope="row">', theta_tex(paste0('\\boldsymbol{\\hat\\theta}_{\\mathbf{', methods[[m]], '}}')),
        '</th>', paste(cells, collapse = ''), '</tr>', sep = '')
  }
  cat('</tbody></table>\n```\n')
}

# Оценки μ_САД по копиям части A: θ̂_ℓ, U_ℓ и 95% ДИ каждой копии (t, n − 1).
copy_stats <- function(mi) {
  z <- mi$simple_imp$imputations
  q <- vapply(z, function(d) mean(d$SBP), 0)
  u <- vapply(z, function(d) var(d$SBP) / nrow(d), 0)
  h <- qt(.975, nrow(z[[1]]) - 1) * sqrt(u)
  data.frame(l = seq_along(q), q = q, u = u, lo = q - h, hi = q + h)
}

# Первые k копий и итог правил Рубина (экран «Rubin's rules», μ_САД, m = 20).
# Горизонтальная таблица: копии по столбцам, строки ℓ, θ̂_ℓ, U_ℓ – чтобы поместиться под формулами.
rubin_copies_table <- function(mi, k = 5) {
  cs <- copy_stats(mi); p <- mi$simple$pooled$mean_SBP; m <- nrow(cs)
  # x – значения для копий 1, …, k и m: между ними столбец «…».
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

# Рисунок: 20 оценок μ_САД с 95% ДИ по копиям (красные – по заполненным данным, D39)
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

# Итерации MICE на примере с общим паттерном (keep_trace): верхний ряд – первая цепочка
# после шага 0 и итераций 1, 2, maxit; нижний ряд – трассы пяти цепочек.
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
    for (i in seq_along(chains)) lines(chains[[i]]$iteration, chains[[i]][[col]], col = reds[i], lwd = 2.2)
  }
  par(mar = c(3.9, 5.2, .8, .8))
  panel('mean_SBP', 'Среднее заполненных\nзначений САД', NULL)
  par(mar = c(3.9, 5.2, .8, .8))
  panel('cor_imputed', 'Корреляция ИМТ–САД\nв строках с пропусками', NULL)
}

# Схема Impute – Analyze – Pool: неполная таблица → m заполненных → m оценок → одна оценка.
mi_pipeline_svg <- function() {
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
  rows_y <- c(20, 160, 330); labels <- c('1', '2', 'm')
  body <- c(
    '<defs><marker id="mi-arrow" viewBox="0 0 10 10" refX="10" refY="5" markerWidth="6" markerHeight="6" orient="auto"><path d="M0,0 L10,5 L0,10 z" fill="#555"/></marker></defs>',
    # Подписи по центру своих элементов; «Неполные данные» – над исходной таблицей в две строки.
    '<text class="mi-step" x="74" y="112" text-anchor="middle">Неполные</text>',
    '<text class="mi-step" x="74" y="144" text-anchor="middle">данные</text>',
    grid(40, 160, FALSE),
    '<text class="mi-step" x="295" y="-6" text-anchor="middle">Impute</text>',
    '<text class="mi-step" x="515" y="-6" text-anchor="middle">Analyze</text>',
    '<text class="mi-step" x="670" y="-6" text-anchor="middle">Pool</text>')
  for (k in 1:3) {
    y0 <- rows_y[k]
    body <- c(body, grid(260, y0, TRUE), arrow(125, 215, 250, y0 + 55), arrow(340, y0 + 55, 455, y0 + 55),
              # Крышка – отдельный знак над θ (комбинируемый U+0302 шрифт сдвигает, D95).
              sprintf('<text class="mi-math" x="465" y="%.1f">θ<tspan dy="8" font-size="22">%s</tspan><tspan dy="-8">, U</tspan><tspan dy="8" font-size="22">%s</tspan></text>',
                      y0 + 64, labels[k], labels[k]),
              sprintf('<text class="mi-math" x="467" y="%.1f">ˆ</text>', y0 + 50),
              arrow(575, y0 + 55, 640, 215))
    if (k == 2) body <- c(body, '<text class="mi-dots" x="292" y="318">⋮</text>')
  }
  body <- c(body, '<text class="mi-math" x="652" y="224">θ, T</text>',
            '<line x1="653" y1="198" x2="667" y2="198" stroke="#1a1a1a" stroke-width="2"/>')
  cat('<svg class="mi-pipeline" xmlns="http://www.w3.org/2000/svg" viewBox="0 -40 760 480" role="img" aria-label="Схема множественной импутации: неполная таблица, m заполненных копий, m оценок, одна объединенная оценка">\n',
      paste(body, collapse = '\n'), '\n</svg>\n', sep = '')
}
