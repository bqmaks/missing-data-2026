# Monte Carlo блока множественной импутации (D105). Запуск из корня проекта:
#   Rscript scripts/generate_mi_simulation.R            # обе симуляции
#   Rscript scripts/generate_mi_simulation.R simple     # только часть A (около 3 мин)
#   Rscript scripts/generate_mi_simulation.R general    # только общий паттерн (около 30 мин)
# Результаты: data/mi-simple-*.csv, data/mi-general-*.csv; render читает готовые файлы.
source('r/example.R')
source('r/advanced.R')
source('r/simulation.R')
source('r/mi.R')
source('r/simulation-mi.R')
which <- commandArgs(trailingOnly = TRUE)
if (!length(which)) which <- c('simple', 'general')
if ('simple' %in% which) {
  s <- run_mi_simulation_simple()
  export_mi_simulation(s, 'mi-simple')
  print(merge(subset(s$summary, parameter %in% c('mean_SBP', 'slope_SBP')),
              s$intervals, by = c('scenario', 'method', 'parameter', 'B'))[
    , c('method', 'parameter', 'bias', 'mcse_mean', 'empirical_se', 'coverage', 'mean_width')], digits = 4)
}
if ('general' %in% which) {
  g <- run_mi_simulation_general()
  export_mi_simulation(g, 'mi-general')
  print(merge(subset(g$summary, parameter %in% c('mean_SBP', 'slope_SBP')),
              g$intervals, by = c('scenario', 'method', 'parameter', 'B'))[
    , c('method', 'parameter', 'bias', 'mcse_mean', 'empirical_se', 'coverage', 'mean_width')], digits = 4)
}
