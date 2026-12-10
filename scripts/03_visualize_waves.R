# 03_visualize_waves.R
# Visualizzazione stagionalita' e volatilita' interannuale (Caleta de Famara)

library(tidyverse)

# 1. Caricamento dati indicizzati
waves_indexed  <- readRDS('data/processed/famara_waves_indexed.rds')
annual_summary <- read_csv('data/processed/famara_annual_summary.csv', show_col_types = FALSE)

# 2. GRAFICO 1: Profilo stagionale dei regimi ondosi (giorni medi/mese)
regime_levels <- c('Surfable_Solid', 'Surfable_Standard', 'Storm_Closeout', 'Flat_Or_Unfavorable')
regime_colors <- c(
  'Surfable_Solid'      = '#0B4F6C',
  'Surfable_Standard'   = '#20A4F3',
  'Storm_Closeout'      = '#D95D39',
  'Flat_Or_Unfavorable' = '#E2E8F0'
)

monthly_plot_data <- waves_indexed %>%
  count(month, regime) %>%
  group_by(month) %>%
  mutate(avg_days = (n / sum(n)) * 30.44) %>%
  ungroup() %>%
  mutate(regime = factor(regime, levels = regime_levels))

p_seasonality <- ggplot(monthly_plot_data, aes(x = month, y = avg_days, fill = regime)) +
  geom_col(width = 0.72, color = 'white', linewidth = 0.2) +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  scale_fill_manual(
    values = regime_colors,
    labels = c(
      'Surfable_Solid'      = 'Surfable: Solid Groundswell (Hs > 1.6m, Tp >= 11s)',
      'Surfable_Standard'   = 'Surfable: Standard (0.7-3.0m, Tp >= 9.5s)',
      'Storm_Closeout'      = 'Storm / Close-out (Hs > 3.0m)',
      'Flat_Or_Unfavorable' = 'Flat / Trade-Wind Chop'
    )
  ) +
  labs(
    title    = 'Seasonal Wave Regime Distribution ? Caleta de Famara (Offshore)',
    subtitle = 'Average monthly days by swell quality and physical hazard threshold (Copernicus WAVERYS)',
    x        = NULL,
    y        = 'Average Days per Month',
    fill     = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = 'bold', size = 13),
    plot.subtitle    = element_text(color = '#475569', size = 10),
    legend.position  = 'bottom',
    legend.text      = element_text(size = 9),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  ) +
  guides(fill = guide_legend(nrow = 2))

print(p_seasonality)
ggsave('output/01_famara_seasonality.png', p_seasonality, width = 9.5, height = 5.5, dpi = 300, bg = 'white')

# 3. GRAFICO 2: Serie storica annuale e volatilita' (base per trigger parametrico)
mean_days <- mean(annual_summary$surfable_days)
sd_days   <- sd(annual_summary$surfable_days)

p_volatility <- ggplot(annual_summary, aes(x = year, y = surfable_days)) +
  annotate(
    'rect', xmin = -Inf, xmax = Inf,
    ymin = mean_days - sd_days, ymax = mean_days + sd_days,
    fill = '#20A4F3', alpha = 0.12
  ) +
  geom_hline(yintercept = mean_days, linetype = 'dashed', color = '#0B4F6C', linewidth = 0.8) +
  geom_line(color = '#0B4F6C', linewidth = 0.9) +
  geom_point(size = 2.8, color = '#0B4F6C') +
  geom_point(
    data = annual_summary %>% filter(surfable_days == min(surfable_days) | surfable_days == max(surfable_days)),
    aes(x = year, y = surfable_days),
    color = '#D95D39', size = 4
  ) +
  annotate(
    'text', x = min(annual_summary$year) + 0.5, y = mean_days + 4,
    label = paste0('Historical Mean: ', round(mean_days, 1), ' days/yr (+-1 SD band)'),
    hjust = 0, size = 3.5, color = '#0B4F6C', fontface = 'bold'
  ) +
  labs(
    title    = 'Interannual Volatility of Surfable Days - Caleta de Famara',
    subtitle = 'Annual count of workable swell days with +-1 SD band and extreme years highlighted',
    x        = 'Year',
    y        = 'Surfable Days per Year'
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = 'bold', size = 13),
    plot.subtitle    = element_text(color = '#475569', size = 10),
    panel.grid.minor = element_blank()
  )

print(p_volatility)
ggsave('output/02_famara_annual_volatility.png', p_volatility, width = 9.5, height = 5, dpi = 300, bg = 'white')

cat('\nGrafici salvati con successo in output/\n')

#Con questo script abbiamo concluso il Blocco 1 (Fisica & Dati)