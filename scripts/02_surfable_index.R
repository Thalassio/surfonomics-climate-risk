# 02_surfable_index.R
# Costruzione del Surfable Day Index e classificazione regimi ondosi (Famara)

library(tidyverse)
library(lubridate)

# 1. Carica serie giornaliera pulita
waves_daily <- readRDS('data/processed/famara_waves_daily.rds')

# 2. Soglie fisiche calibrate su Caleta de Famara
HS_MIN   <- 0.7   # metri (sotto questa soglia e' troppo piccolo/piatto)
HS_SOLID <- 1.6   # metri (soglia groundswell consistente)
HS_STORM <- 3.0   # metri (oltre questa soglia prevale close-out / mareggiata)
TP_MIN   <- 9.5   # secondi (sotto questa soglia e' wind-chop disordinato)
TP_SOLID <- 11.0  # secondi (groundswell ben formato)
DIR_MIN  <- 285   # gradi (WNW)
DIR_MAX  <- 5     # gradi (N / leggero NNE)

# 3. Classificazione giornaliera
waves_indexed <- waves_daily %>%
  mutate(
    in_dir_window = (dir_deg >= DIR_MIN & dir_deg <= 360) | (dir_deg >= 0 & dir_deg <= DIR_MAX),
    regime = case_when(
      in_dir_window & hs_mean > HS_STORM ~ 'Storm_Closeout',
      in_dir_window & hs_mean >= HS_MIN & hs_mean <= HS_STORM & tp_mean >= TP_MIN &
        hs_mean > HS_SOLID & tp_mean >= TP_SOLID ~ 'Surfable_Solid',
      in_dir_window & hs_mean >= HS_MIN & hs_mean <= HS_STORM & tp_mean >= TP_MIN ~ 'Surfable_Standard',
      TRUE ~ 'Flat_Or_Unfavorable'
    ),
    is_surfable = if_else(regime %in% c('Surfable_Standard', 'Surfable_Solid'), 1L, 0L),
    is_solid    = if_else(regime == 'Surfable_Solid', 1L, 0L),
    is_storm    = if_else(regime == 'Storm_Closeout', 1L, 0L)
  )

# 4. Aggregazione annuale (escludendo eventuali anni incompleti < 350 gg)
annual_summary <- waves_indexed %>%
  group_by(year) %>%
  summarise(
    days_obs      = n(),
    surfable_days = sum(is_surfable),
    solid_days    = sum(is_solid),
    storm_days    = sum(is_storm),
    surfable_pct  = round(mean(is_surfable) * 100, 1),
    .groups = 'drop'
  ) %>%
  filter(days_obs >= 350)

# 5. Profilo stagionale medio (giorni surfabili per mese)
monthly_summary <- waves_indexed %>%
  group_by(month) %>%
  summarise(
    avg_surfable_days = round(mean(is_surfable) * 30.4, 1),
    avg_solid_days    = round(mean(is_solid) * 30.4, 1),
    avg_storm_days    = round(mean(is_storm) * 30.4, 1),
    .groups = 'drop'
  )

# 6. Stampa risultati chiave in Console
cat('\n--- DISTRIBUZIONE STORICA REGIMI ---\n')
print(waves_indexed %>% count(regime) %>% mutate(pct = round(n / sum(n) * 100, 1)))

cat('\n--- RIEPILOGO ANNUALE (BEST & WORST YEARS) ---\n')
print(annual_summary, n = 30)

cat('\n--- PROFILO STAGIONALE MEDIO (GIORNI/MESE) ---\n')
print(monthly_summary, n = 12)

# 7. Salvataggio dataset indicizzati
saveRDS(waves_indexed, 'data/processed/famara_waves_indexed.rds')
write_csv(annual_summary, 'data/processed/famara_annual_summary.csv')
write_csv(monthly_summary, 'data/processed/famara_monthly_summary.csv')
