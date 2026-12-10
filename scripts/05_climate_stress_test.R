# 05_climate_stress_test.R
# Simulazione Monte Carlo (Block-Bootstrap) e stima Climate AAL al 2050

library(tidyverse)

# 1. Carica serie economica giornaliera e filtra anni completi
daily_econ <- readRDS('data/processed/famara_daily_economics.rds')

complete_years <- daily_econ %>%
  count(year) %>%
  filter(n >= 350) %>%
  pull(year)

# 2. Aggregazione in blocchi mensili storici (preserva stagionalita' e durata swell)
monthly_blocks <- daily_econ %>%
  filter(year %in% complete_years) %>%
  group_by(year, month) %>%
  summarise(
    pot_rev  = sum(potential_rev_eur),
    rev_base = sum(realized_rev_eur),
    rev_std  = sum(realized_rev_eur[regime == 'Surfable_Standard']),
    rev_sol  = sum(realized_rev_eur[regime == 'Surfable_Solid']),
    days_std = sum(regime == 'Surfable_Standard'),
    days_sol = sum(regime == 'Surfable_Solid'),
    .groups  = 'drop'
  )

# 3. Funzione di simulazione Monte Carlo per scenario climatico
run_climate_mc <- function(blocks_df, scenario_name, slr_prob, swell_prob, n_sim = 5000, seed = 42) {
  set.seed(seed)
  
  # Estrai n_sim blocchi per ciascuno dei 12 mesi dell'anno
  sim_grid <- map_dfr(1:12, function(m) {
    pool <- blocks_df %>% filter(month == m)
    idx  <- sample(seq_len(nrow(pool)), size = n_sim, replace = TRUE)
    pool[idx, ] %>% mutate(sim_id = seq_len(n_sim))
  })
  
  # Applica transizioni stocastiche di regime dovute a SLR e shift degli swell
  sim_annual <- sim_grid %>%
    mutate(
      lost_std_days = rbinom(n(), size = days_std, prob = slr_prob),
      lost_sol_days = rbinom(n(), size = days_sol, prob = swell_prob),
      # Perdita unitaria: standard (1.00 -> 0.35 = -65%), solid (0.85 -> 0.35 = -58.8%)
      loss_slr_eur   = if_else(days_std > 0, lost_std_days * (rev_std / days_std) * 0.65, 0),
      loss_swell_eur = if_else(days_sol > 0, lost_sol_days * (rev_sol / days_sol) * (0.50 / 0.85), 0),
      rev_scen_eur   = rev_base - loss_slr_eur - loss_swell_eur,
      surf_days_scen = (days_std - lost_std_days) + (days_sol - lost_sol_days)
    ) %>%
    group_by(sim_id) %>%
    summarise(
      scenario      = scenario_name,
      surfable_days = sum(surf_days_scen),
      potential_k   = sum(pot_rev) / 1000,
      realized_k    = sum(rev_scen_eur) / 1000,
      weather_loss_k = (sum(pot_rev) - sum(rev_scen_eur)) / 1000,
      climate_loss_k = (sum(loss_slr_eur) + sum(loss_swell_eur)) / 1000,
      .groups = 'drop'
    )
  
  return(sim_annual)
}

# 4. Esecuzione dei 3 scenari (5.000 anni sintetici ciascuno)
mc_base   <- run_climate_mc(monthly_blocks, 'Baseline (Historical)', slr_prob = 0.00, swell_prob = 0.00)
mc_ssp245 <- run_climate_mc(monthly_blocks, 'SSP2-4.5 (2050 Moderate)', slr_prob = 0.08, swell_prob = 0.10)
mc_ssp585 <- run_climate_mc(monthly_blocks, 'SSP5-8.5 (2050 Severe)', slr_prob = 0.16, swell_prob = 0.20)

mc_all <- bind_rows(mc_base, mc_ssp245, mc_ssp585) %>%
  mutate(scenario = factor(scenario, levels = c('Baseline (Historical)', 'SSP2-4.5 (2050 Moderate)', 'SSP5-8.5 (2050 Severe)')))

# 5. Tabella attuariale di confronto: AAL, VaR 95% e TVaR 95%
aal_summary <- mc_all %>%
  group_by(scenario) %>%
  summarise(
    avg_surfable_days = round(mean(surfable_days), 1),
    expected_rev_k    = round(mean(realized_k), 1),
    total_weather_aal_k = round(mean(weather_loss_k), 1),
    climate_aal_k     = round(mean(climate_loss_k), 1),
    rev_var95_k       = round(quantile(realized_k, 0.05), 1),
    rev_tvar95_k      = round(mean(realized_k[realized_k <= quantile(realized_k, 0.05)]), 1),
    .groups = 'drop'
  ) %>%
  mutate(
    rev_drop_pct = round((expected_rev_k / first(expected_rev_k) - 1) * 100, 2)
  )

cat('\n--- STRESS TEST CLIMATICO 2050: METRICHE ATTUARIALI (k EUR) ---\n')
print(aal_summary)

# 6. Salvataggio simulazioni e tabella riepilogativa
saveRDS(mc_all, 'data/processed/famara_mc_simulations.rds')
write_csv(aal_summary, 'data/processed/famara_climate_aal_summary.csv')
