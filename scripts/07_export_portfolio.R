# 07_export_portfolio.R
# Esportazione dataset per Power BI e generazione automatica del README portfolio

library(tidyverse)

# 1. Caricamento risultati finali della pipeline
daily_econ  <- readRDS('data/processed/famara_daily_economics.rds')
annual_econ <- read_csv('data/processed/famara_annual_economics.csv', show_col_types = FALSE)
aal_tbl     <- read_csv('data/processed/famara_climate_aal_summary.csv', show_col_types = FALSE)
prc_tbl     <- read_csv('data/processed/famara_parametric_pricing.csv', show_col_types = FALSE)
mc_priced   <- readRDS('data/processed/famara_mc_priced.rds')

# 2. Esportazione tabelle pulite per Power BI in output/powerbi/
dir.create('output/powerbi', recursive = TRUE, showWarnings = FALSE)

daily_econ %>%
  select(date, year, month, hs_mean, tp_mean, dir_deg, regime, is_surfable, is_solid, is_storm,
         demand_idx, capture_rate, potential_rev_eur, realized_rev_eur, weather_loss_eur) %>%
  write_csv('output/powerbi/pbi_historical_daily.csv')

write_csv(annual_econ, 'output/powerbi/pbi_annual_summary.csv')
write_csv(aal_tbl,     'output/powerbi/pbi_climate_aal_summary.csv')
write_csv(prc_tbl,     'output/powerbi/pbi_parametric_pricing.csv')
write_csv(mc_priced,   'output/powerbi/pbi_mc_distributions.csv')

# 3. Estrazione parametri contrattuali per il README
mc_base   <- mc_priced %>% filter(scenario == 'Baseline (Historical)')
att_point <- as.integer(round(as.numeric(quantile(mc_base$surfable_days, 0.20)), 0))
exh_point <- as.integer(round(as.numeric(quantile(mc_base$surfable_days, 0.01)), 0))
sens_fit  <- lm(realized_k ~ surfable_days, data = mc_base)
tick_k    <- round(coef(sens_fit)[['surfable_days']], 2)
limit_k   <- round((att_point - exh_point) * tick_k, 1)
r2_basis  <- round(summary(sens_fit)$r.squared, 3)

# 4. Generazione automatica del README.md definitivo (in inglese per portfolio)
readme_lines <- c(
  '# Surfonomics & Coastal Climate Risk: Actuarial Modeling of Caleta de Famara (Lanzarote)',
  '',
  '## Executive Summary',
  'This project bridges **environmental economics (Surfonomics)**, **oceanographic reanalysis data**, and **actuarial risk modeling** to quantify the physical climate risk facing the surf ecosystem of Caleta de Famara, Lanzarote.',
  '',
  'Using multi-decade offshore wave hindcast data from **Copernicus Marine Service (WAVERYS)** and a 5,000-year **monthly block-bootstrap Monte Carlo** simulation, the pipeline estimates baseline economic exposure, projects **Average Annual Loss (AAL)** under 2050 IPCC sea-level rise and swell-shift scenarios, and prices a **parametric swell-drought insurance cover**.',
  '',
  '---',
  '',
  '## Key Quantitative Results',
  '',
  '### 1. Climate Stress Test & Revenue Exposure (2050 Horizon)',
  '| Scenario | Avg Surfable Days/Yr | Expected Revenue (k EUR) | Climate AAL (k EUR) | 1-in-20 Yr VaR (k EUR) | Revenue Change |',
  '| :--- | :---: | :---: | :---: | :---: | :---: |',
  sprintf('| **%s** | %.1f | %.1f | %.1f | %.1f | %.2f%% |',
          aal_tbl$scenario, aal_tbl$avg_surfable_days, aal_tbl$expected_rev_k,
          aal_tbl$climate_aal_k, aal_tbl$rev_var95_k, aal_tbl$rev_drop_pct),
  '',
  '### 2. Parametric Swell-Drought Cover Design & Repricing',
  '- **Underlying Physical Index:** Annual workable swell days (`0.7m <= Hs <= 3.0m`, `Tp >= 9.5s`, `WNW-N` window)',
  sprintf('- **Attachment / Exhaustion:** Trigger `< %d days/yr` (1-in-5 yr) | Exhaustion at `%d days/yr` (1-in-100 yr)', att_point, exh_point),
  sprintf('- **Payout Structure:** `%.2f k EUR` per missing day up to `%.1f k EUR` policy limit (`R2 = %.3f` vs. ecosystem revenue)', tick_k, limit_k, r2_basis),
  '',
  '| Scenario | Trigger Prob. | Pure Premium (k EUR) | Technical Premium (k EUR) | Tail TVaR 95% (k EUR) | Climate Repricing |',
  '| :--- | :---: | :---: | :---: | :---: | :---: |',
  sprintf('| **%s** | %.1f%% | %.2f | %.2f | %.2f | %+.1f%% |',
          prc_tbl$scenario, prc_tbl$att_prob_pct, prc_tbl$pure_prem_k,
          prc_tbl$tech_prem_k, prc_tbl$tvar95_pay_k, prc_tbl$prem_repricing_pct),
  '',
  '---',
  '',
  '## Visual Outputs',
  '- `output/01_famara_seasonality.png` — Monthly distribution of swell regimes (`Surfable_Solid`, `Surfable_Standard`, `Storm_Closeout`, `Flat`).',
  '- `output/02_famara_annual_volatility.png` — Interannual volatility of workable swell days (±1 SD band).',
  '- `output/03_climate_revenue_shift.png` — Monte Carlo revenue density shift under SSP2-4.5 and SSP5-8.5.',
  '- `output/04_parametric_ep_curve.png` — Exceedance Probability (EP) curves for the parametric swell-drought structure.',
  '',
  '---',
  '',
  '## Repository & Pipeline Architecture',
  '- `scripts/01_explore_waves.R` — NetCDF ingestion, circular directional averaging, daytime aggregation.',
  '- `scripts/02_surfable_index.R` — Physical regime classification and Surfable Day Index.',
  '- `scripts/03_visualize_waves.R` — Exploratory oceanographic visualizations (`ggplot2`).',
  '- `scripts/04_economic_exposure.R` — Local surf ecosystem exposure and regime capture rates.',
  '- `scripts/05_climate_stress_test.R` — Monthly block-bootstrap Monte Carlo and 2050 AAL estimation.',
  '- `scripts/06_parametric_product.R` — Basis-risk regression calibration, parametric pricing, and EP curves.',
  '- `scripts/07_export_portfolio.R` — Power BI data mart export and automated Markdown reporting.'
)

writeLines(readme_lines, 'README.md')
file.edit('README.md')
cat('\nPipeline completata! File Power BI salvati in output/powerbi/ e README.md aggiornato.\n')
