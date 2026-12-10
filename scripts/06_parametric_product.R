# 06_parametric_product.R
# Design e pricing di una polizza parametrica Swell Drought + EP Curves

library(tidyverse)

# 1. Carica le 15.000 simulazioni Monte Carlo (5.000 x 3 scenari)
mc_all  <- readRDS('data/processed/famara_mc_simulations.rds')
mc_base <- mc_all %>% filter(scenario == 'Baseline (Historical)')

# 2. Calibrazione dei parametri contrattuali sulla Baseline storica
att_point <- round(as.numeric(quantile(mc_base$surfable_days, 0.20)), 0) # Trigger 1-in-5 anni. Sotto questa soglia di giorni surfabili inizia l'indennizzo.
exh_point <- round(as.numeric(quantile(mc_base$surfable_days, 0.01)), 0) # Cap 1-in-100 anni, oltre il quale la polizza paga il 100% del limite

# Sensibilita' economica marginale per giorno surfabile (minimizza il basis risk)
sens_fit  <- lm(realized_k ~ surfable_days, data = mc_base)
tick_k    <- round(coef(sens_fit)[['surfable_days']], 2)
limit_k   <- round((att_point - exh_point) * tick_k, 1)
r2_basis  <- round(summary(sens_fit)$r.squared, 3)

cat('\n--- STRUTTURA CONTRATTO PARAMETRICO (ECOSISTEMA FAMARA) ---\n')
cat('Attachment Point (Trigger):', att_point, 'giorni surfabili/anno\n')
cat('Exhaustion Point (Cap):    ', exh_point, 'giorni surfabili/anno\n')
cat('Tick Size:                 ', tick_k, 'k EUR per giorno mancante\n')
cat('Massimale Polizza (Limit): ', limit_k, 'k EUR (ca.', round(limit_k / 15, 1), 'k EUR/scuola)\n')
cat('R2 Indice vs Ricavi:       ', r2_basis, '\n')
#R2 Indice vs Ricavi: ti dice quanta parte della variabilità finanziaria annua delle scuole surf è spiegata dal solo
#numero di giorni surfabili offshore. Più è alto (tipicamente > 0.80),
#più il prodotto parametrico ha un basso basis risk ed è commercialmente difendibile.

# 3. Applicazione del payoff parametrico su tutti gli scenari
mc_priced <- mc_all %>%
  mutate(
    payout_k      = pmin(limit_k, pmax(0, (att_point - surfable_days) * tick_k)),
    net_rev_k     = realized_k + payout_k,
    is_triggered  = if_else(payout_k > 0, 1L, 0L),
    is_exhausted  = if_else(payout_k >= (limit_k - 1e-6), 1L, 0L)
  )

# 4. Tabella attuariale di pricing: Baseline vs 2050
pricing_summary <- mc_priced %>%
  group_by(scenario) %>%
  summarise(
    att_prob_pct   = round(mean(is_triggered) * 100, 1),
    exh_prob_pct   = round(mean(is_exhausted) * 100, 1),
    pure_prem_k    = round(mean(payout_k), 2),
    sd_payout_k    = round(sd(payout_k), 2),
    tech_prem_k    = round(mean(payout_k) + 0.25 * sd(payout_k), 2),
    tvar95_pay_k   = round(mean(payout_k[payout_k >= quantile(payout_k, 0.95)]), 2),
    .groups = 'drop'
  ) %>%
  mutate(
    prem_repricing_pct = round((tech_prem_k / first(tech_prem_k) - 1) * 100, 1)
  )

cat('\n--- PRICING PARAMETRICO & REPRICING CLIMATICO (k EUR) ---\n')
print(pricing_summary)
#prem_repricing_pct: mostra di quanto dovrebbe aumentare il premio tecnico entro il 2050 per coprire
#lo stesso contratto senza andare in perdita tecnica sotto SSP2-4.5 e SSP5-8.5.

# 5. GRAFICO 3: Shift della distribuzione dei ricavi annui al 2050
scen_colors <- c(
  'Baseline (Historical)'    = '#0B4F6C',
  'SSP2-4.5 (2050 Moderate)' = '#F59E0B',
  'SSP5-8.5 (2050 Severe)'   = '#D95D39'
)

scen_means <- mc_priced %>%
  group_by(scenario) %>%
  summarise(mean_rev = mean(realized_k), .groups = 'drop')

p_shift <- ggplot(mc_priced, aes(x = realized_k, fill = scenario, color = scenario)) +
  geom_density(alpha = 0.22, linewidth = 0.9) +
  geom_vline(data = scen_means, aes(xintercept = mean_rev, color = scenario),
             linetype = 'dashed', linewidth = 0.85, show.legend = FALSE) +
  scale_fill_manual(values = scen_colors) +
  scale_color_manual(values = scen_colors) +
  labs(
    title    = 'Projected Shift in Annual Surf Ecosystem Revenue (2050 Stress Test)',
    subtitle = '5,000-year block-bootstrap Monte Carlo distributions; dashed lines mark expected values',
    x        = 'Annual Realized Revenue (k EUR)',
    y        = 'Probability Density',
    fill     = NULL,
    color    = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = 'bold', size = 13),
    plot.subtitle    = element_text(color = '#475569', size = 10),
    legend.position  = 'bottom',
    panel.grid.minor = element_blank()
  )

print(p_shift)
ggsave('output/03_climate_revenue_shift.png', p_shift, width = 9.5, height = 5.2, dpi = 300, bg = 'white')

# 6. GRAFICO 4: Exceedance Probability (EP) Curve della polizza parametrica
ep_data <- mc_priced %>%
  group_by(scenario) %>%
  arrange(payout_k) %>%
  mutate(exceedance_prob = (1 - (row_number() - 1) / n()) * 100) %>%
  ungroup()

p_ep <- ggplot(ep_data, aes(x = payout_k, y = exceedance_prob, color = scenario)) +
  geom_step(linewidth = 1.05) +
  scale_color_manual(values = scen_colors) +
  labs(
    title    = 'Parametric Swell-Drought Cover: Exceedance Probability (EP) Curve',
    subtitle = paste0('Trigger < ', att_point, ' surfable days/yr | Exhaustion at ', exh_point, ' days | Tick = ', tick_k, 'k EUR/day'),
    x        = 'Annual Parametric Payout (k EUR)',
    y        = 'Exceedance Probability (%)',
    color    = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = 'bold', size = 13),
    plot.subtitle    = element_text(color = '#475569', size = 10),
    legend.position  = 'bottom',
    panel.grid.minor = element_blank()
  )

print(p_ep)
ggsave('output/04_parametric_ep_curve.png', p_ep, width = 9.5, height = 5.2, dpi = 300, bg = 'white')

# 7. Salva tabella pricing e dataset completo
write_csv(pricing_summary, 'data/processed/famara_parametric_pricing.csv')
saveRDS(mc_priced, 'data/processed/famara_mc_priced.rds')

#Con 06_parametric_product.R abbiamo completato l'intera pipeline modellistica
#(dati oceanografici → indice fisico → esposizione economica → stress test Monte Carlo → pricing parametrico).
