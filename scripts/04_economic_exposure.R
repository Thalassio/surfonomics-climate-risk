# 04_economic_exposure.R
# Modello di esposizione economica e vulnerabilita' operativa (Caleta de Famara)

library(tidyverse)

# 1. Carica serie storica con regimi ondosi
waves_indexed <- readRDS('data/processed/famara_waves_indexed.rds')

# 2. Parametri economici calibrati su Caleta de Famara (modificabili per sensitivity)
N_SCHOOLS          <- 15   # Scuole surf / surf camp attivi nell'area di Famara
STUDENTS_PER_DAY   <- 12   # Media allievi/clienti surf al giorno per scuola in piena operativita'
SPEND_SURF_DIRECT  <- 55   # EUR/giorno: lezione surf, coaching o noleggio attrezzatura
SPEND_LOCAL_INDIR  <- 65   # EUR/giorno: alloggio, ristorazione e servizi locali legati al surf

# Ricavo giornaliero potenziale a pieno regime (baseline domanda = 1.0)
BASE_DAILY_POTENTIAL <- N_SCHOOLS * STUDENTS_PER_DAY * (SPEND_SURF_DIRECT + SPEND_LOCAL_INDIR)

# Indice di stagionalita' turistica di Lanzarote (affluenza relativa mensile)
seasonality_tbl <- tibble(
  month      = 1:12,
  demand_idx = c(1.05, 1.05, 1.10, 1.00, 0.80, 0.80, 1.00, 1.15, 0.90, 1.10, 1.10, 1.10)
)

# 3. Funzione di vulnerabilita': quota di ricavo catturata per regime ondoso
# - Surfable_Standard: 100% operativita' (principianti, intermedi e free surfer)
# - Surfable_Solid:    85% (meno lezioni principianti con onda grossa, compensato da coaching)
# - Flat_Or_Unfavor:   35% (stop lezioni/noleggi drop-in, resta solo alloggio/attivita' alternative)
# - Storm_Closeout:    15% (bandiera rossa / close-out, cancellazione quasi totale in acqua)
daily_economics <- waves_indexed %>%
  left_join(seasonality_tbl, by = 'month') %>%
  mutate(
    capture_rate = case_when(
      regime == 'Surfable_Standard'   ~ 1.00,
      regime == 'Surfable_Solid'      ~ 0.85,
      regime == 'Flat_Or_Unfavorable' ~ 0.35,
      regime == 'Storm_Closeout'      ~ 0.15
    ),
    potential_rev_eur = BASE_DAILY_POTENTIAL * demand_idx,
    realized_rev_eur  = potential_rev_eur * capture_rate,
    weather_loss_eur  = potential_rev_eur - realized_rev_eur
  )

# 4. Distribuzione annuale dei ricavi e delle perdite da meteo/onde (anni completi)
annual_economics <- daily_economics %>%
  group_by(year) %>%
  summarise(
    days_obs          = n(),
    surfable_days     = sum(is_surfable),
    storm_days        = sum(is_storm),
    potential_rev_k   = round(sum(potential_rev_eur) / 1000, 1),
    realized_rev_k    = round(sum(realized_rev_eur) / 1000, 1),
    weather_loss_k    = round(sum(weather_loss_eur) / 1000, 1),
    capture_pct       = round(sum(realized_rev_eur) / sum(potential_rev_eur) * 100, 1),
    .groups = 'drop'
  ) %>%
  filter(days_obs >= 350)

# 5. Metriche attuariali di sintesi sulla baseline storica
baseline_stats <- annual_economics %>%
  summarise(
    mean_rev_k   = round(mean(realized_rev_k), 1),
    sd_rev_k     = round(sd(realized_rev_k), 1),
    min_rev_k    = round(min(realized_rev_k), 1),
    var95_rev_k  = round(quantile(realized_rev_k, 0.05), 1),
    max_rev_k    = round(max(realized_rev_k), 1)
  )

cat('\n--- RIEPILOGO ECONOMICO ANNUALE (MIGLIAIA DI EUR) ---\n')
print(annual_economics, n = 30)

cat('\n--- METRICHE BASELINE STORICA (k EUR) ---\n')
print(baseline_stats)

#mean_rev_k e sd_rev_k: rappresentano il fatturato annuo atteso e la sua volatilità naturale (in migliaia di euro)
#generati dall'indotto surfistico di Famara sotto il clima storico.

#var95_rev_k (5° percentile) e min_rev_k: mostrano di quanto scende il fatturato locale in un anno sfavorevole (1-su-20 anni),
#dandoti già la misura monetaria del rischio di swell drought che useremo per disegnare la polizza parametrica.

# 6. Salvataggio dataset economici
saveRDS(daily_economics, 'data/processed/famara_daily_economics.rds')
write_csv(annual_economics, 'data/processed/famara_annual_economics.csv')
