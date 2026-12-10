# 01_explore_waves.R
# Estrazione, pulizia e aggregazione giornaliera dati Copernicus WAVERYS (Famara)

library(ncdf4)
library(tidyverse)
library(lubridate)

# 1. Apertura file NetCDF
nc_file <- "data/raw/famara_waves_raw.nc"
nc <- nc_open(nc_file)

# 2. Lettura coordinate e conversione dinamica dell'asse temporale
lat <- ncvar_get(nc, "latitude")
lon <- ncvar_get(nc, "longitude")
time_raw <- as.numeric(ncvar_get(nc, "time"))
time_units <- ncatt_get(nc, "time", "units")$value

origin_dt <- ymd_hms(sub(".*since ", "", time_units), tz = "UTC")
mult <- case_when(
  grepl("^seconds", time_units) ~ 1,
  grepl("^hours", time_units)   ~ 3600,
  grepl("^days", time_units)    ~ 86400,
  TRUE ~ 3600
)
time_utc <- origin_dt + time_raw * mult

# 3. Estrazione variabili (collapse_degen = FALSE mantiene sempre 3D [lon, lat, time])
hs  <- ncvar_get(nc, "VHM0", collapse_degen = FALSE)
tp  <- ncvar_get(nc, "VTPK", collapse_degen = FALSE)
dir <- ncvar_get(nc, "VMDR", collapse_degen = FALSE)

nc_close(nc)

# 4. Costruzione dataframe tidy e rimozione celle su terraferma (NA)
waves_3h <- expand.grid(lon = lon, lat = lat, datetime = time_utc) %>%
  as_tibble() %>%
  mutate(
    hs  = as.vector(hs),
    tp  = as.vector(tp),
    dir = as.vector(dir)
  ) %>%
  filter(!is.na(hs), !is.na(tp), !is.na(dir))

# Verifica quali punti griglia mare sono presenti nel riquadro
grid_points <- waves_3h %>% distinct(lon, lat)
print(grid_points)

# Se ci sono piu' punti mare, tieni il piu' vicino a Caleta de Famara (29.12 N, -13.56 W)
target_point <- grid_points %>%
  mutate(dist = sqrt((lat - 29.12)^2 + (lon - (-13.56))^2)) %>%
  slice_min(dist, n = 1)

waves_clean <- waves_3h %>%
  semi_join(target_point, by = c("lon", "lat")) %>%
  arrange(datetime) %>%
  mutate(
    date  = as_date(datetime),
    hour  = hour(datetime),
    year  = year(datetime),
    month = month(datetime)
  )

# 5. Aggregazione giornaliera (finestra diurna 06:00 - 21:00)
circ_mean_deg <- function(deg) {
  rad <- deg * pi / 180
  (atan2(mean(sin(rad), na.rm = TRUE), mean(cos(rad), na.rm = TRUE)) * 180 / pi) %% 360
}

waves_daily <- waves_clean %>%
  filter(hour >= 6, hour <= 21) %>%
  group_by(date, year, month) %>%
  summarise(
    hs_mean = mean(hs, na.rm = TRUE),
    hs_max  = max(hs, na.rm = TRUE),
    tp_mean = mean(tp, na.rm = TRUE),
    tp_max  = max(tp, na.rm = TRUE),
    dir_deg = circ_mean_deg(dir),
    n_obs   = n(),
    .groups = "drop"
  )

# 6. Salvataggio dataset puliti in data/processed/
saveRDS(waves_clean, "data/processed/famara_waves_3h.rds")
saveRDS(waves_daily, "data/processed/famara_waves_daily.rds")
write_csv(waves_daily, "data/processed/famara_waves_daily.csv")

cat("Salvati", nrow(waves_daily), "giorni dal", as.character(min(waves_daily$date)), "al", as.character(max(waves_daily$date)), "\n")

#hs (Significant Wave Height — altezza significativa, in metri):
#è la media del terzo (33%) delle onde più alte registrate nella finestra di osservazione.
#È il parametro standard che al largo corrisponde all'altezza dell'onda percepita a occhio nudo
#(poi, entrando sul fondale sabbioso di Famara, l'onda rallenta e si alza in modo diverso a seconda della marea e del periodo).

#tp (Peak Wave Period — periodo di picco, in secondi):
#è l'intervallo di tempo tra due creste consecutive della componente ondosa con più energia.
#È la metrica che distingue la qualità:
#6–9 s: onda da vento locale (wind swell), ravvicinata, disordinata e con poca spinta.
#11-12 s: groundswell generato da tempeste oceaniche lontane, con linee lunghe, ordinate e pareti più pulite.

#dir (Mean Wave Direction — direzione media di provenienza, in gradi 0-360:
#indica da dove arrivano le onde (convenzione nautica):
#270 Ovest (W), 315 Nord-Ovest (NW), 0 / 360 = Nord (N), 90 = Est (E).


# Controllo stagionalita' mensile (Hs medio, Tp medio, Direzione dominante)
waves_daily %>%
  group_by(month) %>%
  summarise(
    hs_media_m  = round(mean(hs_mean), 2),
    tp_medio_s  = round(mean(tp_mean), 1),
    dir_media   = round(circ_mean_deg(dir_deg), 0)
  ) %>%
  print(n = 12)
