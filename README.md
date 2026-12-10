# Surfonomics & Coastal Climate Risk: Actuarial Modeling of Caleta de Famara (Lanzarote)

## Executive Summary
This project bridges **environmental economics (Surfonomics)**, **oceanographic reanalysis data**, and **actuarial risk modeling** to quantify the physical climate risk facing the surf ecosystem of Caleta de Famara, Lanzarote.

Using multi-decade offshore wave hindcast data from **Copernicus Marine Service (WAVERYS)** and a 5,000-year **monthly block-bootstrap Monte Carlo** simulation, the pipeline estimates baseline economic exposure, projects **Average Annual Loss (AAL)** under 2050 IPCC sea-level rise and swell-shift scenarios, and prices a **parametric swell-drought insurance cover**.

---

## Key Quantitative Results

### 1. Climate Stress Test & Revenue Exposure (2050 Horizon)
| Scenario | Avg Surfable Days/Yr | Expected Revenue (k EUR) | Climate AAL (k EUR) | 1-in-20 Yr VaR (k EUR) | Revenue Change |
| :--- | :---: | :---: | :---: | :---: | :---: |
| **Baseline (Historical)** | 176.5 | 5047.9 | 0.0 | 4765.5 | 0.00% |
| **SSP2-4.5 (2050 Moderate)** | 160.7 | 4846.4 | 201.5 | 4577.9 | -3.99% |
| **SSP5-8.5 (2050 Severe)** | 145.0 | 4644.5 | 403.5 | 4388.9 | -7.99% |

### 2. Parametric Swell-Drought Cover Design & Repricing
- **Underlying Physical Index:** Annual workable swell days (`0.7m <= Hs <= 3.0m`, `Tp >= 9.5s`, `WNW-N` window)
- **Attachment / Exhaustion:** Trigger `< 165 days/yr` (1-in-5 yr) | Exhaustion at `145 days/yr` (1-in-100 yr)
- **Payout Structure:** `12.24 k EUR` per missing day up to `244.8 k EUR` policy limit (`R2 = 0.927` vs. ecosystem revenue)

| Scenario | Trigger Prob. | Pure Premium (k EUR) | Technical Premium (k EUR) | Tail TVaR 95% (k EUR) | Climate Repricing |
| :--- | :---: | :---: | :---: | :---: | :---: |
| **Baseline (Historical)** | 18.7% | 17.65 | 29.40 | 184.29 | +0.0% |
| **SSP2-4.5 (2050 Moderate)** | 60.9% | 83.27 | 105.90 | 244.80 | +260.2% |
| **SSP5-8.5 (2050 Severe)** | 95.0% | 188.92 | 208.02 | 244.80 | +607.6% |

---

## Visual Outputs
- `output/01_famara_seasonality.png` ? Monthly distribution of swell regimes (`Surfable_Solid`, `Surfable_Standard`, `Storm_Closeout`, `Flat`).
- `output/02_famara_annual_volatility.png` ? Interannual volatility of workable swell days (?1 SD band).
- `output/03_climate_revenue_shift.png` ? Monte Carlo revenue density shift under SSP2-4.5 and SSP5-8.5.
- `output/04_parametric_ep_curve.png` ? Exceedance Probability (EP) curves for the parametric swell-drought structure.

---

## Repository & Pipeline Architecture
- `scripts/01_explore_waves.R` ? NetCDF ingestion, circular directional averaging, daytime aggregation.
- `scripts/02_surfable_index.R` ? Physical regime classification and Surfable Day Index.
- `scripts/03_visualize_waves.R` ? Exploratory oceanographic visualizations (`ggplot2`).
- `scripts/04_economic_exposure.R` ? Local surf ecosystem exposure and regime capture rates.
- `scripts/05_climate_stress_test.R` ? Monthly block-bootstrap Monte Carlo and 2050 AAL estimation.
- `scripts/06_parametric_product.R` ? Basis-risk regression calibration, parametric pricing, and EP curves.
- `scripts/07_export_portfolio.R` ? Power BI data mart export and automated Markdown reporting.
