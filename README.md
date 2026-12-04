# Foreign Revenue Exposure and Brexit Re-Pricing: An Event Study of UK Equities

Replication code and data for the paper *Foreign Revenue Exposure and Brexit Re-Pricing: An Event Study of UK Equities* (Temuulen Munkhgerel, NYU Abu Dhabi).

The paper estimates Fama-French three-factor abnormal returns for the FTSE 100, the FTSE 250, AstraZeneca and 30 LSE-listed firms around four Brexit milestones (the June 2016 referendum, the Article 50 notification, the January 2019 Meaningful Vote and the December 2020 TCA), and relates 2016 abnormal returns to foreign revenue exposure.

## How to run

Open the project folder in R or Positron (working directory = project root) and run the scripts in order:

| Step | Script | What it does | Paper item |
|---|---|---|---|
| 1 (optional) | `01_prepare_data.R` | Rebuilds `data/master_panel.rds` from Yahoo Finance prices and the French factors | Data section |
| 2 | `02_event_study_and_models.R` | Abnormal returns for all milestones (`data/ar_all_events.rds`), Table 1 CARs, Table 2 Columns 1-3 | Tables 1-2 |
| 3 | `03_figures_and_tables.R` | Figures 1 and 2 | Figures 1-2 |
| 4 | `04_robustness_usd.R` | USD-denominated robustness | USD robustness section |
| 5 | `05_referee_robustness_and_boe.R` | t-statistics, spread t-statistics, BoE FX, Table 2 Columns 4-6, net-of-translation tests | Table 1 t-statistics, Table 2 Columns 4-6 |
| 6 | `06_tca_shared_sessions.R` | TCA rows of Table 1 using sessions common to all series | Table 1 (TCA rows) |

Running the code is optional: the paper's results are reproduced by steps 2-6. Step 1 is optional because the exact panel behind the paper is included. Re-running it downloads prices from Yahoo Finance, which can revise adjusted prices, so results may differ slightly.

Packages: `tidyverse`, `tidyquant` (step 1 only), `readxl`, `fixest`, `modelsummary`, `lmtest`, `sandwich`.

## Data

| File | Description |
|---|---|
| `data/master_panel.rds` | Daily prices, returns and factors for 30 firms and two indices, 2015-01-01 to 2021-03-31 |
| `data/raw/Europe_3_Factors_Daily.csv` | Kenneth French Developed Europe daily three-factor series (release 202609; values for 2015-2021 match the panel exactly) |
| `data/firm_characteristics_2016.csv` | Firm characteristics used in the regressions: foreign revenue share, log market capitalisation, leverage, operating cash flow margin |
| `data/raw/boe_xudluss.csv` | Bank of England 16:00 GBP/USD spot rate (XUDLUSS); downloaded by step 5 on first run and cached |

The firm characteristics were constructed from LSEG Workspace (Worldscope) fiscal-year-0 data as of 1 June 2016. The raw LSEG export is proprietary and is **not included**: readers who want to rebuild the characteristics from scratch need their own LSEG access and should save the export as `data/raw/lseg_raw.xlsx` (column order is documented in `02_event_study_and_models.R`). Without it, the scripts run from the derived `data/firm_characteristics_2016.csv`, which contains only the constructed variables used in the regressions. AstraZeneca's foreign revenue share is set to its audited 2016 Form 20-F value (0.9196).

## Notes

- The FTSE 100 index series has no valid returns on 22-23 December 2020, so the TCA milestone uses sessions common to all series. Step 6 produces the TCA rows; the TCA output printed by steps 2 and 5 is superseded.
- Table 2 is assembled from steps 2 (Columns 1-3) and 5 (Columns 4-6). Column 6 uses the Bank of England fix, not the Yahoo GBP/USD series.
- `index_group` in the panel is a sample label (multinational vs UK-oriented firms), not 2016 index membership.
- The firm-level results in Table 2 rest on a deliberately curated, bimodal sample of 30 firms; see the paper's limitations section.
