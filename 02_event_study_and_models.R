# ==============================================================================
# 02_event_study_and_models.R
# Fama-French three-factor event study around four Brexit milestones.
# Inputs : data/master_panel.rds, data/firm_characteristics_2016.csv
#          (optional: data/raw/lseg_raw.xlsx, proprietary, rebuilds the characteristics)
# Outputs: data/ar_all_events.rds, output/tables/table1_milestone_cars.csv,
#          output/tables/table2_columns1_3.tex
# Notes  : Table 1 rows for the first three milestones come from here. The TCA
#          (24 Dec 2020) rows in the paper come from 06_tca_shared_sessions.R, because
#          the ^FTSE series has no valid returns on 22-23 Dec 2020; the TCA output
#          printed below uses the FTSE calendar and is SUPERSEDED.
#          Table 2 Columns 4-6 (sector FE, excl. financials/builders, BoE FX panel)
#          are produced by 05_referee_robustness_and_boe.R.
# ==============================================================================
library(tidyverse)
library(readxl)
library(fixest)
library(modelsummary)

dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

master_panel <- readRDS("data/master_panel.rds") %>%
  mutate(index_group = case_when(            # relabel the saved panel's old labels
    index_group == "FTSE 100" ~ "Multinational",
    index_group == "FTSE 250" ~ "UK-oriented",
    TRUE                      ~ index_group))

lseg_path <- "data/raw/lseg_raw.xlsx"

if (file.exists(lseg_path)) {
  # Rebuild firm characteristics from the raw LSEG Workspace (Worldscope) export.
  # Column order in lseg_raw.xlsx: 1 Identifier | 2 Company Name | 3 Market Cap |
  # 4 Total Assets | 5 Net Cash Flow Op | 6 Debt - Total | 7 Revenue | 8 Intl Sales %
  lseg_raw <- read_excel(lseg_path, sheet = 1)

  lseg_clean <- lseg_raw %>%
    rename(
      ric_lseg         = 1,
      company_lseg     = 2,
      mcap_gbp         = 3,
      total_assets_gbp = 4,
      ocf_gbp          = 5,
      total_debt_gbp   = 6,
      revenue_gbp      = 7,
      intl_sales_dec   = 8
    ) %>%
    mutate(
      symbol = case_when(
        ric_lseg == "BAES.L"   ~ "BA.L",
        ric_lseg == "BT.L"     ~ "BT-A.L",
        ric_lseg == "BKGl.CHI" ~ "BKG.L",
        TRUE                   ~ ric_lseg
      ),
      # AZN.L shows 1.71236 in Worldscope due to negative inter-segment eliminations;
      # set to audited 2016 Form 20-F Note 6 share (0.9196) and bound [0, 1]
      foreign_rev_share = case_when(
        symbol == "AZN.L" ~ 0.9196,
        TRUE              ~ pmin(pmax(intl_sales_dec, 0), 1)
      ),
      # IFRS 8 single-segment UK domestic filers (0% international revenue)
      foreign_rev_ifrs8 = case_when(
        !is.na(foreign_rev_share) ~ foreign_rev_share,
        symbol %in% c("BWY.L", "PSN.L", "LLOY.L", "SBRY.L", "TPK.L", "JDW.L", "GRG.L", "BKG.L") ~ 0.0,
        TRUE ~ NA_real_
      ),
      log_mcap = log(mcap_gbp),
      leverage = replace_na(total_debt_gbp, 0) / total_assets_gbp,
      ocf_mgn  = ocf_gbp / revenue_gbp
    )

  write_csv(select(lseg_clean, symbol, foreign_rev_share, foreign_rev_ifrs8,
                   log_mcap, leverage, ocf_mgn),
            "data/firm_characteristics_2016.csv")
} else {
  # Derived firm characteristics shipped with the repository (no raw LSEG data).
  lseg_clean <- read_csv("data/firm_characteristics_2016.csv", show_col_types = FALSE)
}

# 2. Define the 4 Institutional Brexit Milestones
milestones <- tribble(
  ~event_id, ~event_name,                 ~event_date,
  "E1",      "2016 Referendum",           as.Date("2016-06-24"),
  "E2",      "Article 50 Trigger",        as.Date("2017-03-29"),
  "E3",      "Meaningful Vote Rejection", as.Date("2019-01-15"),
  "E4",      "TCA Ratification",          as.Date("2020-12-24")
)

cal_df <- master_panel %>%
  filter(symbol == "^FTSE") %>%
  distinct(date) %>%
  arrange(date) %>%
  mutate(day_idx = row_number())

# 3. Estimate FF3 Abnormal Returns Strictly Over [-250, -11] Prior to Each Milestone
compute_milestone_ar <- function(ev_id, ev_name, ev_date) {
  t0_row <- cal_df %>% filter(date >= ev_date) %>% slice(1)
  t0_idx <- t0_row$day_idx

  ev_panel <- master_panel %>%
    inner_join(cal_df, by = "date") %>%
    mutate(rel_day = day_idx - t0_idx) %>%
    filter(rel_day >= -250, rel_day <= 10)

  est_models <- ev_panel %>%
    filter(rel_day >= -250, rel_day <= -11) %>%
    group_by(symbol) %>%
    nest() %>%
    mutate(fit = map(data, ~ lm(ex_ret ~ Mkt_RF + SMB + HML, data = .x))) %>%
    select(symbol, fit)

  ev_panel %>%
    filter(rel_day >= -10, rel_day <= 10) %>%
    left_join(est_models, by = "symbol") %>%
    group_by(symbol) %>%
    mutate(
      exp_ex_ret = predict(fit[[1]], newdata = pick(everything())),
      ar         = ex_ret - exp_ex_ret,
      event_id   = ev_id,
      event_name = ev_name,
      event_date = t0_row$date
    ) %>%
    ungroup() %>%
    select(-fit)
}

ar_all_events <- pmap_dfr(
  list(milestones$event_id, milestones$event_name, milestones$event_date),
  compute_milestone_ar
)

saveRDS(ar_all_events, "data/ar_all_events.rds")

# 4. Table 1: Macro Indices & AstraZeneca (AZN.L) CARs Across All 4 Milestones
table1_cars <- ar_all_events %>%
  filter(symbol %in% c("^FTSE", "^FTMC", "AZN.L")) %>%
  group_by(event_id, event_name, event_date, symbol) %>%
  summarise(
    car_m1_p1 = sum(ar[rel_day >= -1 & rel_day <= 1], na.rm = TRUE) * 100,
    car_m2_p2 = sum(ar[rel_day >= -2 & rel_day <= 2], na.rm = TRUE) * 100,
    .groups   = "drop"
  ) %>%
  pivot_wider(
    names_from  = symbol,
    values_from = c(car_m1_p1, car_m2_p2)
  )

print(table1_cars, width = Inf)
write_csv(table1_cars, "output/tables/table1_milestone_cars.csv")

# 5. Table 2: Cross-Sectional & FX-Interaction Regressions
firm_event_cars <- ar_all_events %>%
  filter(asset_type == "Constituent Equity", rel_day >= -1, rel_day <= 1) %>%
  group_by(event_id, event_name, symbol, company_name, index_group, sector) %>%
  summarise(
    car_3d     = sum(ar, na.rm = TRUE) * 100,
    gbp_shock  = sum(d_ln_gbp, na.rm = TRUE) * 100,
    gbp_deprec = -gbp_shock,
    .groups    = "drop"
  ) %>%
  left_join(lseg_clean, by = "symbol")

cs_2016 <- firm_event_cars %>% filter(event_id == "E1")

# Col (1): Raw LSEG geographic segment disclosures (N = 21)
m1 <- feols(car_3d ~ foreign_rev_share, data = cs_2016, vcov = "HC1")
# Col (2): IFRS 8 full-sample coding (N = 29)
m2 <- feols(car_3d ~ foreign_rev_ifrs8, data = cs_2016, vcov = "HC1")
# Col (3): Full controls with sector-clustered SEs
m3 <- feols(car_3d ~ foreign_rev_ifrs8 + log_mcap + leverage + ocf_mgn, data = cs_2016, cluster = ~sector)
modelsummary(
  list(
    "(1) LSEG Direct"   = m1,
    "(2) IFRS 8 Full"   = m2,
    "(3) Controls Clus" = m3
  ),
  stars = TRUE
)

modelsummary(
  list(
    "(1) LSEG Direct"   = m1,
    "(2) IFRS 8 Full"   = m2,
    "(3) Controls Clus" = m3
  ),
  stars  = TRUE,
  output = "output/tables/table2_columns1_3.tex"
)