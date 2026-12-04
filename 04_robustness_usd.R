# ==============================================================================
# 04_robustness_usd.R
# USD-denominated robustness: R_USD = (1 + R_GBP) * (S_t / S_{t-1}) - 1, where S is the
# Yahoo Finance GBP/USD series stored in data/master_panel.rds. Re-estimates Table 1
# (Referendum) and Table 2 Columns 1-3, plus the multi-event interaction.
# Requires: data/master_panel.rds, data/firm_characteristics_2016.csv
# Output  : printed to the console (USD section of the paper).
# ==============================================================================
library(dplyr)
library(tidyr)
library(readr)
library(fixest)
library(lmtest)
library(sandwich)

# 1. Load merged daily panel and LSEG fundamentals
panel <- readRDS("data/master_panel.rds")
lseg  <- read_csv("data/firm_characteristics_2016.csv", show_col_types = FALSE)

# 2. Convert GBP equity returns into USD: R_USD = (1 + R_GBP) * (S_t / S_{t-1}) - 1
panel_usd <- panel %>%
  arrange(symbol, date) %>%
  group_by(symbol) %>%
  tidyr::fill(gbp_usd, .direction = "downup") %>%
  mutate(
    fx_ratio   = gbp_usd / lag(gbp_usd),
    ret_usd    = (1 + ret) * fx_ratio - 1,
    ex_ret_usd = ret_usd - RF
  ) %>%
  ungroup() %>%
  filter(!is.na(ex_ret_usd))

# 3. Compute USD-denominated 3-day CAR[-1, +1] across all 4 Brexit milestones
milestones <- tibble(
  milestone  = c("2016 Referendum", "Article 50", "Meaningful Vote", "TCA Conclusion"),
  event_date = as.Date(c("2016-06-24", "2017-03-29", "2019-01-15", "2020-12-24"))
)

calc_car_usd <- function(df_sym, evt_date) {
  df_sym <- df_sym %>% arrange(date)
  idx0 <- which(df_sym$date == evt_date)
  if (length(idx0) == 0 || idx0 <= 15) return(NA_real_)
  start_idx <- max(1, idx0 - 250)
  end_idx   <- idx0 - 11
  est_win   <- df_sym[start_idx:end_idx, ]
  evt_win   <- df_sym[(idx0 - 1):(idx0 + 1), ]
  fit <- lm(ex_ret_usd ~ Mkt_RF + SMB + HML, data = est_win)
  ar  <- evt_win$ex_ret_usd - predict(fit, newdata = evt_win)
  sum(ar) * 100
}

car_usd_all <- tidyr::crossing(
  symbol = unique(panel_usd$symbol),
  milestones
) %>%
  rowwise() %>%
  mutate(
    car_usd = {
      sym <- symbol
      calc_car_usd(filter(panel_usd, symbol == sym), event_date)
    }
  ) %>%
  ungroup()

# 4. Print USD Table 1 equivalents (FTSE 100, FTSE 250, Spread, AstraZeneca)
tab1_usd <- car_usd_all %>%
  filter(symbol %in% c("^FTSE", "^FTMC", "AZN.L")) %>%
  select(milestone, event_date, symbol, car_usd) %>%
  pivot_wider(names_from = symbol, values_from = car_usd) %>%
  mutate(Spread = `^FTSE` - `^FTMC`)

print(tab1_usd)

# 5. Re-estimate Table 2 (Columns 1-3: 2016 Referendum cross-section in USD)
sector_map <- panel %>% distinct(symbol, sector)

reg_2016_usd <- lseg %>%
  inner_join(filter(car_usd_all, milestone == "2016 Referendum"), by = "symbol") %>%
  left_join(sector_map, by = "symbol")

m1_usd <- lm(car_usd ~ foreign_rev_share, data = reg_2016_usd)
m2_usd <- lm(car_usd ~ foreign_rev_ifrs8, data = reg_2016_usd)
m3_usd <- feols(car_usd ~ foreign_rev_ifrs8 + log_mcap + leverage + ocf_mgn,
                cluster = ~sector, data = reg_2016_usd)

cat("\n--- USD Column (1): LSEG Direct ---\n")
print(coeftest(m1_usd, vcov = vcovHC(m1_usd, type = "HC1")))
cat("R2:", summary(m1_usd)$r.squared, "N:", nobs(m1_usd), "\n")

cat("\n--- USD Column (2): IFRS 8 Full ---\n")
print(coeftest(m2_usd, vcov = vcovHC(m2_usd, type = "HC1")))
cat("R2:", summary(m2_usd)$r.squared, "N:", nobs(m2_usd), "\n")

cat("\n--- USD Column (3): Controls ---\n")
print(summary(m3_usd))

# 6. Re-estimate Column (4): Multi-event FX Panel in USD
fx_window <- panel %>%
  distinct(date, gbp_usd) %>%
  arrange(date)

calc_gbp_deprec <- function(evt_date) {
  idx0 <- which(fx_window$date == evt_date)
  s_pre  <- fx_window$gbp_usd[idx0 - 2]
  s_post <- fx_window$gbp_usd[idx0 + 1]
  -100 * log(s_post / s_pre)
}

fx_events <- milestones %>%
  rowwise() %>%
  mutate(gbp_deprec = calc_gbp_deprec(event_date)) %>%
  ungroup()

panel_reg_usd <- lseg %>%
  inner_join(car_usd_all, by = "symbol") %>%
  inner_join(fx_events, by = c("milestone", "event_date"))

m4_usd <- feols(
  car_usd ~ foreign_rev_ifrs8 + I(foreign_rev_ifrs8 * gbp_deprec) + leverage + ocf_mgn | milestone,
  cluster = ~symbol,
  data = panel_reg_usd
)

cat("\n--- USD Column (4): FX Panel ---\n")
print(summary(m4_usd))