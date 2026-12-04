# ==============================================================================
# 05_referee_robustness_and_boe.R
# Robustness and diagnostics reported in the paper:
#   1. Table 1 event-study t-statistics (MacKinlay 1997) and index-spread t-statistics
#      (first three milestones; the TCA rows come from 06_tca_shared_sessions.R)
#   2. Bank of England 16:00 GBP/USD spot fix (series XUDLUSS)
#   3. Table 2 Columns 4-5 (sector fixed effects; excluding financials and builders)
#   4. Table 2 Column 6 (multi-event FX interaction panel) and event-by-event slopes
#   5. Net-of-translation tests (H0: pure translation = 11.04 pp)
# Requires: data/master_panel.rds, data/ar_all_events.rds (run 02 first),
#           data/firm_characteristics_2016.csv.
# Bank of England data: downloaded once from the BoE database and cached in
# data/raw/boe_xudluss.csv (so later runs do not need the network).
# ==============================================================================

library(tidyverse)
library(fixest)
library(modelsummary)

panel  <- readRDS("data/master_panel.rds")
ar_all <- readRDS("data/ar_all_events.rds")
lseg   <- read_csv("data/firm_characteristics_2016.csv", show_col_types = FALSE)

milestones <- tibble(
  event_id   = c("E1", "E2", "E3", "E4"),
  event_name = c("2016 Referendum", "Article 50 Trigger", "Meaningful Vote Rejection", "TCA Ratification"),
  event_date = as.Date(c("2016-06-24", "2017-03-29", "2019-01-15", "2020-12-24"))
)

cal_df <- panel %>%
  filter(symbol == "^FTSE") %>%
  distinct(date) %>%
  arrange(date) %>%
  mutate(idx = row_number())

# ------------------------------------------------------------------------------
# 1. Table 1 CARs and MacKinlay (1997) t-statistics (Indices + AstraZeneca)
#    (E4 rows here use the ^FTSE calendar and are SUPERSEDED by 06_tca_shared_sessions.R)
# ------------------------------------------------------------------------------
t1_full <- tidyr::crossing(symbol = c("^FTSE", "^FTMC", "AZN.L"), milestones) %>%
  rowwise() %>%
  mutate(stats = list({
    sym <- symbol
    t0  <- cal_df %>% filter(date >= event_date) %>% slice(1) %>% pull(idx)
    df  <- panel %>% filter(symbol == sym) %>% inner_join(cal_df, by = "date") %>% mutate(rel = idx - t0)
    est <- filter(df, rel >= -250, rel <= -11)
    fit <- lm(ex_ret ~ Mkt_RF + SMB + HML, data = est)
    sig <- summary(fit)$sigma
    evt <- filter(df, rel >= -2, rel <= 2) %>% mutate(ar = ex_ret - predict(fit, newdata = pick(everything())))
    c3  <- sum(evt$ar[evt$rel >= -1 & evt$rel <= 1]) * 100
    t3  <- (c3 / 100) / (sqrt(3) * sig)
    c5  <- sum(evt$ar) * 100
    t5  <- (c5 / 100) / (sqrt(5) * sig)
    tibble(car_3d = c3, t_3d = t3, car_5d = c5, t_5d = t5)
  })) %>%
  unnest(stats) %>%
  ungroup()

spread_stats <- milestones %>%
  rowwise() %>%
  mutate(stats = list({
    t0  <- cal_df %>% filter(date >= event_date) %>% slice(1) %>% pull(idx)
    df  <- panel %>%
      filter(symbol %in% c("^FTSE", "^FTMC")) %>%
      select(symbol, date, ex_ret, Mkt_RF, SMB, HML) %>%
      pivot_wider(names_from = symbol, values_from = ex_ret) %>%
      mutate(spread_ret = `^FTSE` - `^FTMC`) %>%
      inner_join(cal_df, by = "date") %>%
      mutate(rel = idx - t0)
    est <- filter(df, rel >= -250, rel <= -11)
    fit <- lm(spread_ret ~ Mkt_RF + SMB + HML, data = est)
    sig <- summary(fit)$sigma
    evt <- filter(df, rel >= -2, rel <= 2) %>% mutate(ar = spread_ret - predict(fit, newdata = pick(everything())))
    c3  <- sum(evt$ar[evt$rel >= -1 & evt$rel <= 1]) * 100
    t3  <- (c3 / 100) / (sqrt(3) * sig)
    c5  <- sum(evt$ar) * 100
    t5  <- (c5 / 100) / (sqrt(5) * sig)
    tibble(spread_3d = c3, t_3d = t3, spread_5d = c5, t_5d = t5)
  })) %>%
  unnest(stats) %>%
  ungroup()

print(t1_full, n = Inf)
print(spread_stats)

# ------------------------------------------------------------------------------
# 2. Official Bank of England 16:00 London Fix GBP/USD Spot Rate (XUDLUSS)
# ------------------------------------------------------------------------------
boe_url <- "https://www.bankofengland.co.uk/boeapps/database/_iadb-fromshowcolumns.asp?csv.x=yes&Datefrom=01/Jun/2016&Dateto=15/Jan/2021&SeriesCodes=XUDLUSS&CSVF=TN&UsingCodes=Y&VPD=Y&VFD=N"
boe_path <- "data/raw/boe_xudluss.csv"
if (!file.exists(boe_path)) {
  dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
  download.file(boe_url, boe_path, mode = "wb")
}
boe_fx <- read_csv(boe_path, show_col_types = FALSE)
names(boe_fx) <- c("date_str", "gbp_usd_boe")
boe_fx <- boe_fx %>%
  mutate(date = as.Date(date_str, format = "%d %b %Y"), gbp_usd_boe = as.numeric(gbp_usd_boe)) %>%
  filter(!is.na(date), !is.na(gbp_usd_boe)) %>%
  arrange(date)

fx_events <- milestones %>%
  rowwise() %>%
  mutate(
    gbp_deprec_boe = {
      sub  <- boe_fx %>% filter(date <= event_date + 5) %>% tail(10)
      idx0 <- which(sub$date >= event_date)[1]
      -100 * log(sub$gbp_usd_boe[idx0 + 1] / sub$gbp_usd_boe[idx0 - 2])
    }
  ) %>%
  ungroup()

print(fx_events)

# ------------------------------------------------------------------------------
# 3. Table 2 Columns 4-6: Sector FE, Non-Financials/Builders, & BoE FX Panel
# ------------------------------------------------------------------------------
firm_cars <- ar_all %>%
  filter(asset_type == "Constituent Equity", rel_day >= -1, rel_day <= 1) %>%
  group_by(event_id, event_name, symbol, company_name, index_group, sector) %>%
  summarise(car_3d = sum(ar, na.rm = TRUE) * 100, .groups = "drop") %>%
  left_join(lseg, by = "symbol") %>%
  left_join(fx_events %>% select(event_id, gbp_deprec_boe), by = "event_id")

cs_2016 <- firm_cars %>% filter(event_id == "E1")

m_sec_fe <- feols(car_3d ~ foreign_rev_ifrs8 + log_mcap + leverage + ocf_mgn | sector, data = cs_2016, vcov = "HC1")
m_no_fin_hb <- feols(
  car_3d ~ foreign_rev_ifrs8 + log_mcap + leverage + ocf_mgn,
  data = cs_2016 %>% filter(!symbol %in% c("BARC.L", "LLOY.L", "NWG.L", "PRU.L", "TW.L", "BKG.L", "BWY.L", "PSN.L")),
  vcov = "HC1"
)
m5_boe <- feols(
  car_3d ~ foreign_rev_ifrs8 + foreign_rev_ifrs8:gbp_deprec_boe + leverage + ocf_mgn | event_id,
  data = firm_cars,
  cluster = ~symbol
)

modelsummary(
  list(
    "Col (4) Sector FE"          = m_sec_fe,
    "Col (5) Excl. Financials & Builders" = m_no_fin_hb,
    "Col (6) BoE FX Panel"       = m5_boe
  ),
  stars  = TRUE,
  output = "markdown"
)

# ------------------------------------------------------------------------------
# 4. Event-by-Event Cross-Sectional Slopes Against BoE FX Moves
# ------------------------------------------------------------------------------
for (ev in milestones$event_id) {
  sub <- firm_cars %>% filter(event_id == ev)
  fit <- feols(car_3d ~ foreign_rev_ifrs8, data = sub, vcov = "HC1")
  ct  <- coeftable(fit)["foreign_rev_ifrs8", ]
  cat(sprintf("%s (%s): BoE FX_3d = %.2f%% | Slope = %.3f (SE = %.3f, t = %.2f, p = %.4f)\n",
              ev, unique(sub$event_name), unique(sub$gbp_deprec_boe), ct[1], ct[2], ct[3], ct[4]))
}

# NOTE: the pre-COVID (2019 estimation window) robustness check for the December 2020
# TCA milestone is in 06_tca_shared_sessions.R, which uses sessions common to all series.

# ------------------------------------------------------------------------------
# 5. Net-of-Translation Hypothesis Tests (H0: pure translation = 11.04 pp)
# ------------------------------------------------------------------------------
gbp_shock_e1 <- fx_events %>% filter(event_id == "E1") %>% pull(gbp_deprec_boe)

cs_2016_net <- cs_2016 %>%
  mutate(car_net_translation = car_3d - gbp_shock_e1 * foreign_rev_ifrs8)

cat("\n--- Net-of-Translation Slope: Full IFRS 8 Sample (N = 29) ---\n")
print(coeftable(feols(car_net_translation ~ foreign_rev_ifrs8, data = cs_2016_net, vcov = "HC1")))

cat("\n--- Net-of-Translation Slope: Within-Sector FE (N = 24) ---\n")
print(coeftable(feols(car_net_translation ~ foreign_rev_ifrs8 + log_mcap + leverage + ocf_mgn | sector,
                      data = cs_2016_net, vcov = "HC1")))

# ------------------------------------------------------------------------------
# 6. Sample Reconciliation Check for Column (5) Excl. Financials & Builders (N = 19)
# ------------------------------------------------------------------------------
no_fin_hb <- cs_2016 %>%
  filter(!symbol %in% c("BARC.L", "LLOY.L", "NWG.L", "PRU.L", "TW.L", "BKG.L", "BWY.L", "PSN.L"))

cat("\nN without financials/builders (all IFRS8):", sum(!is.na(no_fin_hb$foreign_rev_ifrs8)),
    "| With complete controls (Table 2 Col 5):",
    nrow(na.omit(no_fin_hb[, c("car_3d", "foreign_rev_ifrs8", "log_mcap", "leverage", "ocf_mgn")])), "\n")
