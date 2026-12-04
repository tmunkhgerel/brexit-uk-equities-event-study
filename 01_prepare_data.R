# ==============================================================================
# 01_prepare_data.R
# Builds data/master_panel.rds (daily prices, returns, Fama-French factors).
# Market benchmark: Kenneth French Developed Europe daily 3-factor series.
#
# OPTIONAL: the repository already contains data/master_panel.rds, the exact panel
# used for every result in the paper. Re-running this script downloads prices from
# Yahoo Finance, which can revise adjusted prices, so results may differ slightly.
# Requires: data/raw/Europe_3_Factors_Daily.csv and an internet connection.
# ==============================================================================

library(tidyverse)
library(tidyquant)
library(lubridate)

dir.create("data", showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

# 1. 30 LSE constituents: 15 multinational leaders + 15 UK-oriented firms
#    (index_group is a sample label, not 2016 index membership: several UK-oriented
#    firms, e.g. Barclays, Lloyds, Tesco and BT, were FTSE 100 constituents in 2016.)
firm_meta <- tribble(
  ~symbol,   ~company_name,              ~index_group, ~sector,
  # --- Multinational leaders (15) ---
  "AZN.L",   "AstraZeneca",              "Multinational", "Healthcare",
  "SHEL.L",  "Shell",                    "Multinational", "Energy",
  "BP.L",    "BP",                       "Multinational", "Energy",
  "RIO.L",   "Rio Tinto",                "Multinational", "Basic Materials",
  "ULVR.L",  "Unilever",                 "Multinational", "Consumer Staples",
  "DGE.L",   "Diageo",                   "Multinational", "Consumer Staples",
  "GSK.L",   "GSK",                      "Multinational", "Healthcare",
  "BATS.L",  "British American Tobacco", "Multinational", "Consumer Staples",
  "REL.L",   "RELX",                     "Multinational", "Industrials",
  "CPG.L",   "Compass Group",            "Multinational", "Consumer Disc.",
  "EXPN.L",  "Experian",                 "Multinational", "Industrials",
  "BA.L",    "BAE Systems",              "Multinational", "Industrials",
  "PRU.L",   "Prudential",               "Multinational", "Financials",
  "BNZL.L",  "Bunzl",                    "Multinational", "Industrials",
  "HLMA.L",  "Halma",                    "Multinational", "Technology",

  # --- UK-oriented firms (15) ---
  "TW.L",    "Taylor Wimpey",            "UK-oriented", "Homebuilders",
  "BKG.L",   "Berkeley Group",           "UK-oriented", "Homebuilders",
  "BWY.L",   "Bellway",                  "UK-oriented", "Homebuilders",
  "PSN.L",   "Persimmon",                "UK-oriented", "Homebuilders",
  "BARC.L",  "Barclays",                 "UK-oriented", "Financials",
  "LLOY.L",  "Lloyds Banking Group",     "UK-oriented", "Financials",
  "NWG.L",   "NatWest Group",            "UK-oriented", "Financials",
  "TSCO.L",  "Tesco",                    "UK-oriented", "Consumer Staples",
  "SBRY.L",  "Sainsbury's",              "UK-oriented", "Consumer Staples",
  "MKS.L",   "Marks & Spencer",          "UK-oriented", "Consumer Disc.",
  "BT-A.L",  "BT Group",                 "UK-oriented", "Telecom",
  "TPK.L",   "Travis Perkins",           "UK-oriented", "Industrials",
  "JDW.L",   "J D Wetherspoon",          "UK-oriented", "Consumer Disc.",
  "MAB.L",   "Mitchells & Butlers",      "UK-oriented", "Consumer Disc.",
  "GRG.L",   "Greggs",                   "UK-oriented", "Consumer Staples"
)

index_tickers <- c("^FTSE", "^FTMC", "GBPUSD=X")
all_tickers   <- c(index_tickers, firm_meta$symbol)

# 2. Download Daily Adjusted Prices (2015-01-01 to 2021-03-31)
prices_raw <- tq_get(
  all_tickers,
  get  = "stock.prices",
  from = "2015-01-01",
  to   = "2021-03-31"
)

missing_tickers <- setdiff(all_tickers, unique(prices_raw$symbol))
if (length(missing_tickers) > 0) {
  warning("Missing tickers: ", paste(missing_tickers, collapse = ", "))
} else {
  message("Success: All ", length(all_tickers), " series downloaded cleanly!")
}

# 3. Compute Daily Simple & Log Returns
returns_df <- prices_raw %>%
  arrange(symbol, date) %>%
  group_by(symbol) %>%
  mutate(
    ret     = adjusted / lag(adjusted) - 1,
    log_ret = log(adjusted / lag(adjusted))
  ) %>%
  ungroup() %>%
  filter(!is.na(ret))

gbp_df <- returns_df %>%
  filter(symbol == "GBPUSD=X") %>%
  select(date, gbp_usd = adjusted, d_ln_gbp = log_ret)

# 4. Locate and Parse Kenneth French Developed Europe Daily 3-Factor Series
ff_path <- c("Europe_3_Factors_Daily.csv", "data/raw/Europe_3_Factors_Daily.csv")
ff_path <- ff_path[file.exists(ff_path)][1]
if (is.na(ff_path)) stop("Place 'Europe_3_Factors_Daily.csv' in your project folder first!")

ff_raw_lines  <- readLines(ff_path, warn = FALSE)
ff_data_lines <- ff_raw_lines[grepl("^\\s*[0-9]{8}\\s*,", ff_raw_lines)]

ff_df <- read_csv(
  I(paste(c("date,Mkt_RF,SMB,HML,RF", ff_data_lines), collapse = "\n")),
  show_col_types = FALSE
) %>%
  mutate(
    date   = ymd(as.character(date)),
    Mkt_RF = as.numeric(Mkt_RF) / 100,
    SMB    = as.numeric(SMB) / 100,
    HML    = as.numeric(HML) / 100,
    RF     = replace_na(as.numeric(RF) / 100, 0)
  ) %>%
  filter(!is.na(date), date >= as.Date("2015-01-01"), date <= as.Date("2021-03-31"))

# 5. Merge Master Panel (and join verified fundamentals if present)
master_panel <- returns_df %>%
  filter(symbol != "GBPUSD=X") %>%
  inner_join(ff_df, by = "date") %>%
  left_join(gbp_df, by = "date") %>%
  left_join(firm_meta, by = "symbol") %>%
  mutate(
    ex_ret = ret - RF,
    asset_type = case_when(
      symbol == "^FTSE" ~ "Index: FTSE 100",
      symbol == "^FTMC" ~ "Index: FTSE 250",
      TRUE              ~ "Constituent Equity"
    )
  )

saveRDS(master_panel, "data/master_panel.rds")
message("Saved data/master_panel.rds cleanly.")