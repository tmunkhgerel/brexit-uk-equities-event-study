# ==============================================================================
# 06_tca_shared_sessions.R
# TCA (24 Dec 2020) CARs on sessions common to ^FTSE, ^FTMC and AZN.L.
# Reason: the ^FTSE series has no valid returns on 22-23 Dec 2020, so the
# calendar built from ^FTSE (cal_df) made the "[-1,+1]" window {21, 24, 29 Dec}
# for every series, and the old pre-COVID script gave FTSE 2 sessions vs 3 for
# FTMC/AZN. Here every series uses the identical explicit dates.
# ==============================================================================
library(tidyverse)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
panel <- readRDS("data/master_panel.rds")

wide <- panel %>%
  filter(symbol %in% c("^FTSE", "^FTMC", "AZN.L")) %>%
  select(symbol, date, ex_ret, Mkt_RF, SMB, HML) %>%
  pivot_wider(names_from = symbol, values_from = ex_ret) %>%
  mutate(SPREAD = `^FTSE` - `^FTMC`) %>%
  arrange(date)

cal <- panel %>% filter(symbol == "^FTSE") %>% distinct(date) %>% arrange(date) %>% pull(date)
t0  <- which(cal == as.Date("2020-12-24"))
est_standard <- cal[(t0 - 250):(t0 - 11)]
est_precovid <- cal[cal >= as.Date("2019-01-02") & cal <= as.Date("2019-12-30")]

car_t <- function(series, est_dates, evt_dates) {
  d   <- wide %>% filter(!is.na(.data[[series]]))
  fit <- lm(as.formula(paste0("`", series, "` ~ Mkt_RF + SMB + HML")),
            data = filter(d, date %in% est_dates))
  ev  <- filter(d, date %in% evt_dates)
  ar  <- ev[[series]] - predict(fit, newdata = ev)
  L   <- nrow(ev)
  tibble(car = sum(ar) * 100, t = sum(ar) / (sqrt(L) * summary(fit)$sigma), L = L)
}

shared_01 <- as.Date(c("2020-12-24", "2020-12-29"))
shared_02 <- as.Date(c("2020-12-24", "2020-12-29", "2020-12-30"))

res <- expand_grid(series = c("^FTSE", "^FTMC", "SPREAD", "AZN.L"),
                   est = c("standard", "precovid"),
                   win = c("[0,+1]", "[0,+2]")) %>%
  rowwise() %>%
  mutate(out = list(car_t(series,
                          if (est == "standard") est_standard else est_precovid,
                          if (win == "[0,+1]") shared_01 else shared_02))) %>%
  unnest(out)
print(res, n = Inf)
write_csv(res, "output/tables/table1_tca_shared_sessions.csv")
