# ==============================================================================
# 03_figures_and_tables.R
# Exports Figure 1 (FTSE 100 vs FTSE 250) and Figure 2 (AstraZeneca spotlight).
# Requires: data/ar_all_events.rds (run 02_event_study_and_models.R first).
# Outputs : output/figures/fig1_index_trajectory.png, fig2_astrazeneca_spotlight.png
# ==============================================================================

library(tidyverse)
library(ggplot2)
library(scales)
library(readr)

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

ar_all_events <- readRDS("data/ar_all_events.rds")

# 1. Theme & Palette (Compact labels so legend never clips)
pal_series <- c(
  "AstraZeneca (AZN.L, 92.0% Foreign)" = "#0F766E",
  "FTSE 100 (Large-Cap Index)"         = "#1B365D",
  "FTSE 250 (Mid-Cap Index)"           = "#B84A39"
)

theme_paper <- function(base_size = 11.5, base_family = "serif") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      plot.title       = element_text(face = "bold", size = rel(1.15), colour = "#111827", margin = margin(b = 4)),
      plot.subtitle    = element_text(size = rel(0.90), colour = "#4B5563", margin = margin(b = 10)),
      axis.title       = element_text(face = "bold", size = rel(0.95), colour = "#1F2937"),
      axis.text        = element_text(size = rel(0.88), colour = "#374151"),
      panel.grid.major = element_line(colour = "#E5E7EB", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      panel.border     = element_rect(colour = "#D1D5DB", fill = NA, linewidth = 0.5),
      legend.position  = "top",
      legend.title     = element_blank(),
      legend.text      = element_text(size = rel(0.85), colour = "#1F2937"),
      legend.margin    = margin(b = 4),
      plot.background  = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA),
      plot.margin      = margin(10, 18, 8, 10)
    )
}

# 2. Figure 1: Index Bifurcation (FTSE 100 vs. FTSE 250, [-5, +5] around June 24, 2016)
fig1_df <- ar_all_events %>%
  filter(event_id == "E1", symbol %in% c("^FTSE", "^FTMC"), rel_day >= -5, rel_day <= 5) %>%
  arrange(symbol, rel_day) %>%
  group_by(symbol) %>%
  mutate(
    car_pct = cumsum(ar) * 100,
    label = if_else(
      symbol == "^FTSE",
      "FTSE 100 (Large-Cap Index)",
      "FTSE 250 (Mid-Cap Index)"
    )
  ) %>%
  ungroup()

p_fig1 <- ggplot(fig1_df, aes(x = rel_day, y = car_pct, colour = label, linetype = label)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#6B7280", linewidth = 0.6) +
  geom_vline(xintercept = 0, linetype = "dotted", colour = "#374151", linewidth = 0.7) +
  geom_line(linewidth = 1.15) +
  geom_point(size = 2.4) +
  scale_colour_manual(values = pal_series) +
  scale_linetype_manual(values = c(
    "FTSE 100 (Large-Cap Index)" = "solid",
    "FTSE 250 (Mid-Cap Index)"   = "dashed"
  )) +
  scale_x_continuous(breaks = -5:5) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title    = "Cumulative Abnormal Return Trajectory Around the 2016 EU Referendum",
    subtitle = "Fama-French 3-Factor CARs [-5, +5] around 24 June 2016 (t = 0) against Developed Europe Benchmark",
    x        = "Event Window (Trading Days Relative to 24 June 2016)",
    y        = "Cumulative Abnormal Return (%)"
  ) +
  theme_paper()

ggsave("output/figures/fig1_index_trajectory.png", p_fig1, width = 8.5, height = 4.8, dpi = 300, bg = "white")

# 3. Figure 2: Single-Firm Spotlight — AstraZeneca (AZN.L) vs. UK Indices
fig2_df <- ar_all_events %>%
  filter(event_id == "E1", symbol %in% c("AZN.L", "^FTSE", "^FTMC"), rel_day >= -5, rel_day <= 5) %>%
  arrange(symbol, rel_day) %>%
  group_by(symbol) %>%
  mutate(
    car_pct = cumsum(ar) * 100,
    label = case_when(
      symbol == "AZN.L" ~ "AstraZeneca (AZN.L, 92.0% Foreign)",
      symbol == "^FTSE" ~ "FTSE 100 (Large-Cap Index)",
      symbol == "^FTMC" ~ "FTSE 250 (Mid-Cap Index)"
    )
  ) %>%
  ungroup()

p_fig2 <- ggplot(fig2_df, aes(x = rel_day, y = car_pct, colour = label, linetype = label)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#6B7280", linewidth = 0.6) +
  geom_vline(xintercept = 0, linetype = "dotted", colour = "#374151", linewidth = 0.7) +
  geom_line(linewidth = 1.15) +
  geom_point(size = 2.4) +
  scale_colour_manual(values = pal_series) +
  scale_linetype_manual(values = c(
    "AstraZeneca (AZN.L, 92.0% Foreign)" = "solid",
    "FTSE 100 (Large-Cap Index)"         = "solid",
    "FTSE 250 (Mid-Cap Index)"           = "dashed"
  )) +
  scale_x_continuous(breaks = -5:5) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title    = "Firm-Level Spotlight: AstraZeneca (AZN.L) vs. UK Indices",
    subtitle = "Out-of-sample FF3 CAR trajectory around 24 June 2016 (estimated over [-250, -11])",
    x        = "Event Window (Trading Days Relative to 24 June 2016)",
    y        = "Cumulative Abnormal Return (%)"
  ) +
  theme_paper()

ggsave("output/figures/fig2_astrazeneca_spotlight.png", p_fig2, width = 8.5, height = 4.8, dpi = 300, bg = "white")

# Tables: Table 1 is produced by 02 (first three milestones), 05 (t-statistics) and
# 06 (TCA rows); Table 2 by 02 (Columns 1-3) and 05 (Columns 4-6).
