## Challenge: #SWDchallenge 2026
## Topic:     DEC 2026 | borrow a chart from another industry (ternary plot, from geology)
## Author:    Steven Ponce
## Date:      2026-12-01

## NOTE: This script uses custom helper functions for theming and formatting.
##       See "HELPER FUNCTIONS DOCUMENTATION" section at the end for details.
## Checks behind the copy and the figure (closure, counts, classification, copy, title fit, export):
##            2026/12_Dec/decisions/swd_2026_12_decision_record.R ("HERO GUARDS" last).
## Decision tables (screening, scorecard, cheap render): decisions/swd_2026_12_evaluation.md

## Data source:
##   WHO Global Health Expenditure Database (GHED), via TidyTuesday 2026 week 16 (2026-04-21),
##   curated by ONE Data. health_spending.csv: current health expenditure (CHE) by financing
##   source -- domestic general government, domestic private, external -- in constant 2023 US$.
##   https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-04-21
##
## Analysis frame:
##   Countries with all three sources in both 2000 and 2023 (n = 148).
##   Shares are computed from the US$ amounts (the three parts sum to CHE exactly);
##   WHO's published % fields are rounded and are not used.
##   Each country is placed in the panel of the source whose share grew most, 2000 -> 2023.
##   Arrows with a largest gain of >= 5 percentage points are emphasised; 5 pts is a design
##   threshold for emphasis, not a significance test. Shares are not spending amounts.


## 1. LOAD PACKAGES & SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse, ggtext, showtext, scales,    
  glue, ggview, here       
)

# Source utility functions
source(here::here("R/utils/fonts.R"))
source(here::here("R/utils/social_icons.R"))
source(here::here("R/themes/base_theme.R"))

### |- figure settings ----
fig_w    <- 13
fig_h    <- 6
fig_dpi  <- 320
out_file <- "2026/12_Dec/img/12_Dec.png"

### |- fonts (before titles) ----
setup_fonts()
fonts <- get_font_families()
title_family <- fonts$title_1
title_size   <- 30


## 2. READ IN THE DATA ----
## Every field as character, no NA tokens (a literal "NA" can be a real code).
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-04-21/"
health_raw <- read_csv(paste0(tt_url, "health_spending.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
)


## 3. EXAMINE THE DATA ----
glimpse(health_raw)
health_raw |> count(indicator_code)


## 4. TIDY ----

### |- shares from constant-2023 US$, 2000 and 2023 ----
shares <- health_raw |>
  filter(
    indicator_code %in% c("gghed_usd2023", "pvtd_usd2023", "ext_usd2023"),
    year %in% c("2000", "2023"), value != "NA"
  ) |>
  mutate(value = as.numeric(value)) |>
  select(iso3_code, country_name, year, indicator_code, value) |>
  pivot_wider(names_from = indicator_code, values_from = value) |>
  drop_na() |>
  mutate(
    total = gghed_usd2023 + pvtd_usd2023 + ext_usd2023,
    gov = gghed_usd2023 / total, pvt = pvtd_usd2023 / total, ext = ext_usd2023 / total
  ) |>
  filter(total > 0) |>
  select(iso3_code, country_name, year, gov, pvt, ext)

### |- one row per country: 2000 -> 2023 ----
moves <- shares |>
  pivot_wider(names_from = year, values_from = c(gov, pvt, ext)) |>
  drop_na() |>
  mutate(
    d_gov = gov_2023 - gov_2000, d_pvt = pvt_2023 - pvt_2000, d_ext = ext_2023 - ext_2000,
    gain_max = pmax(d_gov, d_pvt, d_ext),
    grew = case_when(
      d_gov == gain_max ~ "gov",
      d_ext == gain_max ~ "ext",
      TRUE              ~ "pvt"
    ),
    clear = gain_max >= 0.05,
    # ternary -> plane: government (0, 0), private (1, 0), foreign (0.5, sqrt(3)/2)
    x0 = pvt_2000 + ext_2000 / 2, y0 = ext_2000 * sqrt(3) / 2,
    x1 = pvt_2023 + ext_2023 / 2, y1 = ext_2023 * sqrt(3) / 2
  )

### |- numbers for the copy (all from the data) ----
n_countries <- nrow(moves)
n_grew      <- count(moves, grew) |> deframe()
n_clear     <- sum(moves$clear)
n_small     <- n_countries - n_clear
n_pvt_fell  <- sum(moves$d_pvt < 0)

### |- panel headings ----
panel_lab <- c(
  gov = glue("Government's share grew most<br><span style='font-size:11pt'>{n_grew['gov']} countries</span>"),
  ext = glue("Foreign funding's share grew most<br><span style='font-size:11pt'>{n_grew['ext']} countries</span>"),
  pvt = glue("Private share grew most<br><span style='font-size:11pt'>{n_grew['pvt']} countries</span>")
)
moves <- moves |> mutate(panel = factor(panel_lab[grew], levels = panel_lab))

### |- worked example: one real arrow, chosen by a rule declared before rendering ----
## Rule (2026-12-01): government panel; clear movers (government share +5 pts or more) whose
## foreign share is >= 5% at both ends (off the bottom edge); pick the arrow whose length is
## nearest the median length of ALL arrows in the government panel.
gov_panel <- moves |> filter(grew == "gov") |> mutate(len = sqrt((x1 - x0)^2 + (y1 - y0)^2))
example <- gov_panel |>
  filter(d_gov >= 0.05, ext_2000 >= 0.05, ext_2023 >= 0.05) |>
  slice_min(abs(len - median(gov_panel$len)), n = 1, with_ties = FALSE)
## label block in the empty upper-left of the panel, one leader to the arrow's midpoint;
## short year tags at tail (2000) and head (2023)
example_note <- tibble(
  panel = factor(panel_lab["gov"], levels = panel_lab),
  x = 0.215, y = 0.60,                # outside the left edge: no arrow passes here
  label = glue("{example$country_name}\ndot = 2000\narrowhead = 2023\ngovernment\n{percent(example$gov_2000, 1)} \u2192 {percent(example$gov_2023, 1)}"),
  lead_x = 0.20, lead_y = 0.37,
  mid_x = (example$x0 + example$x1) / 2, mid_y = (example$y0 + example$y1) / 2
)
example_tags <- tibble(
  panel = factor(panel_lab["gov"], levels = panel_lab),
  x = c(example$x0 + 0.015, example$x1 - 0.012),
  y = c(example$y0 + 0.012, example$y1 + 0.03),
  hjust = c(0, 1), label = c("2000", "2023")
)
edge_label <- tibble(
  panel = factor(panel_lab["gov"], levels = panel_lab),
  x = 0.5, y = -0.075, label = "Bottom edge: 0% foreign funding"
)

### |- triangle scaffold (repeats in every panel) ----
h <- sqrt(3) / 2
tri <- tibble(x = c(0, 1, 0.5, 0), y = c(0, 0, h, 0))
grid_lines <- map_dfr(c(0.25, 0.5, 0.75), \(s) bind_rows(
  tibble(set = "ext", x = c(s / 2, 1 - s / 2), y = s * h),              # foreign share = s
  tibble(set = "pvt", x = c(s, 0.5 + s / 2), y = c(0, (1 - s) * h)),    # private share = s
  tibble(set = "gov", x = c(1 - s, 0.5 - s / 2), y = c(0, (1 - s) * h)) # government share = s
) |> mutate(level = s))
corners <- tibble(                       # centred under / over each vertex: no clash with the next panel
  x = c(0, 1, 0.5), y = c(-0.075, -0.075, h + 0.05),
  label = c("Government", "Private", "Foreign"), hjust = 0.5
)


## 5. VISUALIZATION ----

### |- plot aesthetics ----
clrs <- get_theme_colors(
  palette = list(
    accent = "#722F37",  
    muted  = "#B9B1A7",   
    frame  = "#8C847C",
    grid   = "#E4DFD6"
  )
)
col_ink    <- clrs$title
col_label  <- clrs$label
col_second <- clrs$caption
col_accent <- clrs$palette$accent
col_muted  <- clrs$palette$muted
col_frame  <- clrs$palette$frame
col_grid   <- clrs$palette$grid

### |- titles and caption ----
title_text <- "Health financing moved in three directions"

subtitle_text <- glue(
  "Each arrow shows how a country's mix of health funding changed from 2000 to 2023. ",
  "Moving toward a corner means a larger share from that source. ",
  "Countries are grouped by the source whose share grew most ",
  "(<span style='color:{col_accent}'>**darker arrows**</span>: that share rose 5 points or more). ",
  "Private funding lost share in {n_pvt_fell} of {n_countries} countries."
)

caption_note <- glue(
  "Shares of current health expenditure, not amounts. {n_countries} countries with data for 2000 and 2023. ",
  "Private: households, employers and non-profits, including out-of-pocket payments. ",
  "Foreign: all funding from outside the country. Arrows are straight lines between 2000 and 2023; the years between are not drawn."
)

caption_text <- paste0(
  caption_note, "<br>",
  create_swd_caption(
    year = 2026,
    month = "Dec",
    source_text = "WHO Global Health Expenditure Database via TidyTuesday"
  )
)

### |- plot theme ----
base_theme <- create_base_theme(clrs)  

weekly_theme <- extend_weekly_theme(
  base_theme,
  theme(
    plot.title = element_text(
      face = "bold", family = title_family, size = title_size,
      color = col_ink, margin = margin(b = 8)
    ),
    plot.subtitle = element_textbox_simple(
      family = fonts$subtitle, size = 11.5, color = col_second,
      lineheight = 1.3, margin = margin(b = 18)
    ),
    plot.caption = element_textbox_simple(
      family = fonts$caption, size = 7, color = col_second,
      lineheight = 1.35, margin = margin(t = 14)
    ),
    strip.text = element_textbox_simple(
      family = fonts$text, face = "bold", size = 13, color = col_ink,
      halign = 0.5, lineheight = 1.2, margin = margin(b = 14)
    ),
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    panel.spacing = unit(5, "lines"),
    plot.margin = margin(16, 30, 10, 30)   
  )
)

theme_set(weekly_theme)

### |- main plot ----
arrow_head <- arrow(length = unit(0.055, "in"), type = "closed")

p <- ggplot() +
  # Geoms
  geom_line(data = grid_lines, aes(x, y, group = interaction(set, level)), color = col_grid, linewidth = 0.3) +
  geom_path(data = tri, aes(x, y), color = col_frame, linewidth = 0.45) +
  geom_segment(
    data = filter(moves, !clear), aes(x0, y0, xend = x1, yend = y1),
    color = col_muted, linewidth = 0.3, arrow = arrow_head
  ) +
  geom_segment(
    data = filter(moves, clear), aes(x0, y0, xend = x1, yend = y1),
    color = col_accent, linewidth = 0.4, arrow = arrow_head
  ) +
  geom_segment(                     # casing: background-coloured underlay isolates the example arrow
    data = mutate(example, panel = factor(panel_lab["gov"], levels = panel_lab)),
    aes(x0, y0, xend = x1, yend = y1), color = clrs$background, linewidth = 2.4,
    arrow = arrow(length = unit(0.09, "in"), type = "closed")
  ) +
  geom_segment(
    data = mutate(example, panel = factor(panel_lab["gov"], levels = panel_lab)),
    aes(x0, y0, xend = x1, yend = y1), color = col_ink, linewidth = 0.7, arrow = arrow_head
  ) +
  # Annotate
  geom_segment(
    data = example_note, aes(lead_x, lead_y, xend = mid_x, yend = mid_y),
    color = col_ink, linewidth = 0.3
  ) +
  geom_text(
    data = example_note, aes(x, y, label = label),
    family = fonts$text, size = 3.1, color = col_ink, lineheight = 0.95, hjust = 1, vjust = 1
  ) +
  geom_point(                       # the example's 2000 position (the only start dot on the chart)
    data = mutate(example, panel = factor(panel_lab["gov"], levels = panel_lab)),
    aes(x0, y0), color = col_ink, fill = clrs$background, shape = 21, size = 2.2, stroke = 0.7
  ) +
  geom_text(
    data = edge_label, aes(x, y, label = label),
    family = fonts$text, size = 3.1, color = col_label, fontface = "italic"
  ) +
  geom_text(
    data = corners, aes(x, y, label = label, hjust = hjust),
    family = fonts$text, size = 3.6, color = col_label
  ) +
  # Scales
  coord_equal(xlim = c(-0.02, 1.02), ylim = c(-0.02, h + 0.02), clip = "off") +
  facet_wrap(~panel, nrow = 1) +
  # Labs
  labs(title = title_text, subtitle = subtitle_text, caption = caption_text)

### |-  preview ----
p + ggview::canvas(width = fig_w, height = fig_h, units = "in", dpi = fig_dpi)


## 6. SAVE ----
save_ggplot(plot = p, file = out_file, width = fig_w, height = fig_h,
            units = "in", dpi = fig_dpi)
## Then run decisions/swd_2026_12_decision_record.R ("HERO GUARDS") and read the SAVED PNG.


# 7. HELPER FUNCTIONS DOCUMENTATION ----

## ============================================================================ ##
##                     CUSTOM HELPER FUNCTIONS                                  ##
## ============================================================================ ##
#
# This analysis uses custom helper functions for consistent theming, fonts,
# and formatting across all my #SWDchallenge projects. The core analysis logic
# (data tidying and visualization) uses only standard tidyverse packages.
#
# -----------------------------------------------------------------------------
# FUNCTIONS USED IN THIS SCRIPT:
# -----------------------------------------------------------------------------
#
# R/utils/fonts.R
#    - setup_fonts()       - Initialize Google Fonts with showtext
#    - get_font_families() - Return standardized font family names
#
# R/utils/social_icons.R
#    - create_swd_caption() - Generate formatted caption with social handles
#                             and #SWDchallenge attribution
#
# R/themes/base_theme.R
#    - create_base_theme()   - Create consistent base ggplot2 theme
#    - extend_weekly_theme() - Add project-specific theme customizations
#    - get_theme_colors()    - Get color palettes for highlight/text
#
# -----------------------------------------------------------------------------
# VIEW SOURCE CODE:
# -----------------------------------------------------------------------------
# All helper functions are open source on GitHub:
# https://github.com/poncest/SWDchallenge/tree/main/R
#
## ============================================================================ ##


# 8. SESSION INFO ----
sessioninfo::session_info(include_base = TRUE)

# ─ Session info ───────────────────────────────────────────────────────────────────────────
# setting  value
# version  R version 4.6.1 (2026-06-24)
# os       macOS Tahoe 26.7.3
# system   aarch64, darwin23
# ui       RStudio
# language (EN)
# collate  en_US.UTF-8
# ctype    en_US.UTF-8
# tz       America/New_York
# date     2026-12-01
# rstudio  2026.11.0+203 Montauk Daisy (desktop)
# pandoc   NA
# quarto   1.9.38 @ /usr/local/bin/quarto
# 
# ─ Packages ───────────────────────────────────────────────────────────────────────────────
# ! package      * version date (UTC) lib source
# base         * 4.6.1   2026-06-25 [?] local
# bit            4.6.0   2025-03-06 [1] CRAN (R 4.6.0)
# bit64          4.8.2   2026-05-19 [1] CRAN (R 4.6.0)
# cli            3.6.6   2026-04-09 [1] CRAN (R 4.6.0)
# commonmark     2.0.0   2025-07-07 [1] CRAN (R 4.6.0)
# P compiler       4.6.1   2026-06-25 [1] local
# crayon         1.5.3   2024-06-20 [1] CRAN (R 4.6.0)
# curl           7.1.0   2026-04-22 [1] CRAN (R 4.6.0)
# P datasets     * 4.6.1   2026-06-25 [1] local
# dplyr        * 1.2.1   2026-04-03 [1] CRAN (R 4.6.0)
# farver         2.1.2   2024-05-13 [1] CRAN (R 4.6.0)
# forcats      * 1.0.1   2025-09-25 [1] CRAN (R 4.6.0)
# generics       0.1.4   2025-05-09 [1] CRAN (R 4.6.0)
# ggplot2      * 4.0.3   2026-04-22 [1] CRAN (R 4.6.0)
# ggtext       * 0.2.0   2026-08-28 [1] CRAN (R 4.6.1)
# ggview       * 0.2.2   2025-07-05 [1] CRAN (R 4.6.0)
# glue         * 1.8.1   2026-04-17 [1] CRAN (R 4.6.0)
# P graphics     * 4.6.1   2026-06-25 [1] local
# P grDevices    * 4.6.1   2026-06-25 [1] local
# P grid           4.6.1   2026-06-25 [1] local
# gridtext       0.1.6   2026-02-19 [1] CRAN (R 4.6.0)
# gtable         0.3.6   2024-10-25 [1] CRAN (R 4.6.0)
# here         * 1.0.2   2025-09-15 [1] CRAN (R 4.6.0)
# hms            1.1.4   2025-10-17 [1] CRAN (R 4.6.0)
# jsonlite       2.0.0   2025-03-27 [1] CRAN (R 4.6.0)
# labeling       0.4.3   2023-08-29 [1] CRAN (R 4.6.0)
# lifecycle      1.0.5   2026-01-08 [1] CRAN (R 4.6.0)
# litedown       0.10    2026-07-11 [1] CRAN (R 4.6.1)
# lubridate    * 1.9.5   2026-02-04 [1] CRAN (R 4.6.0)
# magick       * 2.9.1   2026-02-28 [1] CRAN (R 4.6.0)
# magrittr       2.0.5   2026-04-04 [1] CRAN (R 4.6.0)
# markdown       2.0     2025-03-23 [1] CRAN (R 4.6.0)
# P methods      * 4.6.1   2026-06-25 [1] local
# pacman       * 0.5.1   2019-03-11 [1] CRAN (R 4.6.0)
# P parallel       4.6.1   2026-06-25 [1] local
# pillar         1.11.1  2025-09-17 [1] CRAN (R 4.6.0)
# pkgconfig      2.0.3   2019-09-22 [1] CRAN (R 4.6.0)
# purrr        * 1.2.2   2026-04-10 [1] CRAN (R 4.6.0)
# R6             2.6.1   2025-02-15 [1] CRAN (R 4.6.0)
# ragg         * 1.5.2   2026-03-23 [1] CRAN (R 4.6.0)
# RColorBrewer   1.1-3   2022-04-03 [1] CRAN (R 4.6.0)
# Rcpp           1.1.2   2026-07-05 [1] CRAN (R 4.6.1)
# readr        * 2.2.0   2026-02-19 [1] CRAN (R 4.6.0)
# rlang          1.3.0   2026-07-05 [1] CRAN (R 4.6.1)
# rprojroot      2.1.1   2025-08-26 [1] CRAN (R 4.6.0)
# rsconnect      1.11.2  2026-09-28 [1] CRAN (R 4.6.1)
# rstudioapi     0.19.0  2026-06-11 [1] CRAN (R 4.6.0)
# S7             0.2.2   2026-04-22 [1] CRAN (R 4.6.0)
# scales       * 1.4.0   2025-04-24 [1] CRAN (R 4.6.0)
# sessioninfo    1.2.4   2026-06-04 [1] CRAN (R 4.6.0)
# showtext     * 0.9-8   2026-03-21 [1] CRAN (R 4.6.0)
# showtextdb   * 3.0     2020-06-04 [1] CRAN (R 4.6.0)
# P stats        * 4.6.1   2026-06-25 [1] local
# stringi        1.8.7   2025-03-27 [1] CRAN (R 4.6.0)
# stringr      * 1.6.0   2025-11-04 [1] CRAN (R 4.6.0)
# sysfonts     * 0.8.9   2024-03-02 [1] CRAN (R 4.6.0)
# systemfonts    1.3.2   2026-03-05 [1] CRAN (R 4.6.0)
# textshaping    1.0.5   2026-03-06 [1] CRAN (R 4.6.0)
# tibble       * 3.3.1   2026-01-11 [1] CRAN (R 4.6.0)
# tidyr        * 1.3.2   2025-12-19 [1] CRAN (R 4.6.0)
# tidyselect     1.2.1   2024-03-11 [1] CRAN (R 4.6.0)
# tidyverse    * 2.0.0   2023-02-22 [1] CRAN (R 4.6.0)
# timechange     0.4.0   2026-01-29 [1] CRAN (R 4.6.0)
# P tools          4.6.1   2026-06-25 [1] local
# tzdb           0.5.0   2025-03-15 [1] CRAN (R 4.6.0)
# utf8           1.2.6   2025-06-08 [1] CRAN (R 4.6.0)
# P utils        * 4.6.1   2026-06-25 [1] local
# vctrs          0.7.3   2026-04-11 [1] CRAN (R 4.6.0)
# vroom          1.7.1   2026-03-31 [1] CRAN (R 4.6.0)
# withr          3.0.3   2026-06-19 [1] CRAN (R 4.6.0)
# xfun           0.60    2026-07-09 [1] CRAN (R 4.6.1)
# xml2           1.6.0   2026-06-22 [1] CRAN (R 4.6.1)
# 
# [1] /Library/Frameworks/R.framework/Versions/4.6/Resources/library
# 
# * ── Packages attached to the search path.
# P ── Loaded and on-disk path mismatch.
# 
# ──────────────────────────────────────────────────────────────────────────────────────────
# > 
