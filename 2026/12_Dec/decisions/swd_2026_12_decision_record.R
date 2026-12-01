## Challenge: #SWDchallenge 2026 -- DEC | borrow a chart from another industry
## File:      2026/12_Dec/decisions/swd_2026_12_decision_record.R
## Purpose:   build-only evidence behind the copy and the evaluation tables (R01 WHO health
##            financing). Runs top to bottom; each section prints the numbers it backs.
##            Not the hero. Decision tables: decisions/swd_2026_12_evaluation.md
## Note:      the Step 0.5 screens of the other candidates (B1 OWID energy, B2 Carbon Majors,
##            B3 UN votes, R02 avocado oil) ran in Claude's sandbox (Python); none of their
##            numbers appear on the image or in the post.
## Author:    Steven Ponce
## Date:      2026-12-01

## 0. SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, glue, scales, here, magick, ragg, showtext)

pc2_share <- function(m) {             # second-axis share of variance, raw shares (frozen G2 rule)
  m <- m / rowSums(m)
  ev <- eigen(cov(m), symmetric = TRUE, only.values = TRUE)$values
  ev[2] / sum(ev)
}


## 1. READ (every field character, no NA tokens) ----
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-04-21/"
health_raw <- read_csv(paste0(tt_url, "health_spending.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE)
schemes_raw <- read_csv(paste0(tt_url, "financing_schemes.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE)
stopifnot(all(map_lgl(health_raw, is.character)))
print(map_int(health_raw, ~ sum(.x == "NA")))


## 2. PHASE 0 ----
usd <- health_raw |>
  filter(indicator_code %in% c("gghed_usd2023", "pvtd_usd2023", "ext_usd2023", "che_usd2023"), value != "NA") |>
  mutate(value = as.numeric(value), year = as.integer(year)) |>
  select(iso3_code, country_name, year, indicator_code, value) |>
  pivot_wider(names_from = indicator_code, values_from = value)

### |- (1) field arithmetic: the three sources close to CHE exactly in US$ ----
closure <- usd |> drop_na() |> filter(che_usd2023 > 0) |>
  mutate(rel_gap = (gghed_usd2023 + pvtd_usd2023 + ext_usd2023) / che_usd2023 - 1)
print(summary(abs(closure$rel_gap)))                     # max ~5e-8: exact
pct <- health_raw |> filter(indicator_code %in% c("gghed_che", "pvtd_che", "ext_che"), value != "NA") |>
  mutate(value = as.numeric(value)) |> summarise(s = sum(value), .by = c(iso3_code, year))
cat("published % fields: sum range", range(pct$s), "(rounded fields; not used)\n")

### |- (2) NA meaning: zero external is real (no foreign funding), not missing ----
shares <- usd |> select(-che_usd2023) |> drop_na() |>
  mutate(total = gghed_usd2023 + pvtd_usd2023 + ext_usd2023) |> filter(total > 0) |>
  mutate(gov = gghed_usd2023 / total, pvt = pvtd_usd2023 / total, ext = ext_usd2023 / total)
cat("2023: countries with zero external:", sum(shares$year == 2023 & shares$ext == 0), "\n")

### |- (3) coverage by year ----
print(count(shares, year) |> filter(year %in% c(2000, 2010, 2020, 2023)))

### |- (4) provenance (recorded) ----
## WHO GHED: government = domestic government revenues + social health insurance contributions;
## private = households, corporations, non-profits (prepaid or out-of-pocket);
## external = all inflows from outside the country, incl. foreign transfers distributed by government.
## Curated by ONE Data (bblocks-data-importers). Copy wording: "foreign funding", not "donors".

### |- (5) tails, 2023 ----
s23 <- filter(shares, year == 2023)
print(slice_max(s23, ext, n = 6, with_ties = FALSE) |> select(country_name, ext))
print(slice_max(s23, pvt, n = 5, with_ties = FALSE) |> select(country_name, pvt))


## 3. SCREENING, SCORECARD AND FALSIFICATION ----

### |- G2 (frozen rule; R01 verdict is POST-HOC) ----
m23 <- as.matrix(select(s23, gov, pvt, ext))
cat(sprintf("2023 n=%d: PC2 raw %.1f%%; without external >= 20%%: %.1f%% (drops %d)\n",
  nrow(m23), 100 * pc2_share(m23), 100 * pc2_share(m23[m23[, 3] < 0.2, ]), sum(m23[, 3] >= 0.2)))

### |- scorecard rows: base rate and weighting ----
cat(sprintf("base rate: any external %.1f%%, >= 1%% external %.1f%%\n", 100 * mean(s23$ext > 0), 100 * mean(s23$ext >= 0.01)))
w <- colSums(select(s23, gghed_usd2023, pvtd_usd2023, ext_usd2023)); print(round(100 * w / sum(w), 1))
print(round(100 * colMeans(select(s23, gov, pvt, ext)), 1))

### |- fixed panel 2000 -> 2023 ----
moves <- shares |> filter(year %in% c(2000, 2023)) |>
  select(iso3_code, country_name, year, gov, pvt, ext) |>
  pivot_wider(names_from = year, values_from = c(gov, pvt, ext)) |> drop_na() |>
  mutate(d_gov = gov_2023 - gov_2000, d_pvt = pvt_2023 - pvt_2000, d_ext = ext_2023 - ext_2000)
stopifnot(nrow(moves) == 148)

### |- cohort falsification: groups fixed by 2000 external share ----
sweep <- map_dfr(c(.05, .10, .15, .20, .25, .30), \(t) moves |>
  mutate(cohort = ext_2000 >= t) |>
  summarise(n = n(), d_gov = 100 * mean(d_gov), d_pvt = 100 * mean(d_pvt), d_ext = 100 * mean(d_ext), .by = cohort) |>
  mutate(threshold = t))
print(sweep, n = Inf)
entrants <- filter(moves, ext_2000 < .10, ext_2023 >= .20); leavers <- filter(moves, ext_2000 >= .20, ext_2023 < .10)
cat("entrants:", nrow(entrants), " leavers:", nrow(leavers), "\n")

### |- counts behind the copy ----
oop <- schemes_raw |> filter(indicator_code == "hf3_che", year %in% c("2000", "2023"), value != "NA") |>
  mutate(value = as.numeric(value) / 100) |> select(iso3_code, year, value) |>
  pivot_wider(names_from = year, values_from = value, names_prefix = "oop_")
mo <- inner_join(moves, oop, by = "iso3_code") |> drop_na(oop_2000, oop_2023)
cat(sprintf("private share fell: %d of %d (> 2 pts %d, > 5 pts %d); rose > 5 pts %d\n",
  sum(moves$d_pvt < 0), nrow(moves), sum(moves$d_pvt < -.02), sum(moves$d_pvt < -.05), sum(moves$d_pvt > .05)))
cat(sprintf("out-of-pocket share fell: %d of %d\n", sum(mo$oop_2023 < mo$oop_2000), nrow(mo)))
fallers <- filter(moves, d_pvt < -.02)
cat(sprintf("of %d fallers (> 2 pts): government gained more in %d, foreign in %d\n",
  nrow(fallers), sum(fallers$d_gov >= fallers$d_ext), sum(fallers$d_gov < fallers$d_ext)))

### |- classification (largest share gain) and its robustness ----
cls <- moves |> mutate(
  gain_max = pmax(d_gov, d_pvt, d_ext),
  grew = case_when(d_gov == gain_max ~ "gov", d_ext == gain_max ~ "ext", TRUE ~ "pvt"),
  second = pmap_dbl(list(d_gov, d_pvt, d_ext), \(a, b, c) sort(c(a, b, c), decreasing = TRUE)[2]))
print(count(cls, grew))
print(count(cls, grew, clear = gain_max >= .05))
cat("near-ties (top two within 1 pt):", sum(cls$gain_max - cls$second < .01), "; exact ties:", sum(cls$gain_max == cls$second), "\n")

### |- vector-field admission rule (declared before computing; field NOT rendered) ----
xy <- function(p, e) cbind(p + e / 2, e * sqrt(3) / 2)
cell <- paste(pmin(floor(moves$pvt_2000 * 4), 3), pmin(floor(moves$ext_2000 * 4), 3), pmin(floor(moves$gov_2000 * 4), 3))
v <- xy(moves$pvt_2023, moves$ext_2023) - xy(moves$pvt_2000, moves$ext_2000)
u <- v / sqrt(rowSums(v^2))
coh <- tibble(cell, ux = u[, 1], uy = u[, 2]) |> summarise(n = n(), R = sqrt(mean(ux)^2 + mean(uy)^2), .by = cell)
cat(sprintf("countries in coherent cells (n >= 5, R >= 0.70): %d of %d\n", sum(coh$n[coh$n >= 5 & coh$R >= .70]), nrow(moves)))


## 4. HERO GUARDS (run AFTER 12_Dec.R has saved the PNG) ----
hero_file <- here::here("2026/12_Dec/12_Dec.R")
stopifnot(file.exists(hero_file))
hero <- parse(hero_file)
assigned <- map_chr(as.list(hero), ~ if (is.call(.x) && identical(.x[[1]], as.name("<-"))) deparse(.x[[2]]) else NA_character_)
take <- c("fig_w", "fig_h", "fig_dpi", "out_file", "title_size", "tt_url", "health_raw", "shares", "moves",
          "n_countries", "n_grew", "n_clear", "n_small", "n_pvt_fell", "panel_lab", "clrs", "col_accent",
          "title_text", "subtitle_text", "caption_note")
stopifnot(all(take %in% assigned))
h <- new.env()
source(here::here("R/themes/base_theme.R"), local = h)     # get_theme_colors() for clrs
for (nm in take) eval(hero[[which(assigned == nm)[1]]], envir = h)

### |- read and counts ----
stopifnot(
  nrow(h$health_raw) > 0, is.character(h$health_raw$value),
  h$n_countries == 148,
  h$n_grew[["gov"]] == 74, h$n_grew[["ext"]] == 45, h$n_grew[["pvt"]] == 29,
  h$n_clear == 117, h$n_small == 31,
  h$n_pvt_fell == 111,
  sum(h$n_grew) == h$n_countries
)

### |- copy: banned words AND required content, markup stripped, one string ----
copy_all <- str_to_lower(str_remove_all(
  paste(c(h$title_text, h$subtitle_text, h$caption_note, unname(h$panel_lab)), collapse = " "), "<[^>]+>"))
stopifnot(length(copy_all) == 1)
banned <- c("replaced", "picked up", "substitut", "significant", "donor", "almost everywhere",
            "households and employers", "aid ")
required <- c("2000", "2023", "grew most", "not amounts", "5 points", "111 of 148", "foreign")
print(banned[str_detect(copy_all, fixed(banned))]); print(required[!str_detect(copy_all, fixed(required))])
stopifnot(!any(str_detect(copy_all, fixed(banned))), all(str_detect(copy_all, fixed(required))))

### |- title fits on the save device (measured, real font) ----
source(here::here("R/utils/fonts.R"))
setup_fonts()
title_family <- get_font_families()$title_1
stopifnot(!is.null(title_family), title_family %in% sysfonts::font_families(),
          showtext::showtext_opts()$dpi == h$fig_dpi)
tmp <- tempfile(fileext = ".png")
ragg::agg_png(tmp, width = h$fig_w, height = h$fig_h, units = "in", res = h$fig_dpi)
dev_id <- dev.cur(); stopifnot(dev_id > 1)
grid::grid.newpage(); showtext::showtext_begin()
title_w <- grid::convertWidth(grid::grobWidth(grid::textGrob(h$title_text,
  gp = grid::gpar(fontfamily = title_family, fontface = "bold", fontsize = h$title_size))), "in", valueOnly = TRUE)
showtext::showtext_end(); dev.off(dev_id)
available <- h$fig_w - (30 + 30) / 72   # plot.margin l + r in the hero theme
cat(sprintf("title width %.2f in of %.2f in available\n", title_w, available))
stopifnot(title_w <= available)

### |- saved PNG (judge the written file, not the preview) ----
png_path <- here::here(h$out_file)
png_info <- magick::image_info(magick::image_read(png_path))
cat("PNG", png_info$width, "x", png_info$height, "\n")
stopifnot(
  png_info$width == round(h$fig_w * h$fig_dpi),
  abs(png_info$height - h$fig_h * h$fig_dpi) <= 1,
  round(png_info$width / h$fig_w) == showtext::showtext_opts()$dpi
)
cat("hero guards: all passed\n")
