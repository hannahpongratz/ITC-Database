rm(list = ls())

library(dplyr)
library(sf)
library(rnaturalearth)
library(ggplot2)
library(countrycode)
library(ggpubr)
library(cowplot)
library(PNWColors)

fam <- if (Sys.info()[["sysname"]] == "Windows") "Calibri" else "Carlito"

lgnd_fts <- 13
ttl_tts <- 20
lab_sz <- 16
tick_sz <- lab_sz * 0.65

theme_bw_custom <- function(base_family = fam) {
  theme_bw(base_family = base_family) +
    theme(
      panel.border = element_rect(color = "#000000", fill = NA, linewidth = 1),
      axis.line = element_line(color = "#000000", linewidth = 0),
      axis.ticks = element_line(color = "#000000"),
      axis.text = element_text(color = "#000000"),
      axis.title = element_text(color = "#000000"),
      panel.grid = element_blank()
    )
}

pie_theme <- function(legend_x) {
  theme_void() +
    theme(
      legend.position = c(legend_x, 0.5),
      legend.key.size = unit(0.2, "cm"),
      legend.title = element_blank(),
      legend.text = element_text(size = lgnd_fts, family = fam, colour = "#000000"),
      plot.title = element_text(hjust = 0.5, size = ttl_tts, face = "bold", margin = margin(b = 0), vjust = -5, family = fam, colour = "#000000"),
      plot.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "pt")
    )
}

recode_procedure <- function(x) {
  x <- case_when(
    x == "5-Trial Delay Discounting Task" ~ "Other",
    x == "Staircase Procedure" ~ "Other",
    x == "Kirby Questionnaire" ~ "Kirby",
    x == "Fixed Choice Set" ~ "Fixed Set",
    x == "Random Choice" ~ "Random Set",
    x == "Titration Procedure" ~ "Titration",
    .default = x
  )
  factor(
    x,
    levels = c("Full Cross", "Fixed Set", "Random Set", "Kirby", "Titration", "Other"),
    ordered = TRUE
  )
}

load(here::here("data", "all_data.RData"))

all_data <- all_data |>
  dplyr::filter(!subj_excl %in% TRUE, !trial_excl %in% TRUE) |>
  dplyr::mutate(
    procedure = recode_procedure(procedure),
    incentivization = factor(
      incentivization,
      levels = c("Hypothetical", "Potentially Real", "Real")
    )
  )

sub_sess_data <- all_data |>
  dplyr::group_by(paper, subj_ident, sess_ident) |>
  dplyr::summarise(
    rt_mean = mean(rt, na.rm = TRUE),
    rt_median = median(rt, na.rm = TRUE),
    mean_choice = mean(choice, na.rm = TRUE),
    procedure = dplyr::first(procedure),
    rt_data_analyzed = factor(dplyr::first(rt_data_analyzed)),
    .groups = "drop"
  )

summary_data <- all_data |>
  dplyr::group_by(paper) |>
  dplyr::summarise(country = dplyr::first(country), .groups = "drop")

country_counts <- summary_data |>
  dplyr::mutate(
    country = dplyr::case_when(
      country == "UK" ~ "United Kingdom",
      country == "USA" ~ "United States of America",
      country == "Mixed" ~ NA,
      .default = country
    )
  ) |>
  dplyr::mutate(iso_a3 = countrycode::countrycode(country, origin = "country.name", destination = "iso3c")) |>
  dplyr::filter(!is.na(iso_a3)) |>
  dplyr::count(iso_a3, name = "n") |>
  dplyr::mutate(sqrt_n = sqrt(n))

world <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") |>
  dplyr::filter(name_long != "Antarctica") |>
  sf::st_transform(crs = "+proj=robin")

centroids <- world |>
  dplyr::select(iso_a3, geometry) |>
  dplyr::mutate(centroid = sf::st_point_on_surface(geometry)) |>
  sf::st_set_geometry("centroid") |>
  dplyr::inner_join(country_counts, by = "iso_a3")

worldmap <- ggplot() +
  geom_sf(data = world, fill = "#000000", color = "#000000", size = 0.2) +
  geom_sf(data = centroids, aes(size = sqrt_n), color = "#dd4124", alpha = 0.9) +
  scale_size_continuous(range = c(2, 5) * 1.25) +
  theme_void() +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    legend.position = "none",
    plot.margin = margin(0, 0, 0, 0)
  ) +
  coord_sf(
    xlim = c(-1.4e7, 1.6e7),
    ylim = c(-6.5e6, 8.5e6),
    expand = FALSE
  )

# PNWColors "Bay" palettes
proc_colors <- as.character(PNWColors::pnw_palette("Bay", 13, type = "continuous"))[seq(2,12,2)]
names(proc_colors) <- levels(all_data$procedure)

inc_colors <- as.character(PNWColors::pnw_palette("Bay", 6, type = "continuous"))[c(2, 3, 5)]
names(inc_colors) <- levels(all_data$incentivization)

binary_colors <- as.character(PNWColors::pnw_palette("Bay", 4, type = "continuous"))[c(2, 3)]

proc_pie <- all_data |>
  dplyr::distinct(paper, procedure) |>
  dplyr::count(procedure) |>
  dplyr::mutate(fraction = n / sum(n)) |>
  ggplot(aes(x = 1, y = fraction, fill = procedure)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = proc_colors) +
  annotate("rect", xmin = 0.4, xmax = 1.2, ymin = -Inf, ymax = Inf, fill = "white", color = NA) +
  ggtitle("Procedure") +
  pie_theme(0.51)

inc_pie <- all_data |>
  dplyr::distinct(paper, incentivization) |>
  dplyr::count(incentivization) |>
  dplyr::mutate(fraction = n / sum(n)) |>
  ggplot(aes(x = 1, y = fraction, fill = incentivization)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = inc_colors) +
  annotate("rect", xmin = 0.4, xmax = 1.2, ymin = -Inf, ymax = Inf, fill = "white", color = NA) +
  ggtitle("Incentivization") +
  pie_theme(0.51)

rta_pie <- all_data |>
  dplyr::distinct(paper, rt_data_analyzed) |>
  dplyr::count(rt_data_analyzed) |>
  dplyr::mutate(
    fraction = n / sum(n),
    rt_data_analyzed = factor(rt_data_analyzed, labels = c("No", "Yes"))
  ) |>
  ggplot(aes(x = 1, y = fraction, fill = rt_data_analyzed)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = binary_colors) +
  annotate("rect", xmin = 0.4, xmax = 1.2, ymin = -Inf, ymax = Inf, fill = "white", color = NA) +
  ggtitle("RTs analyzed previously") +
  pie_theme(0.5)

os_pie <- all_data |>
  dplyr::distinct(paper, online_study) |>
  dplyr::count(online_study) |>
  dplyr::mutate(
    fraction = n / sum(n),
    online_study = factor(online_study, labels = c("In-lab", "Online"))
  ) |>
  ggplot(aes(x = 1, y = fraction, fill = online_study)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = binary_colors) +
  annotate("rect", xmin = 0.4, xmax = 1.2, ymin = -Inf, ymax = Inf, fill = "white", color = NA) +
  ggtitle("Online Study") +
  pie_theme(0.525)

paper_ranks_rt <- sub_sess_data |>
  dplyr::group_by(paper) |>
  dplyr::summarise(avg_rt = median(rt_mean, na.rm = TRUE)) |>
  dplyr::arrange(-avg_rt) |>
  dplyr::mutate(paper_ind_rt = row_number())

paper_ranks_choice <- sub_sess_data |>
  dplyr::group_by(paper) |>
  dplyr::summarise(avg_choice = mean(mean_choice, na.rm = TRUE)) |>
  dplyr::arrange(-avg_choice) |>
  dplyr::mutate(paper_ind_choice = row_number())

sub_sess_data <- sub_sess_data |>
  dplyr::left_join(paper_ranks_rt |> dplyr::select(paper, paper_ind_rt), by = "paper") |>
  dplyr::left_join(paper_ranks_choice |> dplyr::select(paper, paper_ind_choice), by = "paper")

dist_theme <- theme_bw_custom() +
  theme(
    legend.position = "none",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title = element_text(size = lab_sz, family = fam, colour = "#000000"),
    axis.text = element_text(size = tick_sz, family = fam, colour = "#000000")
  )

rt_dist <- ggplot(
  data = sub_sess_data,
  mapping = aes(x = rt_median, y = paper_ind_rt, color = procedure, shape = rt_data_analyzed)
) +
  geom_jitter(width = 0, height = 0, size = 0.5) +
  scale_y_continuous(expand = c(0, 0), name = "Study") +
  scale_color_manual(values = proc_colors) +
  scale_x_continuous(
    name = "Median RT per subject",
    limits = c(0, quantile(sub_sess_data$rt_median, probs = 0.975)),
    expand = c(0.01, 0.01)
  ) +
  dist_theme

choice_dist <- ggplot(
  data = sub_sess_data,
  mapping = aes(x = mean_choice * 100, y = paper_ind_choice, color = procedure, shape = rt_data_analyzed)
) +
  geom_jitter(width = 0, height = 0, size = 0.5) +
  scale_y_continuous(expand = c(0, 0), name = "Study") +
  scale_color_manual(values = proc_colors) +
  scale_x_continuous(
    name = "Proportion of LL Choices per subject",
    labels = scales::label_percent(scale = 1),
    limits = c(0, 100),
    expand = c(0.01, 0.01)
  ) +
  dist_theme

rt_dist_wrapped <- ggdraw() +
  draw_plot(rt_dist, x = 0.05, y = 0.05, width = 0.9, height = 0.9)

choice_dist_wrapped <- ggdraw() +
  draw_plot(choice_dist, x = 0.05, y = 0.05, width = 0.9, height = 0.9)

p1b <- ggarrange(
  ggarrange(
    ggarrange(inc_pie, rta_pie, os_pie, proc_pie, nrow = 1, ncol = 4),
    worldmap,
    nrow = 2,
    heights = c(0.75, 1.25)
  ),
  ggarrange(rt_dist_wrapped, choice_dist_wrapped, nrow = 2, ncol = 1),
  nrow = 1,
  ncol = 2,
  widths = c(3, 1)
)

dir.create(here::here("site"), showWarnings = FALSE)

ragg::agg_png(
  filename = here::here("site", "overview.png"),
  width = 45,
  height = 24,
  units = "cm",
  res = 200
)
print(p1b)
invisible(dev.off())

stats <- list(
  n_studies = dplyr::n_distinct(all_data$paper),
  n_participants = dplyr::n_distinct(all_data$subj_ident),
  n_trials = nrow(all_data),
  n_countries = nrow(country_counts)
)

saveRDS(stats, here::here("site", "stats.rds"))