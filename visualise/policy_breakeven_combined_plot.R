library(dplyr)
library(ggplot2)
library(ggtext)
library(readr)
library(tidyr)
library(here)
library(patchwork)

source(here("visualise", "theme_clean.R"))

if (exists("snakemake")) {
  grid_file    <- snakemake@input[["grid"]]
  summary_file <- snakemake@input[["summary"]]
  out_file     <- snakemake@output[["combined"]]
} else {
  grid_file    <- here("data", "policy_breakeven_country_grid.csv")
  summary_file <- here("data", "policy_breakeven_country_summary.csv")
  out_file     <- here("output", "policy_breakeven_combined.png")
}

policies      <- c("SAF_ETS", "GBF")
policy_names  <- setNames(policy_label(policies), policies)
policy_values <- c(SAF_ETS = policy_contrast_colors[["saf"]],
                   GBF     = policy_contrast_colors[["gbf"]])

color_scale <- scale_color_manual(name = NULL, values = policy_values,
                                  labels = policy_names, breaks = policies)
fill_scale  <- scale_fill_manual(values = policy_values, guide = "none")

shared_theme <- theme_paper()

# All percentages in this figure are increases in the *ticket price* (not the
# fuel price) relative to today's fare. Worked example used throughout: a
# ticket that costs $100 today.
example_fare <- 100
fare <- function(pct) sprintf("$%g", example_fare * (1 + pct / 100))

# Coloured policy abbreviation for markdown text (strip titles)
in_color <- function(text, policy) {
  sprintf("<span style='color:%s'>%s</span>", policy_values[[policy]], text)
}

# ── Load data ────────────────────────────────────────────────────────────────

prob_df <- read_csv(grid_file, show_col_types = FALSE) |>
  mutate(country = factor(country, levels = country_levels),
         policy  = factor(policy, levels = policies))

# ── Panel A: choice probability vs ticket price increase ────────────────────

# Only the tested range (+10% to +50%), so no extrapolated curve is shown
tested_cost_levels <- c(10, 30, 50)

p_a <- ggplot(filter(prob_df, in_tested_range), aes(x = cost_pct)) +
  geom_neutral_line(0.5) +
  geom_ribbon(aes(ymin = prob_lower, ymax = prob_upper, fill = policy),
              alpha = 0.10) +
  geom_line(aes(y = prob, color = policy), linewidth = 0.6) +
  facet_wrap(~country, nrow = 1) +
  color_scale + fill_scale +
  scale_x_continuous(breaks = tested_cost_levels,
                     labels = paste0("+", tested_cost_levels, "%"),
                     expand = expansion(mult = 0.12)) +
  scale_y_continuous(breaks = c(0.3, 0.4, 0.5, 0.6, 0.7)) +
  coord_cartesian(ylim = c(0.3, 0.8)) +
  shared_theme +
  guides(color = guide_legend(override.aes = list(linewidth = 0.8))) +
  labs(x = sprintf("Ticket price increase (e.g. +30%%: a $%g ticket costs %s)",
                   example_fare, fare(30)),
       y = "Choice probability")

# ── Panel B: slices of panel A at the same and at a smaller GBF increase ────

# SAF + carbon storage stays at a +30% ticket price increase in every column;
# GBF's increase is `discount`% smaller (e.g. 30% smaller: +30% -> +21%).
# Values are read off the panel-A curves (same estimates and 95% CIs).
reference_cost <- 30
gbf_discounts  <- c(0, 10, 30, 50)

scenarios <- tibble(discount = gbf_discounts,
                    gbf_cost = reference_cost * (1 - gbf_discounts / 100)) |>
  mutate(scenario = paste0(
    if_else(discount == 0, "<b>Same ticket price<br>increase (+30%)</b>",
            sprintf("<b>GBF increase<br>%g%% smaller (+%g%%)</b>", discount, gbf_cost)),
    "<br>",
    in_color(fare(reference_cost), "SAF_ETS"), " vs ",
    in_color(fare(gbf_cost), "GBF")
  ))

# Read the grid at the nearest grid point (0.5 pp steps)
at_cost <- function(pol, cost) {
  prob_df |>
    filter(policy == pol) |>
    group_by(country) |>
    slice_min(abs(cost_pct - cost), n = 1, with_ties = FALSE) |>
    ungroup()
}

panel_b_df <- bind_rows(lapply(seq_len(nrow(scenarios)), function(i) {
  bind_rows(at_cost("SAF_ETS", reference_cost),
            at_cost("GBF", scenarios$gbf_cost[i])) |>
    mutate(scenario = scenarios$scenario[i])
}))

# Countries top to bottom in the usual order; SAF row above GBF in each country
# (manual offsets, as position_dodge doesn't offset points and lineranges the
# same way on a continuous y axis)
row_pos      <- setNames(rev(seq_along(country_levels)), country_levels)
dodge_offset <- c(SAF_ETS = 0.15, GBF = -0.15)

panel_b_df <- panel_b_df |>
  mutate(
    scenario = factor(scenario, levels = scenarios$scenario),
    y        = row_pos[as.character(country)] + dodge_offset[as.character(policy)]
  )

dot_theme <- list(
  shared_theme,
  theme(axis.title.y = element_blank(),
        axis.ticks.y = element_blank(),
        strip.clip   = "off",
        strip.text   = element_markdown(face = "plain", size = paper_font_size,
                                        lineheight = 1.2))
)
x_prob <- scale_x_continuous(breaks = c(0.4, 0.5, 0.6, 0.7))
y_rows <- scale_y_continuous(breaks = row_pos, labels = names(row_pos),
                             limits = range(row_pos) + c(-0.6, 0.6),
                             expand = expansion(0))

p_b <- ggplot(panel_b_df, aes(x = prob, y = y, color = policy)) +
  geom_vline(xintercept = 0.5, color = reference_line_color, linetype = "dashed",
             linewidth = 0.3) +
  geom_linerange(aes(xmin = prob_lower, xmax = prob_upper),
                 linewidth = paper_ci_width) +
  geom_point(size = paper_point_size) +
  facet_wrap(~scenario, nrow = 1) +
  color_scale + x_prob + y_rows +
  guides(color = "none") +  # legend comes from panel A
  dot_theme +
  labs(x = "Choice probability")

# ── Panel C: each pathway at its projected 2050 ticket price increase ───────

# Central projection = median over the cost pathways of each fuel family
# (eSAF for SAF + carbon storage, GBF for GBF); 95% CIs are model uncertainty
# only. No projection for the UAE (costs do not pass through to tickets).
# Hollow dots throughout, to set the projections apart from the panel-B
# scenarios; an asterisk marks a projected increase outside the tested
# +10% to +50% range.
proj <- read_csv(summary_file, show_col_types = FALSE) |>
  filter(country %in% country_levels, !is.na(gbf_central)) |>
  transmute(country,
            SAF_ETS_prob  = prob_saf_at_projected,
            SAF_ETS_lower = prob_saf_at_projected_lower,
            SAF_ETS_upper = prob_saf_at_projected_upper,
            SAF_ETS_cost  = esaf_central,
            GBF_prob  = prob_gbf_at_projected,
            GBF_lower = prob_gbf_at_projected_lower,
            GBF_upper = prob_gbf_at_projected_upper,
            GBF_cost  = gbf_central) |>
  pivot_longer(-country, names_to = c("policy", ".value"),
               names_pattern = "^(SAF_ETS|GBF)_(.*)$") |>
  mutate(policy   = factor(policy, levels = policies),
         y        = row_pos[country] + dodge_offset[as.character(policy)],
         tested   = cost >= tested_cost_levels[1] & cost <= max(tested_cost_levels),
         label    = paste0(sprintf("+%g%%", cost), if_else(tested, "", "*")),
         panel    = "<b>Projected 2050<br>ticket price increase</b><br>(median of cost pathways)")

missing_rows <- tibble(country = setdiff(country_levels, proj$country)) |>
  mutate(y = row_pos[country], panel = proj$panel[1])

p_c <- ggplot(proj, aes(x = prob, y = y, color = policy)) +
  geom_vline(xintercept = 0.5, color = reference_line_color, linetype = "dashed",
             linewidth = 0.3) +
  geom_linerange(aes(xmin = lower, xmax = upper), linewidth = paper_ci_width) +
  geom_point(shape = 21, size = paper_point_size, fill = "white", stroke = 0.8) +
  geom_text(aes(x = upper, label = label), hjust = -0.2,
            size = paper_text_size, show.legend = FALSE) +
  geom_text(data = missing_rows, aes(x = 0.62, y = y, label = "No projection"),
            inherit.aes = FALSE, size = paper_text_size,
            color = reference_line_color) +
  facet_wrap(~panel) +
  color_scale + x_prob + y_rows +
  coord_cartesian(xlim = c(0.4, 0.85), clip = "off") +
  guides(color = "none") +
  dot_theme +
  theme(axis.text.y = element_blank()) +
  labs(x = "Choice probability")

# ── Assemble and save ────────────────────────────────────────────────────────

# One shared legend at the bottom (identical colour scales are merged)
bottom   <- (p_b | p_c) + plot_layout(widths = c(4, 1.25))
combined <- (p_a / bottom) +
  plot_layout(heights = c(1, 1.15), guides = "collect") +
  panel_tags() &
  theme(legend.position = "bottom")

save_paper_figure(combined, out_file, height_mm = 155)
message("Combined breakeven plot saved: ", out_file)
