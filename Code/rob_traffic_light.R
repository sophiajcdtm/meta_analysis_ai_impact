# =============================================================================
# MAGENAI: risk-of-bias traffic-light plots
# =============================================================================
# Reads ../Data/bias_results.csv (one row per coded effect, Sebastian Maier's
# layout, semicolon-separated) and draws one traffic-light plot per tool:
#   Plots/figure_rob_traffic_light_rob2.png    RoB 2 (randomised studies)
#   Plots/figure_rob_traffic_light_robins.png  ROBINS-I (non-randomised studies)
# Rows = coded effects grouped by domain, columns = bias domains, last column
# = overall judgement (worst domain rule). Also writes Plots/table_rob_counts.csv.
#
# Run from the Code folder:  Rscript rob_traffic_light.R
# =============================================================================

library(tidyverse)

data_path <- "../Data/bias_results.csv"
out_dir   <- "../Plots"
dir.create(out_dir, showWarnings = FALSE)

# -----------------------------------------------------------------------------
# 1. Read and reshape
# -----------------------------------------------------------------------------
rob_raw <- read_delim(data_path, delim = ";", na = c("", "NA"),
                      show_col_types = FALSE, trim_ws = TRUE)

cat("Rows read:", nrow(rob_raw), "effects from",
    n_distinct(rob_raw$study_id), "studies\n")

# Row groups use the domain as coded in the coding sheet (five levels), not
# the domain column of the bias file. Fixed group order.
domain_order <- c("Educational Setting", "Software Development", "Professional Services",
                  "Creative Industry", "Business and General Knowledge Work")
sheet_domain <- read_csv("../Data/magenai_coding_sheet.csv", na = c("", "NA"),
                         show_col_types = FALSE, name_repair = "minimal") %>%
  select(report_id = effect_id, domain = domain)
rob_raw <- rob_raw %>%
  select(-domain) %>%
  left_join(sheet_domain, by = "report_id")
stopifnot(all(rob_raw$domain %in% domain_order))

domain_labels <- c(
  rob2_d1         = "D1: Randomisation\nprocess",
  rob2_d2         = "D2: Deviations from\nintended interventions",
  rob2_d3         = "D3: Missing\noutcome data",
  rob2_d4         = "D4: Measurement\nof the outcome",
  rob2_d5         = "D5: Selection of the\nreported result",
  rob2_d1b_timing = "D1b: Timing of\nidentification (cluster only)",
  rob2_ds         = "DS: Period and carryover\neffects (crossover only)",
  robins_d1a      = "D1a: Confounding",
  robins_d1b      = "D1b: Time-varying\nconfounding",
  robins_d2       = "D2: Selection of\nparticipants",
  robins_d3       = "D3: Classification\nof interventions",
  robins_d4       = "D4: Deviations from\nintended interventions",
  robins_d5       = "D5: Missing data",
  robins_d6       = "D6: Measurement\nof outcomes",
  overall_risk    = "Overall"
)

# Column order per tool. The empty string is a spacer column before the
# tool-specific domains and the overall judgement.
rob2_cols   <- c("rob2_d1", "rob2_d2", "rob2_d3", "rob2_d4", "rob2_d5", "",
                 "rob2_d1b_timing", "rob2_ds", "overall_risk")
# robins_d1b (time-varying confounding) is left out: no included study has a
# value there.
robins_cols <- c("robins_d1a", "robins_d2", "robins_d3",
                 "robins_d4", "robins_d5", "robins_d6", "", "overall_risk")

rob_long <- rob_raw %>%
  mutate(tool = if_else(str_detect(bias_tool, "ROBINS"), "ROBINS-I", "RoB 2")) %>%
  select(tool, study_id, report_id, domain, starts_with("rob2_"),
         starts_with("robins_"), overall_risk) %>%
  pivot_longer(c(starts_with("rob2_"), starts_with("robins_"), overall_risk),
               names_to = "column", values_to = "judgement") %>%
  filter(!is.na(judgement)) %>%
  mutate(
    judgement = factor(judgement,
                       levels = c("Low", "Some concerns", "Moderate",
                                  "High", "Serious", "Critical")),
    domain    = factor(domain, levels = domain_order)
  )

# -----------------------------------------------------------------------------
# 2. Plot
# -----------------------------------------------------------------------------
judgement_colours <- c(
  "Low"           = "#4C9A5E",
  "Some concerns" = "#E6C84B",
  "Moderate"      = "#E6C84B",
  "High"          = "#C0392B",
  "Serious"       = "#C0392B",
  "Critical"      = "#6E1414"
)

make_traffic_light <- function(dat, cols, extra_levels = character()) {
  # Spacer column ("") becomes a blank x position between domain blocks.
  x_levels <- unname(if_else(cols == "", " ", domain_labels[cols]))

  dat <- dat %>%
    filter(column %in% cols) %>%
    mutate(
      column = factor(unname(domain_labels[column]), levels = x_levels),
      row    = fct_rev(fct_inorder(report_id))
    )

  # Legend: levels present in the data, plus any level the tool offers but no
  # effect received (e.g. Critical in ROBINS-I), in the factor's order.
  used_levels <- intersect(levels(dat$judgement),
                           union(levels(droplevels(dat$judgement)), extra_levels))

  ggplot(dat, aes(x = column, y = row, fill = judgement)) +
    geom_tile(colour = "white", linewidth = 0.8, show.legend = TRUE) +
    facet_grid(domain ~ ., scales = "free_y", space = "free_y",
               labeller = label_wrap_gen(18)) +
    scale_x_discrete(drop = FALSE) +
    scale_fill_manual(values = judgement_colours, breaks = used_levels,
                      limits = used_levels, name = "Judgement") +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 10) +
    theme(
      axis.text.x      = element_text(angle = 45, hjust = 1, vjust = 1,
                                      size = 8, lineheight = 0.9),
      axis.text.y      = element_text(size = 8),
      strip.text.y     = element_text(angle = 0, face = "bold", hjust = 0,
                                      size = 8),
      strip.placement  = "outside",
      panel.grid       = element_blank(),
      panel.spacing.y  = unit(0.6, "lines"),
      legend.position  = "bottom",
      plot.background  = element_rect(fill = "white", colour = NA)
    )
}

plots <- list(
  rob2   = list(data = filter(rob_long, tool == "RoB 2"),    cols = rob2_cols,
                extra = character()),
  robins = list(data = filter(rob_long, tool == "ROBINS-I"), cols = robins_cols,
                extra = "Critical")
) %>%
  keep(~ nrow(.x$data) > 0) %>%
  map(~ make_traffic_light(.x$data, .x$cols, .x$extra))

iwalk(plots, function(p, name) {
  n_rows <- n_distinct(p$data$report_id)
  file   <- file.path(out_dir, paste0("figure_rob_traffic_light_", name, ".png"))
  ggsave(file, p, width = 10, height = 2.8 + 0.24 * n_rows, dpi = 300,
         bg = "white", limitsize = FALSE)
  cat("Saved", file, "(", n_rows, "effects )\n")
})

# -----------------------------------------------------------------------------
# 3. Count table (effects per tool and overall judgement)
# -----------------------------------------------------------------------------
rob_counts <- rob_raw %>%
  mutate(tool = if_else(str_detect(bias_tool, "ROBINS"), "ROBINS-I", "RoB 2")) %>%
  count(tool, overall_risk, name = "n_effects") %>%
  arrange(tool, overall_risk)

print(rob_counts)
write_csv(rob_counts, file.path(out_dir, "table_rob_counts.csv"))
