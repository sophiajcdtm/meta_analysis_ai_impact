# =============================================================================
# MAGENAI meta-analysis
# Differential effect of generative AI on the performance of lower- vs higher-
# skill workers: three-level random-effects meta-analysis of AI x skill
# interaction effects.
#
# Input : one coding sheet, one row per effect size. The sheet holds only the
#         statistics as printed in the primary studies (coefficients, standard
#         errors, t, F, p, cell means / SDs / n). All conversions to a common
#         effect size are performed in this script (Sections 2 and 3).
# Output: console results; files written to the Plots folder:
#         figure_forest_main, forest_split_by_skill_measure, figure_funnel,
#         figure2_moderator_overview, figure2_moderator_short (each as .pdf
#         and .png), the data behind five of these figures (*_data.csv), and
#         the tables table1_descriptives, table_heterogeneity,
#         table_publication_bias, table_task_groups_prior_performance,
#         table_uwls_weights, table_robustness, table_rob_subgroups (.csv).
#
# Effect size: partial correlation r_p of the interaction term (Aloe &
# Thompson, 2013), pooled on Fisher's z with sampling variance 1/(df - 1)
# (van Aert, 2023). Positive values = AI benefits the lower-skill group more.
#
# Required packages: tidyverse (dplyr, purrr, readr, stringr, ggplot2),
#                    readxl, metafor, clubSandwich
# =============================================================================

library(tidyverse)
library(readxl)
library(metafor)
library(clubSandwich)

# -----------------------------------------------------------------------------
# 0. Settings
# -----------------------------------------------------------------------------
# Coding sheet (.csv or .xlsx). When re-exporting, a file name without spaces
# (e.g. "magenai_coding_sheet.csv") is friendlier; both work here.
path  <- "../Data/magenai_coding_sheet.csv"
out_dir <- "../Plots"   # figures and tables are written here
dir.create(out_dir, showWarnings = FALSE)

# Colours (Okabe-Ito, colour-blind safe, no red/green pair). Forest plot rows
# are coloured by the sign of the estimate: positive = AI narrows the skill
# gap, negative = AI widens it. The pooled result is drawn in black. The
# moderator figures use the same two colours for rows whose 95% CI excludes 0
# and grey for rows whose 95% CI includes 0. The funnel plot uses one dark navy.
SIG_COLS <- c("AI narrows the gap" = "#0072B2",   # blue
              "AI widens the gap"  = "#D55E00")   # vermilion
NS_COL   <- "#8C8C8C"                             # grey, 95% CI includes 0
MOD_COL  <- "#1B3A5C"                             # dark navy
sig_class <- function(r) {
  factor(if_else(r >= 0, names(SIG_COLS)[1], names(SIG_COLS)[2]), levels = names(SIG_COLS))
}

# Figures are written twice, as PDF (vector, Helvetica embedded) and as PNG
# (300 dpi). cairo_pdf() is used where it loads; on a Mac without XQuartz it
# does not, and the Quartz PDF device takes over (it embeds the fonts too).
open_pdf <- function(file, width_cm, height_cm) {
  w <- width_cm / 2.54; h <- height_cm / 2.54
  n_before <- length(dev.list())
  ok <- tryCatch({ cairo_pdf(file, width = w, height = h); TRUE },
                 warning = function(cond) FALSE, error = function(cond) FALSE)
  if (!ok) {
    if (length(dev.list()) > n_before) dev.off()
    if (Sys.info()[["sysname"]] == "Darwin") quartz(type = "pdf", file = file, width = w, height = h)
    else pdf(file, width = w, height = h)
  }
  par(family = "Helvetica")
}
# Base-graphics figure: draw() is called once per device.
save_base_fig <- function(name, width_cm, height_cm, draw) {
  png(file.path(out_dir, str_c(name, ".png")), width = width_cm, height = height_cm,
      units = "cm", res = 300)
  par(family = "Helvetica"); draw(); invisible(dev.off())
  open_pdf(file.path(out_dir, str_c(name, ".pdf")), width_cm, height_cm)
  draw(); invisible(dev.off())
}
# ggplot figure.
save_gg_fig <- function(p, name, width_cm, height_cm) {
  ggsave(file.path(out_dir, str_c(name, ".png")), p, width = width_cm, height = height_cm,
         units = "cm", dpi = 300, bg = "white")
  open_pdf(file.path(out_dir, str_c(name, ".pdf")), width_cm, height_cm)
  print(p); invisible(dev.off())
}

# Display labels for figures and tables. The sheet values stay as they are;
# all renames happen here.
# Skill dimension: "Prior experience vs prior performance".
SKILL_LABS   <- c("experience" = "Prior experience", "prior performance" = "Prior performance")
OUTCOME_LABS <- c("quality" = "Quality", "quantity" = "Quantity", "speed" = "Speed")
# Every other level is shown in sentence case: first letter capitalised,
# plain capitalised words lowered, acronyms and names (RCT, AI, ChatGPT) kept.
sentence_case <- function(x) {
  map_chr(x, function(s) {
    if (is.na(s)) return(NA_character_)
    w <- str_split_1(s, " ")
    w <- if_else(str_detect(w, "^[A-Z][a-z]+$"), str_to_lower(w), w)
    w[1] <- str_c(str_to_upper(str_sub(w[1], 1, 1)), str_sub(w[1], 2))
    str_c(w, collapse = " ")
  })
}
display_level <- function(var, x) {
  x <- str_trim(as.character(x))
  switch(var,
         skill_operationalization = coalesce(unname(SKILL_LABS[x]), sentence_case(x)),
         outcome_type             = coalesce(unname(OUTCOME_LABS[x]), sentence_case(x)),
         extraction_route         = if_else(x == "p-value", x, sentence_case(x)),   # p is a symbol
         sentence_case(x))
}
sheet   <- "07_Coding Sheet"   # tab name, used only if path is an .xlsx workbook
df_rule <- "clusters"   # main analysis: "clusters"; sensitivity: "observations"

# The two sensitivity sets are coded in the sheet: exposure_effect = y marks
# effects whose treatment is group-level exposure to / availability of AI
# rather than individual AI access (intention-to-treat family); largest_study
# = y marks the largest studies by sample size (observational platform data).
# Both are kept in the main analysis and removed in one sensitivity run each.

# -----------------------------------------------------------------------------
# 1. Read the coding sheet
# -----------------------------------------------------------------------------
# Columns holding raw cell-level inputs for the conversion routes in Section 2.
# Naming convention: cell first, statistic last (ai_lowskill_m = mean of the
# AI condition in the lower-skill group).
raw_cols <- c("F_reported", "F_df1",
              "ai_lowskill_m",    "ai_lowskill_sd",    "ai_lowskill_n",
              "noai_lowskill_m",  "noai_lowskill_sd",  "noai_lowskill_n",
              "ai_highskill_m",   "ai_highskill_sd",   "ai_highskill_n",
              "noai_highskill_m", "noai_highskill_sd", "noai_highskill_n",
              "lowskill_t", "highskill_t")

# The coding sheet may still use the older statistic-first names
# (m_ai_lowskill, t_lowskill, ...). They are derived here by moving the
# statistic suffix to the front, and renamed to the new convention on import.
legacy_map <- set_names(raw_cols, str_replace(raw_cols, "^(.*)_(m|sd|n|t)$", "\\2_\\1"))
legacy_map <- legacy_map[names(legacy_map) != legacy_map]

raw <- if (str_detect(path, regex("\\.csv$", ignore_case = TRUE))) {
  read_csv(path, na = c("", "NA"), show_col_types = FALSE, name_repair = "minimal")
} else {
  read_excel(path, sheet = sheet)
}

# Column names are matched case-insensitively; legacy names are accepted.
canon  <- c(raw_cols, "Include")
lookup <- c(set_names(canon, str_to_lower(canon)),
            set_names(unname(legacy_map), str_to_lower(names(legacy_map))))
names(raw) <- coalesce(unname(lookup[str_to_lower(names(raw))]), names(raw))

raw <- raw %>%
  select(effect_id:p_sign, any_of(raw_cols), any_of("Include")) %>%
  filter(!is.na(effect_id), effect_id != "")

# Optional "Include" column: rows marked n / no are excluded.
if ("Include" %in% names(raw)) {
  raw <- raw %>%
    filter(!str_to_lower(str_trim(coalesce(as.character(Include), ""))) %in% c("n", "no"))
}

# Raw columns absent from the sheet are added as empty; likewise the subgroup
# columns that the conversion routes in Section 2 fill in.
subgroup_cols <- c("coef_lowskill", "se_lowskill", "coef_highskill", "se_highskill")
raw[setdiff(c(raw_cols, subgroup_cols), names(raw))] <- NA_real_

# Import checks: numeric storage, unique IDs, admissible ranges, available df.
# (read_csv parses types on import: a stats column contaminated with text
# arrives as character and is caught here.)
num_cols <- intersect(c("t_reported", "coef", "se", "ci_lower", "ci_upper", "p_reported",
                        "coef_lowskill", "se_lowskill", "coef_highskill", "se_highskill",
                        "n_people", "n_clusters", "n_observations", "p_total", "df_manual",
                        "p_sign", raw_cols), names(raw))
# Entirely empty columns arrive from read_csv as logical; treat them as numeric.
raw <- raw %>%
  mutate(across(any_of(num_cols), ~ if (is.logical(.x) && all(is.na(.x))) as.numeric(.x) else .x))
bad_type <- num_cols %>% discard(~ is.numeric(raw[[.x]]))
if (length(bad_type) > 0) stop("Non-numeric stats columns: ", str_c(bad_type, collapse = ", "))
stopifnot(!any(duplicated(raw$effect_id)))
if (any(raw$p_reported < 0 | raw$p_reported > 1, na.rm = TRUE)) warning("p_reported outside [0, 1]")
if (any(raw$se <= 0, na.rm = TRUE)) warning("non-positive SE")
no_df <- raw %>%
  filter(is.na(df_manual), is.na(n_clusters), is.na(n_observations) | is.na(p_total)) %>%
  pull(effect_id)
if (length(no_df) > 0) warning("No degrees of freedom available, rows will be dropped: ",
                               str_c(no_df, collapse = ", "))
cat("Rows read:", nrow(raw), "\n")

# -----------------------------------------------------------------------------
# 2. Conversion routes from printed statistics
# -----------------------------------------------------------------------------
# Route A: ANOVA interaction F with one numerator df -> signed t.
#          F(1, df) = t(df)^2, hence t = sign * sqrt(F). The sign comes from
#          p_sign (+1 / -1; 0 if the interaction is exactly zero). Effects whose
#          direction is not reported keep an empty p_sign and are not used.
fill_t_from_F <- function(d) {
  from_f <- !is.na(d$F_reported) & is.na(d$t_reported)
  stopifnot(all(d$F_df1[from_f] == 1, na.rm = TRUE))
  d %>% mutate(t_reported = if_else(!is.na(F_reported) & is.na(t_reported),
                                    as.numeric(p_sign) * sqrt(F_reported), t_reported))
}

# Route C: group means with and without AI plus the printed t-test of that
#          difference (paired or independent) -> group effect and standard
#          error, SE = |mean difference| / |t|.
fill_subgroups_from_t <- function(d) {
  use <- !is.na(d$lowskill_t) & !is.na(d$highskill_t) & is.na(d$coef_lowskill)
  stopifnot(all(d$lowskill_t[use] != 0), all(d$highskill_t[use] != 0))
  d %>%
    mutate(route_c        = use,
           coef_lowskill  = if_else(route_c, ai_lowskill_m - noai_lowskill_m, coef_lowskill),
           se_lowskill    = if_else(route_c, abs(coef_lowskill) / abs(lowskill_t), se_lowskill),
           coef_highskill = if_else(route_c, ai_highskill_m - noai_highskill_m, coef_highskill),
           se_highskill   = if_else(route_c, abs(coef_highskill) / abs(highskill_t), se_highskill)) %>%
    select(-route_c)
}

# Route B: group means, SDs and n for independent AI / no-AI conditions
#          -> group effect and Welch standard error. Used only when no
#          within-group t is available (Route C takes precedence).
fill_subgroups_from_cells <- function(d) {
  d %>%
    mutate(route_b        = !is.na(ai_lowskill_m) & is.na(coef_lowskill),
           coef_lowskill  = if_else(route_b, ai_lowskill_m - noai_lowskill_m, coef_lowskill),
           se_lowskill    = if_else(route_b,
                                    sqrt(ai_lowskill_sd^2 / ai_lowskill_n +
                                         noai_lowskill_sd^2 / noai_lowskill_n), se_lowskill),
           coef_highskill = if_else(route_b, ai_highskill_m - noai_highskill_m, coef_highskill),
           se_highskill   = if_else(route_b,
                                    sqrt(ai_highskill_sd^2 / ai_highskill_n +
                                         noai_highskill_sd^2 / noai_highskill_n), se_highskill)) %>%
    select(-route_b)
}

raw <- raw %>%
  fill_t_from_F() %>%
  fill_subgroups_from_t() %>%
  fill_subgroups_from_cells()

# -----------------------------------------------------------------------------
# 3. Effect sizes
# -----------------------------------------------------------------------------
# Priority for the t-statistic: reported t > coefficient / SE (SE recovered
# from a 95% CI if needed) > contrast of subgroup effects > reported p-value
# (inverse t-distribution with the study's df; normal approximation if no df).
compute_effects <- function(raw, df_rule = "clusters") {
  raw %>% mutate(
    se_used = case_when(
      !is.na(se)                          ~ as.numeric(se),
      !is.na(ci_lower) & !is.na(ci_upper) ~ (ci_upper - ci_lower) / 3.92,
      TRUE                                ~ NA_real_),
    # Degrees of freedom: as reported; otherwise from the number of independent
    # units (clusters) or from observations minus model parameters.
    df_clusters = if_else(!is.na(n_clusters), n_clusters - 1, NA_real_),
    df_obs      = if_else(!is.na(n_observations) & !is.na(p_total),
                          n_observations - p_total - 1, NA_real_),
    df_used = case_when(
      !is.na(df_manual)     ~ as.numeric(df_manual),
      df_rule == "clusters" ~ coalesce(df_clusters, df_obs),
      TRUE                  ~ coalesce(df_obs, df_clusters)),
    t_used = case_when(
      !is.na(t_reported)                            ~ as.numeric(t_reported),
      !is.na(coef) & !is.na(se_used) & se_used != 0 ~ coef / se_used,
      !is.na(coef_lowskill) & !is.na(se_lowskill) &
        !is.na(coef_highskill) & !is.na(se_highskill)
        ~ (coef_lowskill - coef_highskill) / sqrt(se_lowskill^2 + se_highskill^2),
      !is.na(p_reported) & !is.na(p_sign) & !is.na(df_used)
        ~ p_sign * qt(1 - p_reported / 2, df = df_used),
      !is.na(p_reported) & !is.na(p_sign)
        ~ p_sign * qnorm(1 - p_reported / 2),
      TRUE                                          ~ NA_real_),
    # Sign harmonisation: positive = AI helps the lower-skill group more.
    sign_multiplier = if_else(
      is.na(outcome_direction) | is.na(moderator_coded_1) | is.na(treatment_direction),
      NA_real_,
      if_else(outcome_direction   == "lower_better", -1, 1) *
      if_else(moderator_coded_1   == "high_skill",   -1, 1) *
      if_else(treatment_direction == "ai_removal",   -1, 1)),
    # Partial correlation, Fisher's z and its sampling variance.
    r_p          = if_else(!is.na(t_used) & !is.na(df_used) & df_used > 0,
                           t_used / sqrt(t_used^2 + df_used), NA_real_),
    r_harmonised = r_p * sign_multiplier,
    z_fisher     = atanh(r_harmonised),
    var_z        = if_else(df_used > 1, 1 / (df_used - 1), NA_real_)
  )
}

d <- compute_effects(raw, df_rule) %>%
  filter(!is.na(z_fisher), !is.na(var_z))
cat("Usable effects:", nrow(d), "from", n_distinct(d$study_id), "studies\n")

# -----------------------------------------------------------------------------
# 4. Analysis sets and descriptives
# -----------------------------------------------------------------------------
d <- d %>% mutate(
  set_full   = TRUE,
  set_noitt  = coalesce(str_trim(exposure_effect), "n") != "y",
  set_experi = !str_detect(str_to_lower(coalesce(design, "")), "observational"),
  design_group = str_trim(str_remove(design, "\\s*\\(.*$")),
  # Publication year (not the year the experiment ran), taken from authors_year,
  # e.g. "Noy & Zhang (2023)"; pub_year_lab is the text version for the figure.
  pub_year     = as.integer(str_match(authors_year, "\\((\\d{4})\\)")[, 2]),
  pub_year_lab = as.character(pub_year))
d_full <- d %>% filter(set_full)

cat("\n--- DESCRIPTIVES ---\n")
# Total N counts each study once (largest n_people of its effects), so studies
# whose effects come from different task samples are not added up several times.
cat("Studies:", n_distinct(d$study_id), "| Effect sizes:", nrow(d),
    "| Total N:", d %>% group_by(study_id) %>% summarise(n = max(n_people, na.rm = TRUE)) %>%
      pull(n) %>% sum(), "\n")
# Study design is counted by its cleaned group (design_group: RCT, field
# experiment, lab, observational), not by the full sheet entry with its notes.
tab1_vars <- intersect(c("design_group", "setting", "domain", "outcome_type", "skill_type",
                         "skill_operationalization", "publication_status", "bias_assessment",
                         "skill_pretreatment", "extraction_route"),
                       names(d))
tab1 <- tab1_vars %>%
  map_dfr(~ d %>%
            group_by(level = .data[[.x]]) %>%
            summarise(k_effects = n(), k_studies = n_distinct(study_id), .groups = "drop") %>%
            mutate(variable = .x, .before = 1)) %>%
  # skill dimension shown as "Prior experience" / "Prior performance"
  mutate(level = if_else(variable == "skill_operationalization",
                         display_level("skill_operationalization", level), level),
         variable = if_else(variable == "design_group", "design", variable))
print(tab1, n = 100)
write_csv(tab1, file.path(out_dir, "table1_descriptives.csv"))

# -----------------------------------------------------------------------------
# 5. Main model
# -----------------------------------------------------------------------------
# Three-level random-effects model, effects nested in studies (Cheung, 2014),
# REML estimation, cluster-robust (CR2) standard errors. The p value and the
# 95% interval of a pooled estimate use the same rule: CR2 standard error with
# Satterthwaite degrees of freedom (coef_test and conf_int), back-transformed to r.
cr2_ci <- function(m, level = 0.95) {
  ci <- conf_int(m, vcov = "CR2", level = level)
  transf.ztor(c(ci$CI_L[1], ci$CI_U[1]))
}
fit_one <- function(dat, label) {
  m <- rma.mv(yi = z_fisher, V = var_z, random = ~ 1 | study_id / effect_id,
              data = dat, method = "REML")
  rob <- coef_test(m, vcov = "CR2")
  r  <- transf.ztor(coef(m))
  ci <- cr2_ci(m)
  cat(sprintf("\n== %s ==  k = %d, studies = %d\n", label, nrow(dat), n_distinct(dat$study_id)))
  cat(sprintf("pooled r = %.3f  [%.3f, %.3f]   (CR2 p = %.3f)\n", r, ci[1], ci[2], rob$p_Satt))
  cat(sprintf("sigma2 between-study = %.4f | within-study = %.4f\n", m$sigma2[1], m$sigma2[2]))
  invisible(m)
}
m_full  <- fit_one(d %>% filter(set_full),   "FULL SET")
m_noitt <- fit_one(d %>% filter(set_noitt),  "WITHOUT ITT / EXPOSURE EFFECTS")
m_exp   <- fit_one(d %>% filter(set_experi), "EXPERIMENTS ONLY")

# Heterogeneity: multilevel I2 (Cheung, 2014) and 95% prediction interval.
i2_ml <- function(m) {
  W <- diag(1 / m$vi)
  X <- model.matrix(m)
  P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
  denom <- sum(m$sigma2) + (m$k - m$p) / sum(diag(P))
  c(I2_total         = 100 * sum(m$sigma2) / denom,
    I2_between_study = 100 * m$sigma2[1]  / denom,
    I2_within_study  = 100 * m$sigma2[2]  / denom)
}
cat("\n--- HETEROGENEITY ---\n")
list("FULL SET" = m_full, "NO-ITT" = m_noitt, "EXPERIMENTS" = m_exp) %>%
  iwalk(function(m, nm) {
    i2 <- i2_ml(m)
    cat(nm, ": ", str_c(sprintf("%s = %.1f%%", names(i2), i2), collapse = ", "), "\n", sep = "")
  })
pr <- predict(m_full, transf = transf.ztor)
cat(sprintf("95%% prediction interval (full set, r scale): [%.3f, %.3f]\n", pr$pi.lb, pr$pi.ub))
# Main model heterogeneity saved as a table: I2 in percent (one decimal), the
# two variance components and the 95% prediction interval (r, three decimals).
het_tbl <- tibble(model = "main model (full set)",
                  I2_total         = round(i2_ml(m_full)[["I2_total"]], 1),
                  I2_between_study = round(i2_ml(m_full)[["I2_between_study"]], 1),
                  I2_within_study  = round(i2_ml(m_full)[["I2_within_study"]], 1),
                  sigma2_between_study = m_full$sigma2[1],
                  sigma2_within_study  = m_full$sigma2[2],
                  pi95_lb = round(pr$pi.lb, 3),
                  pi95_ub = round(pr$pi.ub, 3))
write_csv(het_tbl, file.path(out_dir, "table_heterogeneity.csv"))

# Weight distribution.
weight_tbl <- d_full %>%
  mutate(weight_pct = round(as.numeric(weights(m_full, type = "rowsum")), 1)) %>%
  transmute(effect_id, study_id, weight_pct, r_harmonised = round(r_harmonised, 3)) %>%
  arrange(desc(weight_pct))
cat("\n--- WEIGHTS (top 10) ---\n")
print(weight_tbl %>% slice_head(n = 10))

# -----------------------------------------------------------------------------
# 6. Sensitivity analyses
# -----------------------------------------------------------------------------
# 6a. Degrees-of-freedom rule (clusters vs observations).
d_alt <- compute_effects(raw, "observations") %>% filter(!is.na(z_fisher), !is.na(var_z))
m_alt <- rma.mv(yi = z_fisher, V = var_z, random = ~ 1 | study_id / effect_id,
                data = d_alt, method = "REML")
cat(sprintf("\ndf rule: pooled r (clusters) = %.3f vs (observations) = %.3f\n",
            transf.ztor(coef(m_full)), transf.ztor(coef(m_alt))))

# 6b. Leave-one-study-out.
loo <- d_full %>%
  distinct(study_id) %>% pull(study_id) %>% set_names() %>%
  map_dbl(~ transf.ztor(coef(
    rma.mv(yi = z_fisher, V = var_z, random = ~ 1 | study_id / effect_id,
           data = d_full %>% filter(study_id != .x), method = "REML"))))
cat("\nLeave-one-study-out pooled r: min", round(min(loo), 3), "max", round(max(loo), 3), "\n")
print(sort(round(loo, 3)))

# 6c. Outlier and influence diagnostics (Viechtbauer & Cheung, 2010):
#     |standardised residual| > 3 or Cook's distance > 4/k (thresholds as in
#     Vaccaro, Almaatouq & Malone, 2024).
rs <- rstandard(m_full)
cd <- cooks.distance(m_full, progbar = FALSE)
diag_tbl <- tibble(effect_id = d_full$effect_id, resid_z = round(rs$z, 2),
                   cooks = round(cd, 4), flagged = abs(rs$z) > 3 | cd > 4 / m_full$k)
cat("\n--- OUTLIER / INFLUENCE DIAGNOSTICS ---\n")
print(diag_tbl %>% arrange(desc(abs(resid_z))) %>% slice_head(n = 10))
flagged_ids <- diag_tbl %>% filter(flagged) %>% pull(effect_id)
if (length(flagged_ids) > 0) {
  m_clean <- rma.mv(yi = z_fisher, V = var_z, random = ~ 1 | study_id / effect_id,
                    data = d_full %>% filter(!effect_id %in% flagged_ids), method = "REML")
  cat(sprintf("Flagged: %s | pooled r without them: %.3f\n",
              str_c(flagged_ids, collapse = ", "), transf.ztor(coef(m_clean))))
} else cat("No effects flagged\n")

# 6d. Largest studies excluded (largest_study = y in the sheet).
m_nolarge <- fit_one(d_full %>% filter(coalesce(str_trim(largest_study), "n") != "y"),
                     "WITHOUT THE LARGEST STUDIES")

# 6e. Conventional two-level model on study-aggregated effects (one estimate
#     per study, assumed within-study correlation 0.5), as a check on the
#     three-level specification of the main model (Cheung, 2014).
dat_esc <- escalc(measure = "GEN", yi = z_fisher, vi = var_z, data = d_full)
agg     <- aggregate(dat_esc, cluster = study_id, rho = 0.5)
m_agg   <- rma(yi, vi, data = agg, method = "REML", slab = agg$study_id)
cat(sprintf("\nTwo-level model on %d study-aggregated effects: pooled r = %.3f [%.3f, %.3f]\n",
            m_agg$k, transf.ztor(coef(m_agg)), transf.ztor(m_agg$ci.lb), transf.ztor(m_agg$ci.ub)))

# -----------------------------------------------------------------------------
# 7. Forest plot
# -----------------------------------------------------------------------------
# Study weights are printed in a separate column between the labels and the
# plot; effect sizes with 95% CI on the right. Largest effect at the top.
# forest() lays out the text columns; the intervals are drawn by hand, as in
# the moderator figure: a thin line for the 95% CI, a thick half-transparent
# bar for the 90% CI, both in the row colour (sign of the estimate), and a
# short tick at the estimate (layout after Sebastian Maier's forest plot,
# SM2982/MetaanalysisGenAICoding). The pooled result is a dashed black line
# with a light band for its 95% CI (CR2). Title, the meaning of the two line
# widths and of the axis go into the caption. Axis limits follow the data.
# Science size: 18.4 cm wide (three columns), Helvetica, 7 pt rows, 8 pt axis.
w_pct <- as.numeric(weights(m_full, type = "rowsum"))
slabs <- d_full$effect_id   # short labels; the study names are in the descriptives table
fp <- d_full %>%
  transmute(effect_id, study = authors_year,
            r    = transf.ztor(z_fisher),
            lb   = transf.ztor(z_fisher - qnorm(.975) * sqrt(var_z)),
            ub   = transf.ztor(z_fisher + qnorm(.975) * sqrt(var_z)),
            lb90 = transf.ztor(z_fisher - qnorm(.95) * sqrt(var_z)),
            ub90 = transf.ztor(z_fisher + qnorm(.95) * sqrt(var_z)),
            sig  = sig_class(r),
            y    = n() + 1 - rank(-z_fisher, ties.method = "first"))   # row on the plot
row_col   <- SIG_COLS[as.character(fp$sig)]
pooled_r  <- transf.ztor(coef(m_full)[[1]])
pooled_ci <- cr2_ci(m_full)
k_full    <- m_full$k
alim <- range(c(fp$lb, fp$ub)) + c(-0.02, 0.02)   # axis limits from the data
aw   <- diff(alim)
at_x <- pretty(alim); at_x <- at_x[at_x >= alim[1] & at_x <= alim[2]]
draw_forest <- function() {
  # top = 7 leaves four empty rows above the header for the direction arrow.
  forest(m_full, slab = slabs, transf = transf.ztor, order = -d_full$z_fisher,
         ilab = sprintf("%.1f%%", w_pct), ilab.xpos = alim[1] - 0.15 * aw, ilab.pos = 2,
         xlim = c(alim[1] - 0.95 * aw, alim[2] + 0.6 * aw), alim = alim, at = at_x,
         header = c("Effect", "r [95% CI]"), xlab = "", refline = 0,
         cex = 7 / 12, cex.axis = 8 / 12, addfit = FALSE, colout = NA, psize = 0, top = 7)
  mtext("Partial correlation (r)", side = 1, line = 2.2, at = mean(alim), cex = 8 / 12)
  text(alim[1] - 0.15 * aw, k_full + 2, "Weight", pos = 2, cex = 7 / 12, font = 2)
  # Pooled result: band, dashed line and a label in the header row, all black.
  rect(pooled_ci[1], 0.4, pooled_ci[2], k_full + 0.6, col = adjustcolor("#000000", 0.10), border = NA)
  segments(pooled_r, 0.4, pooled_r, k_full + 0.6, lty = "dashed", col = "#000000", lwd = 1)
  pooled_lab <- sprintf("Pooled r = %.3f [%.3f, %.3f]", pooled_r, pooled_ci[1], pooled_ci[2])
  lab_w <- strwidth(pooled_lab, cex = 8 / 12, font = 2) / 2 + 0.03
  rect(pooled_r - lab_w, k_full + 1.4, pooled_r + lab_w, k_full + 2.6, col = "white",
       border = "#000000", lwd = 0.6)
  text(pooled_r, k_full + 2, pooled_lab, cex = 8 / 12, font = 2, col = "#000000")
  # Direction arrow above the header row, labels in the two row colours.
  arrows(alim[1], k_full + 4, alim[2], k_full + 4, code = 3, length = 0.07, lwd = 1,
         col = "#000000", xpd = NA)
  text(alim[1] + 0.25 * aw, k_full + 5, "AI widens the gap", cex = 8 / 12, font = 2,
       col = SIG_COLS[["AI widens the gap"]], xpd = NA)
  text(alim[1] + 0.75 * aw, k_full + 5, "AI narrows the gap", cex = 8 / 12, font = 2,
       col = SIG_COLS[["AI narrows the gap"]], xpd = NA)
  # Study rows: 95% CI thin, 90% CI thick and half-transparent, tick at the estimate.
  segments(fp$lb, fp$y, fp$ub, fp$y, lwd = 1, lend = "butt", col = row_col)
  segments(fp$lb90, fp$y, fp$ub90, fp$y, lwd = 4, lend = "butt", col = adjustcolor(row_col, 0.5))
  segments(fp$r, fp$y - 0.33, fp$r, fp$y + 0.33, lwd = 1.5, lend = "butt", col = row_col)
  legend(x = alim[1] - 0.95 * aw, y = -0.3, legend = names(SIG_COLS), col = SIG_COLS, pch = 15,
         bty = "n", cex = 7 / 12, pt.cex = 1, xpd = NA, horiz = TRUE)
}
save_base_fig("figure_forest_main", 18.4, 24, draw_forest)

# -----------------------------------------------------------------------------
# 7b. Forest plot split by skill measure (preregistered moderator 1)
# -----------------------------------------------------------------------------
# Two panels side by side with the design of the main forest plot: the effects
# whose skill measure is prior performance on the left, prior experience on the
# right. Rows are labelled "effect_id (task group)" and sorted by r within the
# panel; both panels share the axis range. The pooled row of each panel is a
# three-level model fitted on that subgroup alone. Because each panel is a
# subgroup, its pooled box and band use the model-based interval, the same rule
# as the subgroup rows of the moderator figures (fit_subgroup). The main forest
# plot, which shows the pooled model, uses the CR2 Satterthwaite interval instead.
# The split follows the preregistered moderator 1 (worker characteristic
# operationalisation: prior performance vs experience).
skill_panels <- c("prior performance" = "Skill = prior performance (test, grade, past output)",
                  "experience"        = "Skill = experience (years, tenure, novice vs professional)")
fit_three_level <- function(dat) {
  rma.mv(yi = z_fisher, V = var_z, random = ~ 1 | study_id / effect_id,
         data = dat, method = "REML")
}
forest_rows <- function(dat) {
  dat %>%
    transmute(effect_id,
              r    = transf.ztor(z_fisher),
              lb   = transf.ztor(z_fisher - qnorm(.975) * sqrt(var_z)),
              ub   = transf.ztor(z_fisher + qnorm(.975) * sqrt(var_z)),
              lb90 = transf.ztor(z_fisher - qnorm(.95) * sqrt(var_z)),
              ub90 = transf.ztor(z_fisher + qnorm(.95) * sqrt(var_z)),
              sig  = sig_class(r),
              y    = n() + 1 - rank(-z_fisher, ties.method = "first"))
}
# One panel, drawn with the same primitives as the main forest plot. The pooled
# label sits at the bottom of the panel; the legend is drawn once, on the left.
draw_forest_panel <- function(dat, m, heading, alim, at_x, show_legend = FALSE) {
  rows <- forest_rows(dat)
  aw   <- diff(alim); k <- m$k
  xlim <- c(alim[1] - 1.4 * aw, alim[2] + 0.6 * aw)   # room for "effect (task group)" labels
  par(mar = c(4, 1, 0.5, 1))
  w    <- as.numeric(weights(m, type = "rowsum"))
  col  <- SIG_COLS[as.character(rows$sig)]
  pr   <- transf.ztor(coef(m)[[1]])
  pci  <- transf.ztor(c(summary(m)$ci.lb, summary(m)$ci.ub))   # model-based, subgroup rule
  # Row label: effect id with the task group from the sheet, or the effect id
  # alone when the sheet has no task_groups column.
  if ("task_groups" %in% names(dat)) {
    task_lab <- dat$task_groups; lab_head <- "Effect (task group)"
  } else {
    task_lab <- NA_character_; lab_head <- "Effect"
  }
  slab <- if_else(is.na(task_lab), dat$effect_id, sprintf("%s (%s)", dat$effect_id, task_lab))
  forest(m, slab = slab, transf = transf.ztor,
         order = -dat$z_fisher, ilab = sprintf("%.1f%%", w), ilab.xpos = alim[1] - 0.15 * aw,
         ilab.pos = 2, xlim = xlim, alim = alim, at = at_x, ylim = c(-4.2, k + 8),
         header = c(lab_head, "r [95% CI]"), xlab = "", refline = NA,
         cex = 7 / 12, cex.axis = 8 / 12, addfit = FALSE, colout = NA, psize = 0, top = 8)
  mtext("Partial correlation (r)", side = 1, line = 2.2, at = mean(alim), cex = 8 / 12)
  text(alim[1] - 0.15 * aw, k + 2, "Weight", pos = 2, cex = 7 / 12, font = 2)
  text(mean(xlim), k + 7, heading, cex = 8 / 12, font = 2, xpd = NA)
  # Zero line only across the rows, so it does not cross the label box below.
  segments(0, 0.4, 0, k + 0.6, lty = "dotted", col = "#000000")
  # Pooled result of this panel: band and dashed line, label box at the bottom.
  rect(pci[1], 0.4, pci[2], k + 0.6, col = adjustcolor("#000000", 0.10), border = NA)
  segments(pr, 0.4, pr, k + 0.6, lty = "dashed", col = "#000000", lwd = 1)
  pooled_lab <- sprintf("Pooled r = %.3f [%.3f, %.3f]\nk = %d effects, %d studies",
                        pr, pci[1], pci[2], k, m$s.nlevels[1])
  lab_w <- strwidth("Pooled r = 0.000 [0.000, 0.000]", cex = 8 / 12, font = 2) / 2 + 0.04
  rect(pr - lab_w, -3.1, pr + lab_w, -0.3, col = "white", border = "#000000", lwd = 0.6, xpd = NA)
  text(pr, -1.7, pooled_lab, cex = 8 / 12, font = 2, col = "#000000", xpd = NA)
  # Direction arrow above the header row, labels in the two row colours.
  arrows(alim[1], k + 4, alim[2], k + 4, code = 3, length = 0.07, lwd = 1, col = "#000000", xpd = NA)
  text(mean(alim) - 0.03 * aw, k + 5, "AI widens the gap", adj = 1, cex = 8 / 12, font = 2,
       col = SIG_COLS[["AI widens the gap"]], xpd = NA)
  text(mean(alim) + 0.03 * aw, k + 5, "AI narrows the gap", adj = 0, cex = 8 / 12, font = 2,
       col = SIG_COLS[["AI narrows the gap"]], xpd = NA)
  # Study rows: 95% CI thin, 90% CI thick and half-transparent, tick at the estimate.
  segments(rows$lb, rows$y, rows$ub, rows$y, lwd = 1, lend = "butt", col = col)
  segments(rows$lb90, rows$y, rows$ub90, rows$y, lwd = 4, lend = "butt", col = adjustcolor(col, 0.5))
  segments(rows$r, rows$y - 0.33, rows$r, rows$y + 0.33, lwd = 1.5, lend = "butt", col = col)
  if (show_legend)
    legend(x = xlim[1], y = -4.6, legend = names(SIG_COLS), col = SIG_COLS, pch = 15,
           bty = "n", cex = 7 / 12, pt.cex = 1, xpd = NA, horiz = TRUE)
  invisible(c(r = pr, lb = pci[1], ub = pci[2], k = k, studies = m$s.nlevels[1]))
}
split_dat <- map(names(skill_panels), ~ d_full %>% filter(skill_operationalization == .x)) %>%
  set_names(names(skill_panels))
split_m   <- map(split_dat, fit_three_level)
split_alim <- range(map(split_dat, ~ { r <- forest_rows(.x); c(r$lb, r$ub) }) %>% unlist()) + c(-0.02, 0.02)
split_at   <- pretty(split_alim); split_at <- split_at[split_at >= split_alim[1] & split_at <= split_alim[2]]
draw_forest_split <- function() {
  par(mfrow = c(1, 2), oma = c(1.5, 0, 0, 0))
  iwalk(skill_panels, function(heading, lv)
    draw_forest_panel(split_dat[[lv]], split_m[[lv]], heading, split_alim, split_at,
                      show_legend = lv == names(skill_panels)[1]))
  mtext("Thin line = 95% CI, thick line = 90% CI.",
        side = 1, outer = TRUE, line = 0.3, adj = 0, cex = 7 / 12)
}
save_base_fig("forest_split_by_skill_measure", 22, 15, draw_forest_split)
cat("\n--- FOREST PLOT SPLIT BY SKILL MEASURE (preregistered moderator 1) ---\n")
iwalk(split_m, function(m, lv) {
  ci <- cr2_ci(m); b <- coef(m)[[1]]; s <- summary(m)
  cat(sprintf("%-18s k = %2d, studies = %2d: r = %.3f [%.3f, %.3f] (CR2); [%.3f, %.3f] (model CI)\n",
              lv, m$k, m$s.nlevels[1], transf.ztor(b), ci[1], ci[2],
              transf.ztor(s$ci.lb), transf.ztor(s$ci.ub)))
})

# -----------------------------------------------------------------------------
# 8. Publication bias
# -----------------------------------------------------------------------------
# All tests on the Fisher-z scale (van Aert, 2023), study / effect nesting kept.
# Funnel plot: points in the navy of the moderator figures, no grey background,
# no gridlines; 12.1 cm wide (two columns).
draw_funnel <- function() {
  par(mar = c(4, 4, 1, 1))
  funnel(m_full, xlab = "Fisher's z", col = MOD_COL, pch = 19, cex = 0.7,
         back = "white", shade = adjustcolor(MOD_COL, 0.08), hlines = "white",
         colref = "#000000", colci = "#000000",   # reference and funnel lines in black
         cex.lab = 8 / 12, cex.axis = 8 / 12)
}
save_base_fig("figure_funnel", 12.1, 10, draw_funnel)

# 8a. Multilevel Egger test (sqrt of sampling variance as moderator, CR2
#     standard errors; Egger et al., 1997; Rodgers & Pustejovsky, 2021) and
#     rank correlation test.
m_egger <- rma.mv(yi = z_fisher, V = var_z, mods = ~ sqrt(var_z),
                  random = ~ 1 | study_id / effect_id, data = d_full, method = "REML")
cat("\n--- PUBLICATION BIAS ---\n")
egger_ct <- coef_test(m_egger, vcov = "CR2")
rank_t   <- ranktest(d_full$z_fisher, vi = d_full$var_z)
print(egger_ct)
print(rank_t)
# Both tests saved as a table: Egger slope on sqrt(sampling variance) with its
# CR2 standard error and p; Kendall's tau with its p.
bias_tbl <- tibble(
  test     = c("multilevel Egger test (slope on sqrt of sampling variance, CR2)",
               "rank correlation test (Kendall's tau)"),
  estimate = round(c(egger_ct$beta[2], rank_t$tau), 4),
  se       = c(round(egger_ct$SE[2], 4), NA_real_),
  p_value  = round(c(egger_ct$p_Satt[2], rank_t$pval), 3),
  note     = c("three-level model, study nesting kept",
               "treats the effect sizes as independent, study nesting not used"))
write_csv(bias_tbl, file.path(out_dir, "table_publication_bias.csv"))

# -----------------------------------------------------------------------------
# 9. Moderator analyses
# -----------------------------------------------------------------------------
# Subgroup estimates from three-level models per level (shown if >= 2 effects;
# confirmatory if >= 4 studies). Moderator tests are cluster-robust Wald tests.
d_full <- d_full %>%
  mutate(exposure = if_else(!set_noitt,
                            "Exposure / availability", "Individual AI access"),
         # "lab" is also a study design; label the setting levels unambiguously
         setting_label = if_else(is.na(setting), NA_character_, str_c(setting, " setting")))
# Block labels as shown in the figures (the column names stay).
MODS <- c("Study design"             = "design_group",
          # preregistered (moderator 1): prior performance vs experience
          "Skill measure"            = "skill_operationalization",
          "Publication status"       = "publication_status",
          "Setting"                  = "setting_label",
          "Domain"                   = "domain",
          # exploratory: three-level task split (analytical, creative, practical),
          # coded after looking at the results
          "Task type"                = "task_groups",
          # exploratory: task level (standard vs complex), coded after looking
          # at the results
          "Task level"               = "task_level",
          "Performance metric"       = "outcome_type",
          "Skill operationalisation" = "skill_type",
          "Extraction route"         = "extraction_route",
          "AI access vs exposure"    = "exposure",
          "AI comparison"            = "ai_comparison",
          # exploratory: chosen after looking at the results
          "Publication year"         = "pub_year_lab",
          # exploratory: release year of the model the paper names, coded after
          # looking at the results; "Mixed or not stated" is kept as its own level
          "Model release year"       = "model_release_year")
MODS <- MODS[MODS %in% names(d_full)]
# Exploratory moderators carry no suffix in the figures (the caption names
# them); the figure data tables carry an exploratory column instead.
# Preregistered are study design, performance metric, skill measure (prior
# performance vs experience), extraction route and publication status; every
# other block is exploratory.
EXPLORATORY <- c("Setting", "Domain", "Skill operationalisation", "AI access vs exposure",
                 "AI comparison", "Task type", "Task level", "Publication year",
                 "Model release year")
# Level order in a block: model release year in time order, everything else alphabetical.
level_order <- function(var, x) {
  u <- unique(na.omit(x))
  if (var == "model_release_year")
    return(u[order(match(u, c("2021 or earlier", "2022", "2023", "2024", "2025", "Mixed or not stated")))])
  str_sort(u, locale = "en")
}

fit_subgroup <- function(dat) {
  fit <- function(...) {
    tryCatch(rma.mv(yi = z_fisher, V = var_z, random = ~ 1 | study_id / effect_id,
                    data = dat, method = "REML", ...), error = function(e) NULL)
  }
  m <- fit()
  # The default optimizer (nlminb) can fail to converge in small subgroups whose
  # variance components are estimated at zero; retry those with BFGS.
  if (is.null(m)) m <- fit(control = list(optimizer = "optim", optmethod = "BFGS"))
  if (is.null(m)) return(NULL)
  s <- summary(m)
  b <- coef(m)[[1]]
  c(r = transf.ztor(b), lb = transf.ztor(s$ci.lb), ub = transf.ztor(s$ci.ub),
    lb90 = transf.ztor(b - qnorm(.95) * s$se), ub90 = transf.ztor(b + qnorm(.95) * s$se))
}
mod_test_p <- function(dat, var) {
  dat$x <- factor(dat[[var]])
  if (nlevels(dat$x) < 2) return(NA)
  m <- tryCatch(rma.mv(yi = z_fisher, V = var_z, mods = ~ x,
                       random = ~ 1 | study_id / effect_id, data = dat, method = "REML"),
                error = function(e) NULL)
  if (is.null(m)) return(NA)
  wt <- tryCatch(Wald_test(m, constraints = constrain_zero(2:m$p), vcov = "CR2"),
                 error = function(e) NULL)
  if (is.null(wt)) return(NA)
  wt$p_val
}

# One block per moderator: a header row (with the robust moderator test) and
# one row per level with >= 2 effects.
subgroup_block <- function(var, label) {
  p <- mod_test_p(d_full, var)
  header <- tibble(
    block = label,
    level = str_c(label,
                  if (!is.na(p) && p < .05) " *" else "",
                  if (is.na(p)) "" else sprintf("  (moderator test p = %.3f)", p)),
    k_eff = NA_integer_, k_stud = NA_integer_,
    r = NA_real_, lb = NA_real_, ub = NA_real_, lb90 = NA_real_, ub90 = NA_real_,
    p_mod = p, is_header = TRUE)
  levels_tbl <- level_order(var, d_full[[var]]) %>%
    map_dfr(function(lev) {
      sub <- d_full %>% filter(.data[[var]] == lev)
      if (nrow(sub) < 2) return(tibble())
      est <- fit_subgroup(sub)
      if (is.null(est)) return(tibble())
      tibble(block = label, level = str_c("   ", display_level(var, lev)),
             k_eff = nrow(sub), k_stud = n_distinct(sub$study_id),
             r = est[["r"]], lb = est[["lb"]], ub = est[["ub"]],
             lb90 = est[["lb90"]], ub90 = est[["ub90"]], p_mod = p, is_header = FALSE)
    })
  bind_rows(header, levels_tbl)
}
mod_rows <- imap_dfr(MODS, subgroup_block)

# The two Overall rows repeat the pooled models of Section 5 (m_full, m_exp) with
# their CR2 Satterthwaite intervals (95% and 90%), as in table_robustness.csv.
# The subgroup rows keep the model-based intervals of fit_subgroup. The figure
# data files say which rule a row follows in the column interval_type.
overall_row <- function(m) {
  ci95 <- cr2_ci(m, 0.95); ci90 <- cr2_ci(m, 0.90)
  c(r = transf.ztor(coef(m)[[1]]), lb = ci95[1], ub = ci95[2], lb90 = ci90[1], ub90 = ci90[2])
}
overall     <- overall_row(m_full)
overall_exp <- overall_row(m_exp)
top <- tibble(
  block = "Overall", level = c("All effect sizes", "Experiments only"),
  k_eff = c(nrow(d_full), sum(d_full$set_experi)),
  k_stud = c(n_distinct(d_full$study_id), n_distinct(d_full$study_id[d_full$set_experi])),
  r = c(overall[["r"]], overall_exp[["r"]]), lb = c(overall[["lb"]], overall_exp[["lb"]]),
  ub = c(overall[["ub"]], overall_exp[["ub"]]),
  lb90 = c(overall[["lb90"]], overall_exp[["lb90"]]),
  ub90 = c(overall[["ub90"]], overall_exp[["ub90"]]), p_mod = NA_real_, is_header = FALSE)
fig2 <- bind_rows(
  tibble(block = "Overall", level = "Overall", k_eff = NA_integer_, k_stud = NA_integer_,
         r = NA_real_, lb = NA_real_, ub = NA_real_, lb90 = NA_real_, ub90 = NA_real_,
         p_mod = NA_real_, is_header = TRUE),
  top, mod_rows) %>%
  mutate(conf = !is_header & !is.na(k_stud) & k_stud >= 4,
         lab  = if_else(is_header, level,
                        sprintf("%s  (k=%d, studies=%d)", level, k_eff, k_stud)))
cat("\n--- MODERATOR OVERVIEW ---\n")
fig2 %>% filter(!is_header) %>%
  select(level, k_eff, k_stud, r, lb, ub, conf) %>% print(n = 100)

# Exploratory trend test: publication year as a number (0 = 2023), same random
# structure as the main model, CR2 standard errors. The slope is the change in
# the effect per publication year.
m_year   <- rma.mv(yi = z_fisher, V = var_z, mods = ~ I(pub_year - 2023),
                   random = ~ 1 | study_id / effect_id, data = d_full, method = "REML")
rob_year <- coef_test(m_year, vcov = "CR2")
b_year   <- coef(m_year)[[2]]
cat("\n--- PUBLICATION YEAR TREND (exploratory; publication year, not year of the experiment) ---\n")
d_full %>% group_by(pub_year) %>%
  summarise(k_eff = n(), k_stud = n_distinct(study_id), .groups = "drop") %>% print()
cat(sprintf("slope per year (r scale) = %.3f  [%.3f, %.3f]   (CR2 p = %.3f)\n",
            transf.ztor(b_year), transf.ztor(b_year - 1.96 * rob_year$SE[2]),
            transf.ztor(b_year + 1.96 * rob_year$SE[2]), rob_year$p_Satt[2]))
cat(sprintf("model-implied r in 2023 = %.3f, in 2026 = %.3f\n",
            transf.ztor(coef(m_year)[[1]]), transf.ztor(coef(m_year)[[1]] + 3 * b_year)))

# Two styles of the moderator figure.
# "overview" (supplement): rows whose 95% CI excludes 0 take the forest plot
#   colour of their direction (blue = AI narrows the gap, vermilion = AI widens
#   it), rows whose 95% CI includes 0 are grey; colour legend at the bottom; the
#   moderator test p stands in the block header, * marks p < .05.
# "short" (main text): rows are coloured by the sign of the point estimate
#   (blue = AI narrows the gap, red = AI widens it), no legend; the block header
#   carries the block name only; the moderator test P value (italic P, with
#   significance stars) stands at the right edge of the plot, outside the data
#   area, and a note below the axis explains the stars.
# Both: all points filled, the number of effects and studies in the row label,
# thin line = 95% CI, thick line = 90% CI, double arrow above the panel as in
# the forest plot, no title, no gridlines, Helvetica, 7 pt row labels, 8 pt axis
# text, axis limits from the data.
ROW_COLS   <- c(SIG_COLS, "95% CI includes 0" = NS_COL)
SHORT_COLS <- c("AI narrows the gap" = SIG_COLS[["AI narrows the gap"]],
                "AI widens the gap"  = "#D62728")   # red
row_class <- function(r, lb, ub) {
  case_when(is.na(r) ~ NA_character_,
            lb > 0    ~ names(SIG_COLS)[1],
            ub < 0    ~ names(SIG_COLS)[2],
            TRUE      ~ "95% CI includes 0")
}
# Moderator test P as a plotmath label: italic P, three decimals, significance
# stars (* P < .05, ** P < .01, *** P < .001).
p_stars <- function(p) case_when(p < .001 ~ " ***", p < .01 ~ " **", p < .05 ~ " *", TRUE ~ "")
p_label <- function(p) {
  if_else(p < 0.001, sprintf('italic(P) < "0.001%s"', p_stars(p)),
          sprintf('italic(P) == "%.3f%s"', p, p_stars(p)))
}
SIG_NOTE <- paste0('paste("Significance levels: * ", italic(P) < "0.05, ** ", ',
                   'italic(P) < "0.01, *** ", italic(P) < "0.001")')
plot_moderators <- function(dat, style = c("overview", "short")) {
  style <- match.arg(style)
  short <- style == "short"
  cols  <- if (short) SHORT_COLS else ROW_COLS
  dat   <- dat %>%
    mutate(row = factor(rev(seq_len(n()))),
           cls = if (short) as.character(sig_class(r)) else row_class(r, lb, ub),
           cls = factor(cls, levels = names(cols)),
           lab = if (short) if_else(is_header, block, lab) else lab)
  xlim <- range(c(dat$lb, dat$ub), na.rm = TRUE) + c(-0.02, 0.02)
  n    <- nrow(dat)
  # header rows of the short style: P value outside the panel, to the right
  hdr  <- dat %>% filter(is_header, !is.na(p_mod)) %>% mutate(plab = p_label(p_mod))
  g <- ggplot(dat, aes(y = row)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "#000000", linewidth = 0.3) +
    geom_linerange(aes(xmin = lb, xmax = ub, colour = cls), linewidth = 0.35, na.rm = TRUE) +
    geom_linerange(aes(xmin = lb90, xmax = ub90, colour = cls), linewidth = 1.2, na.rm = TRUE) +
    geom_point(aes(x = r, colour = cls), size = 1.8, na.rm = TRUE) +
    # direction arrow and labels above the top row, as in the forest plot
    annotate("segment", x = xlim[1], xend = xlim[2], y = n + 1.4, yend = n + 1.4,
             linewidth = 0.3, colour = "#000000",
             arrow = arrow(ends = "both", length = unit(0.15, "cm"))) +
    annotate("text", x = -0.01, y = n + 2.2, label = "AI widens the gap", hjust = 1,
             size = 8 / .pt, fontface = "bold", family = "Helvetica",
             colour = cols[["AI widens the gap"]]) +
    annotate("text", x = 0.01, y = n + 2.2, label = "AI narrows the gap", hjust = 0,
             size = 8 / .pt, fontface = "bold", family = "Helvetica",
             colour = cols[["AI narrows the gap"]]) +
    scale_colour_manual(values = cols, name = NULL, drop = TRUE, na.translate = FALSE,
                        labels = c("AI narrows the gap (95% CI excludes 0)",
                                   "AI widens the gap (95% CI excludes 0)",
                                   "95% CI includes 0")[seq_along(cols)] %>% set_names(names(cols))) +
    guides(colour = guide_legend(override.aes = list(shape = 15, size = 2.5, linewidth = 0))) +
    # oob_keep: the P value text of the short style sits outside the limits
    scale_x_continuous(limits = xlim, expand = expansion(mult = 0.01), oob = scales::oob_keep) +
    scale_y_discrete(labels = set_names(dat$lab, dat$row), expand = expansion(add = c(0.6, 2.9))) +
    coord_cartesian(clip = "off") +
    labs(x = "Partial correlation (r)", y = NULL) +
    theme_minimal(base_size = 8, base_family = "Helvetica") +
    theme(axis.text.y = element_text(hjust = 0, colour = "#000000", size = 7,
                                     face = ifelse(rev(dat$is_header), "bold", "plain")),
          axis.text.x = element_text(colour = "#000000", size = 8),
          axis.title.x = element_text(colour = "#000000", size = 8),
          panel.grid = element_blank(),
          legend.position = if (short) "none" else "bottom", legend.location = "plot",
          legend.text = element_text(size = 7),
          plot.background = element_rect(fill = "white", colour = NA))
  if (short) {
    g <- g +
      geom_text(data = hdr, aes(x = xlim[2] + 0.03 * diff(xlim), label = plab), hjust = 0,
                parse = TRUE, size = 7 / .pt, family = "Helvetica", colour = "#000000") +
      # note below the axis title, placed in grid units so the panel keeps its size
      annotation_custom(grid::textGrob(parse(text = SIG_NOTE), x = unit(0, "npc"),
                                       y = unit(-3.6, "lines"), hjust = 0,
                                       gp = grid::gpar(fontsize = 7, fontfamily = "Helvetica"))) +
      theme(plot.margin = margin(5.5, 60, 16, 5.5, unit = "pt"))
  }
  g
}
# Full version (supplement, 18.4 cm wide) and a short version with the main
# blocks only (12.1 cm wide). Height grows with the number of rows.
save_gg_fig(plot_moderators(fig2), "figure2_moderator_overview", 18.4, 0.36 * nrow(fig2) + 2.2)
# Short figure: the moderators reported in the paper, in the paper's order.
# The short figure shows the three-level task split and the task level; the
# detailed task types stay in the full figure.
short_blocks <- c("Overall", "Study design", "Performance metric", "Skill measure",
                  "Task type", "Task level", "AI access vs exposure", "Model release year")
fig2_short <- fig2 %>%
  filter(block %in% short_blocks) %>%
  mutate(block = factor(block, levels = short_blocks)) %>%
  arrange(block) %>%
  mutate(block = as.character(block))
save_gg_fig(plot_moderators(fig2_short, style = "short"), "figure2_moderator_short", 12.1,
            0.4 * nrow(fig2_short) + 2.2)

# Risk of bias as a moderator (lower vs higher risk). The overall judgement per
# effect comes from Data/bias_results.csv (consensus RoB 2 / ROBINS-I ratings,
# one row per effect, semicolon-separated; report_id matches effect_id).
rob_path <- "../Data/bias_results.csv"
if (file.exists(rob_path)) {
  rob_tbl <- read_delim(rob_path, delim = ";", na = c("", "NA"),
                        show_col_types = FALSE, trim_ws = TRUE) %>%
    select(effect_id = report_id, risk_of_bias = overall_risk)
  d_full <- d_full %>% select(-any_of("risk_of_bias")) %>%
    left_join(rob_tbl, by = "effect_id")
  missing_rob <- d_full %>% filter(is.na(risk_of_bias)) %>% pull(effect_id)
  if (length(missing_rob) > 0)
    cat("No risk-of-bias rating for:", str_c(missing_rob, collapse = ", "), "\n")
}
if ("risk_of_bias" %in% names(d_full) && sum(!is.na(d_full$risk_of_bias)) > 3) {
  d_full <- d_full %>%
    mutate(rob2 = if_else(str_to_lower(risk_of_bias) %in% c("low", "some concerns", "moderate"),
                          "lower risk", "higher risk"))
  cat("\n--- RISK OF BIAS AS MODERATOR ---\n")
  print(table(d_full$rob2, useNA = "ifany"))
  cat(sprintf("Moderator test p = %.3f\n", mod_test_p(d_full, "rob2")))
  d_full %>% filter(!is.na(rob2)) %>% distinct(rob2) %>% pull(rob2) %>%
    walk(function(lv) {
      est <- fit_subgroup(d_full %>% filter(rob2 == lv))
      if (!is.null(est))
        cat(sprintf("%s: r = %.3f [%.3f, %.3f]\n", lv, est[["r"]], est[["lb"]], est[["ub"]]))
    })
}

# 9b. Exploratory: task type (analytical, creative, practical) within the
# effects whose skill measure is prior performance only. Same three-level model
# and same rules as the other moderators: group rows from fit_subgroup
# (model-based interval, subgroup rule), moderator test from mod_test_p (CR2
# Wald test). Coded after looking at the results.
d_pp <- d_full %>% filter(skill_operationalization == "prior performance")
pp_p <- mod_test_p(d_pp, "task_groups")
task_pp_tbl <- level_order("task_groups", d_pp$task_groups) %>%
  map_dfr(function(lev) {
    sub <- d_pp %>% filter(task_groups == lev)
    est <- fit_subgroup(sub)
    tibble(task_group = lev, k_effects = nrow(sub), n_studies = n_distinct(sub$study_id),
           r = est[["r"]], ci_lb = est[["lb"]], ci_ub = est[["ub"]],
           interval_type = "model-based", p_moderator_cr2 = pp_p)
  }) %>% mutate(across(c(r, ci_lb, ci_ub, p_moderator_cr2), ~ round(.x, 3)))
write_csv(task_pp_tbl, file.path(out_dir, "table_task_groups_prior_performance.csv"))
cat("
--- TASK TYPE WITHIN PRIOR PERFORMANCE (exploratory) ---
")
cat(sprintf("k = %d effects, %d studies\n", nrow(d_pp), n_distinct(d_pp$study_id)))
print(task_pp_tbl, n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# 10. Small-sample bias checks for partial correlations
# -----------------------------------------------------------------------------
# UWLS+3 and RE_ss (Stanley, Doucouliagos & Havranek, 2024) as sensitivity
# estimates of the pooled average.
d9 <- d %>% filter(set_full) %>%
  mutate(r3   = sign_multiplier * t_used / sqrt(t_used^2 + (df_used + 3)),
         se3  = sqrt((1 - r3^2) / (df_used + 3)),
         n_i  = coalesce(n_clusters, n_observations),
         r_ss = r_harmonised * (n_i - 2) / (n_i - 1))
uwls <- lm(I(r3 / se3) ~ 0 + I(1 / se3), data = d9)
m_ss <- rma(yi = d9$r_ss, vi = (1 - d9$r_ss^2) / d9$df_used, method = "REML")
cat("\n--- SMALL-SAMPLE BIAS CHECKS ---\n")
cat(sprintf("Primary (three-level, Fisher z): r = %.3f\n", transf.ztor(coef(m_full))))
cat(sprintf("UWLS+3:                          r = %.3f (SE %.3f)\n",
            coef(uwls)[1], summary(uwls)$coefficients[1, 2]))
cat(sprintf("RE_ss:                           r = %.3f [%.3f, %.3f]\n",
            coef(m_ss), m_ss$ci.lb, m_ss$ci.ub))
# UWLS+3 weights (1 / se3^2) as a share of the total, one row per effect,
# largest first, so the paper can cite how much weight single effects carry.
uwls_w <- d9 %>%
  transmute(effect_id, study_id, weight_share_pct = 100 * (1 / se3^2) / sum(1 / se3^2)) %>%
  arrange(desc(weight_share_pct)) %>%
  mutate(weight_share_pct = round(weight_share_pct, 2))
write_csv(uwls_w, file.path(out_dir, "table_uwls_weights.csv"))
cat(sprintf("UWLS+3 weight share of the largest effect (%s): %.1f%%\n",
            uwls_w$effect_id[1], uwls_w$weight_share_pct[1]))

# -----------------------------------------------------------------------------
# 11. Supplement tables (CSV)
# -----------------------------------------------------------------------------
# Robustness table: one row per model. For rma.mv models r, CI and p come from
# the CR2 cluster-robust standard errors with Satterthwaite degrees of freedom
# (coef_test and conf_int), back-transformed to r;
# the two-level rma models (m_agg, m_ss) and the UWLS+3 regression use their
# own output, so p_cr2 holds the model's own p for those rows.
row_mv <- function(label, m) {
  if (is.null(m)) return(tibble(analysis = label, k_effects = NA, n_studies = NA,
                                r = NA, ci_lb = NA, ci_ub = NA, p_cr2 = NA))
  ct <- coef_test(m, vcov = "CR2")
  ci <- cr2_ci(m)
  tibble(analysis = label, k_effects = m$k, n_studies = m$s.nlevels[1],
         r = transf.ztor(coef(m)[[1]]), ci_lb = ci[1], ci_ub = ci[2], p_cr2 = ct$p_Satt[1])
}
uwls_se <- summary(uwls)$coefficients[1, 2]
robust_tbl <- bind_rows(
  row_mv("main (three-level, CR2)", m_full),
  tibble(analysis = "two-level, study-aggregated (rho = 0.5)",
         k_effects = m_agg$k, n_studies = m_agg$k,
         r = transf.ztor(coef(m_agg)[[1]]), ci_lb = transf.ztor(m_agg$ci.lb),
         ci_ub = transf.ztor(m_agg$ci.ub), p_cr2 = m_agg$pval),
  row_mv("df from observations", m_alt),
  tibble(analysis = "UWLS+3", k_effects = nobs(uwls), n_studies = n_distinct(d9$study_id),
         r = coef(uwls)[[1]], ci_lb = coef(uwls)[[1]] - 1.96 * uwls_se,
         ci_ub = coef(uwls)[[1]] + 1.96 * uwls_se,
         p_cr2 = summary(uwls)$coefficients[1, 4]),
  tibble(analysis = "RE_ss", k_effects = m_ss$k, n_studies = n_distinct(d9$study_id),
         r = coef(m_ss)[[1]], ci_lb = m_ss$ci.lb, ci_ub = m_ss$ci.ub, p_cr2 = m_ss$pval),
  row_mv("without influential effects", if (exists("m_clean")) m_clean else NULL),
  row_mv("without largest studies", m_nolarge),
  row_mv("without exposure effects", m_noitt),
  row_mv("experiments only", m_exp),
  tibble(analysis = "leave-one-study-out (min r; min and max of the estimates)",
         k_effects = NA, n_studies = length(loo),
         r = min(loo), ci_lb = min(loo), ci_ub = max(loo), p_cr2 = NA)
) %>% mutate(across(c(r, ci_lb, ci_ub, p_cr2), ~ round(.x, 3)))
write_csv(robust_tbl, file.path(out_dir, "table_robustness.csv"))
cat("\n--- ROBUSTNESS TABLE ---\n")
print(robust_tbl, n = Inf, width = Inf)

# Risk-of-bias subgroups: lower vs higher risk, with the CR2 Wald p of the
# risk-of-bias moderator repeated in both rows.
if ("rob2" %in% names(d_full)) {
  rob_p <- mod_test_p(d_full, "rob2")
  rob_sub_tbl <- c("lower risk", "higher risk") %>%
    map_dfr(function(lv) {
      sub <- d_full %>% filter(rob2 == lv)
      est <- fit_subgroup(sub)
      tibble(category = lv, k_effects = nrow(sub), n_studies = n_distinct(sub$study_id),
             r = est[["r"]], ci_lb = est[["lb"]], ci_ub = est[["ub"]], p_cr2 = rob_p)
    }) %>% mutate(across(c(r, ci_lb, ci_ub, p_cr2), ~ round(.x, 3)))
  write_csv(rob_sub_tbl, file.path(out_dir, "table_rob_subgroups.csv"))
  cat("\n--- RISK-OF-BIAS SUBGROUP TABLE ---\n")
  print(rob_sub_tbl, n = Inf, width = Inf)
} else cat("\nNo risk-of-bias ratings: table_rob_subgroups.csv not written\n")

# -----------------------------------------------------------------------------
# 12. Data behind the figures (figure data)
# -----------------------------------------------------------------------------
# One CSV per figure, written to Plots next to the figure it belongs to.
fp %>%
  mutate(weight_pct = w_pct) %>%
  arrange(desc(y)) %>%   # same order as the forest plot, top to bottom
  transmute(effect_id, study, r, ci95_lb = lb, ci95_ub = ub, ci90_lb = lb90, ci90_ub = ub90,
            weight_pct, direction = as.character(sig),
            interval_type = "effect-level (normal approximation)") %>%
  mutate(across(r:ci90_ub, ~ round(.x, 4)), weight_pct = round(weight_pct, 2)) %>%
  write_csv(file.path(out_dir, "figure_forest_main_data.csv"))
mod_s1 <- function(tbl) {
  tbl %>% filter(!is_header) %>%
    transmute(block, level = str_trim(level), k_effects = k_eff, n_studies = k_stud,
              r = round(r, 4), ci95_lb = round(lb, 4), ci95_ub = round(ub, 4),
              ci90_lb = round(lb90, 4), ci90_ub = round(ub90, 4),
              p_moderator_cr2 = round(p_mod, 3), exploratory = block %in% EXPLORATORY,
              interval_type = if_else(block == "Overall", "CR2 (Satterthwaite df)", "model-based"))
}
write_csv(mod_s1(fig2_short), file.path(out_dir, "figure2_moderator_short_data.csv"))
write_csv(mod_s1(fig2),       file.path(out_dir, "figure2_moderator_overview_data.csv"))
d_full %>%
  transmute(effect_id, fisher_z = round(z_fisher, 4), se = round(sqrt(var_z), 4)) %>%
  write_csv(file.path(out_dir, "figure_funnel_data.csv"))
cat("\nFigure data written to", out_dir, "\n")
