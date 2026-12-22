################################################################################
## Project: Policy experiment aversion: Survey and embedded randomized trial
## conducted during a national debate about a real-life policy
## experiment on the effectiveness of an in-work tax credit
##
## This script produces a forest plot that shows the main numbers equal to
## supplementary appendix table S2 of the manuscript:
##  - Overall estimates for the primary and secondary outcomes
##  - Policy experiment aversion by subgroup
################################################################################

library(here)
library(data.table)
library(survey)
library(ggplot2)

# Use untrimmed weights unless `trim` is already set (e.g. by run_analysis.R)
if (!exists("trim") || !is.logical(trim)) trim <- FALSE

source(here("weigh_data_2.R"))
d <- raked_data_survey(trimweights = trim)

control_raked <- d[[3]]

# Calibrated proportion and 95% CI for `outcome`, optionally in a subgroup
fun_est <- function(outcome, section, label, var = NULL, lev = NULL) {
  design <- control_raked
  n <- nrow(control_raked$variables)
  if (!is.null(var)) {
    keep <- control_raked$variables[[var]] %in% lev
    design <- subset(control_raked, keep)
    n <- sum(keep)
  }
  p <- suppressWarnings(svyciprop(reformulate(outcome), design, method = "lo"))
  ci <- attr(p, "ci")
  data.table(section = section,
             label   = label,
             n       = n,
             est     = as.vector(p) * 100,
             lower   = as.vector(ci[1]) * 100,
             upper   = as.vector(ci[2]) * 100)
}

overall <- "Overall estimates"
res <- rbind(
  # Overall estimates
  fun_est("randomize_worst",       overall, "Experiment aversion"),
  fun_est("randomize_worst_floor", overall, "Inferred experiment aversion"),
  fun_est("exprmnt_pref",          overall, "Experiment preference"),
  fun_est("favours_impl",          overall, "Favours implementation"),
  fun_est("favours_notimpl",       overall, "Favours non-implementation"),
  fun_est("favours_exprmnt",       overall, "Favours experimentation"),
  fun_est("just_diff_treatment_2", overall, "Differential treatment justifiable"),
  # Experiment aversion by subgroup
  fun_est("randomize_worst", "Experiment aversion\nby age", "<20 years",   "age", 1),
  fun_est("randomize_worst", "Experiment aversion\nby age", "20-35 years", "age", 2),
  fun_est("randomize_worst", "Experiment aversion\nby age", "36-50 years", "age", 3),
  fun_est("randomize_worst", "Experiment aversion\nby age", "51-70 years", "age", 4),
  fun_est("randomize_worst", "Experiment aversion\nby age", ">70 years",   "age", 5),
  fun_est("randomize_worst", "Experiment aversion\nby gender", "Female", "sex", 1),
  fun_est("randomize_worst", "Experiment aversion\nby gender", "Male",   "sex", 2),
  fun_est("randomize_worst", "Experiment aversion\nby education level", "Low",    "edu_level", 1),
  fun_est("randomize_worst", "Experiment aversion\nby education level", "Middle", "edu_level", 2),
  fun_est("randomize_worst", "Experiment aversion\nby education level", "High",   "edu_level", 3),
  # Chapel Hill Expert Survey 2024 left-right scores in parentheses, as in table 2
  fun_est("randomize_worst", "Experiment aversion\nby voting intention", "Arbeiderpartiet (3.7)",    "party1", 1),
  fun_est("randomize_worst", "Experiment aversion\nby voting intention", "Høyre (6.6)",         "party1", 2),
  fun_est("randomize_worst", "Experiment aversion\nby voting intention", "Fremskrittspartiet (7.8)", "party1", 3),
  fun_est("randomize_worst", "Experiment aversion\nby voting intention", "Other parties",      "party1", 4),
  fun_est("randomize_worst", "Experiment aversion\nby voting intention", "Do not know",        "party1", 5),
  fun_est("randomize_worst", "Experiment aversion\nby having heard\nabout the proposal", "Yes",              "heard_about", 1),
  fun_est("randomize_worst", "Experiment aversion\nby having heard\nabout the proposal", "No / Do not know", "heard_about", 2:3)
)

# Keep the order of sections and rows as in table 2 (first row on top)
res[, section := factor(section, levels = unique(section))]
res[, label := factor(label, levels = rev(unique(label)))]

fig <- ggplot(res, aes(x = est, y = label)) +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0,
                 linewidth = 0.4, colour = "#2F3559") +
  geom_point(size = 2.5, colour = "#2F3559") +
  facet_grid(section ~ ., scales = "free_y", space = "free_y",
             switch = "y") +
  scale_x_continuous(limits = c(0, 70), breaks = seq(0, 70, 10),
                     expand = expansion(add = c(0, 2))) +
  labs(x = "Share of population (%, 95% confidence interval)",
       y = NULL) +
  theme_minimal(base_size = 11) +
  theme(strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, face = "bold",
                                         hjust = 1, vjust = 1),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        panel.spacing.y = unit(0.8, "lines"))

suffix <- if (trim) "_trimmed" else ""
ggsave(here("results", paste0("figure1", suffix, ".png")),
       fig, width = 8, height = 8.5, dpi = 300)

fwrite(res[, .(section, label, n,
               est = round(est, 1), lower = round(lower, 1),
               upper = round(upper, 1))],
       here("results", paste0("figure1", suffix, ".csv")))
