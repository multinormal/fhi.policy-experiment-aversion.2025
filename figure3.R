################################################################################
## Project: Policy experiment aversion: Survey and embedded randomized trial
## conducted during a national debate about a real-life policy
## experiment on the effectiveness of an in-work tax credit
##
## This script produces a forest plot that shows the main numbers in table S4
## of the manuscript: the effect of the explanatory
## text, as risk differences (percentage points) with 95% confidence intervals.
##  - Primary and secondary outcomes
##  - Policy experiment aversion by subgroup
##
################################################################################

library(here)
library(data.table)
library(survey)
library(ggplot2)

# Use untrimmed weights unless `trim` is already set (e.g. by run_analysis.R)
if (!exists("trim") || !is.logical(trim)) trim <- FALSE

source(here("weigh_data_2.R"))
d <- raked_data_survey(trimweights = trim)
ds <- d[[1]]

survey_design <- svydesign(
  ids = ~ 1, # No clustering assumed
  data = ds,
  weights = ~ weight_survey_raked
)

# Risk difference (intervention minus control) for `outcome`, optionally in
# a subgroup, in percentage points with 95% CI
fun_rd <- function(outcome, section, label, var = NULL, lev = NULL) {
  design <- survey_design
  n <- nrow(ds)
  if (!is.null(var)) {
    keep <- survey_design$variables[[var]] %in% lev
    design <- subset(survey_design, keep)
    n <- sum(keep)
  }
  model <- svyglm(reformulate("treatment", outcome), design = design,
                  family = quasibinomial(link = "identity"))
  ci <- confint(model)["treatment", ]
  data.table(section = section,
             label   = label,
             n       = n,
             est     = coef(model)[["treatment"]] * 100,
             lower   = ci[[1]] * 100,
             upper   = ci[[2]] * 100)
}

overall <- "Overall effects"
res <- rbind(
  # Primary and secondary outcomes
  fun_rd("randomize_worst",       overall, "Experiment aversion"),
  fun_rd("randomize_worst_floor", overall, "Inferred experiment aversion"),
  fun_rd("just_diff_treatment_2", overall, "Differential treatment justifiable"),
  # Experiment aversion by subgroup
  fun_rd("randomize_worst", "Effect on experiment aversion\nby age", "<20 years",   "age", 1),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby age", "20-35 years", "age", 2),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby age", "36-50 years", "age", 3),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby age", "51-70 years", "age", 4),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby age", ">70 years",   "age", 5),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby gender", "Female", "sex", 1),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby gender", "Male",   "sex", 2),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby education level", "Low",    "edu_level", 1),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby education level", "Middle", "edu_level", 2),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby education level", "High",   "edu_level", 3),
  # Chapel Hill Expert Survey 2024 left-right scores in parentheses, as in table 2
  fun_rd("randomize_worst", "Effect on experiment aversion\nby voting intention", "Arbeiderpartiet (3.7)",    "party1", 1),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby voting intention", "Høyre (6.6)",         "party1", 2),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby voting intention", "Fremskrittspartiet (7.8)", "party1", 3),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby voting intention", "Other parties",            "party1", 4),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby voting intention", "Do not know",              "party1", 5),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby having heard\nabout the proposal", "Yes",              "heard_about", 1),
  fun_rd("randomize_worst", "Effect on experiment aversion\nby having heard\nabout the proposal", "No / Do not know", "heard_about", 2:3)
)

# Keep the order of sections and rows as in table 4 (first row on top)
res[, section := factor(section, levels = unique(section))]
res[, label := factor(label, levels = rev(unique(label)))]

fig <- ggplot(res, aes(x = est, y = label)) +
  geom_vline(xintercept = 0, linewidth = 0.4, colour = "grey40") +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0,
                 linewidth = 0.4, colour = "#2F3559") +
  geom_point(size = 2.5, colour = "#2F3559") +
  facet_grid(section ~ ., scales = "free_y", space = "free_y",
             switch = "y") +
  scale_x_continuous(breaks = seq(-60, 40, 20)) +
  labs(x = "Difference between intervention and control\n(percentage points, 95% confidence interval)",
       y = NULL) +
  theme_minimal(base_size = 11) +
  theme(strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, face = "bold",
                                         hjust = 1, vjust = 1),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        panel.spacing.y = unit(0.8, "lines"))

suffix <- if (trim) "_trimmed" else ""
ggsave(here("results", paste0("figure3", suffix, ".png")),
       fig, width = 8, height = 8, dpi = 300)

fwrite(res[, .(section = gsub("\n", " ", section), label, n,
               est = round(est, 1), lower = round(lower, 1),
               upper = round(upper, 1))],
       here("results", paste0("figure3", suffix, ".csv")))
