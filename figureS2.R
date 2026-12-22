################################################################################
## Project: Policy experiment aversion: Survey and embedded randomized trial
## conducted during a national debate about a real-life policy
## experiment on the effectiveness of an in-work tax credit
##
## This script produces a figure with the answer distribution for the
## statement "It is acceptable to treat young people differently in terms of
## the taxes they pay for a 3-5-year period, if it provides knowledge about
## whether an in-work tax credit affects labour force participation".
## Requested by reviewer 3.
##
## Groups: all participants, experiment averse, not experiment averse,
## experiment preference,
## favours implementation and favours non-implementation. Note that the last
## two groups can overlap (a participant can agree with both statements).
##
## As in table 1, the figure uses the control group only, with calibrated
## (raked) weights. Confidence intervals use svyciprop (logit method) and are
## saved in the csv file.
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

answer_labels <- c("Strongly disagree", "Disagree", "Neutral",
                   "Agree", "Strongly agree")

# Groups: label, variable and value (NULL = all participants)
groups <- list(
  list("All participants",            NULL,              NULL),
  list("Experiment averse",           "randomize_worst", 1),
  list("Not experiment averse",       "randomize_worst", 0),
  list("Experiment preference",       "exprmnt_pref",    1),
  list("Favours implementation",      "favours_impl",    1),
  list("Favours non-implementation",  "favours_notimpl", 1)
)

# Calibrated share in each answer category for one group, with 95% CI
fun_group <- function(g) {
  label <- g[[1]]; var <- g[[2]]; lev <- g[[3]]
  design <- control_raked
  n <- nrow(control_raked$variables)
  if (!is.null(var)) {
    keep <- control_raked$variables[[var]] %in% lev
    design <- subset(control_raked, keep)
    n <- sum(keep)
  }
  rbindlist(lapply(1:5, function(k) {
    design_k <- update(design, answer_k = as.numeric(just_diff_treatment == k))
    p <- suppressWarnings(svyciprop(~answer_k, design_k, method = "lo"))
    ci <- attr(p, "ci")
    data.table(group = label, n = n, answer = answer_labels[k],
               share = as.vector(p) * 100,
               lower = as.vector(ci[1]) * 100,
               upper = as.vector(ci[2]) * 100)
  }))
}

res <- rbindlist(lapply(groups, fun_group))

# Group labels with sample size, first group on top
res[, group_n := paste0(group, " (n = ", n, ")")]
res[, group_n := factor(group_n, levels = rev(unique(group_n)))]
res[, answer := factor(answer, levels = rev(answer_labels))]

fig <- ggplot(res, aes(x = share, y = group_n, fill = answer)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = ifelse(share >= 5, sprintf("%.0f", share), "")),
            position = position_stack(vjust = 0.5),
            size = 3.2, colour = "white") +
  scale_fill_manual(
    values = c("Strongly disagree" = "#B2182B", "Disagree" = "#E07B6A",
               "Neutral" = "#9E9E9E", "Agree" = "#6A9FCB",
               "Strongly agree" = "#2166AC"),
    breaks = answer_labels) +
  scale_x_continuous(expand = c(0, 0), breaks = seq(0, 100, 20)) +
  labs(x = "Share of population (%)", y = NULL, fill = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", plot.margin = margin(5, 15, 5, 5),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank()) +
  guides(fill = guide_legend(nrow = 1))

suffix <- if (trim) "_trimmed" else ""
ggsave(here("results", paste0("figureS2", suffix, ".png")),
       fig, width = 8, height = 4.3, dpi = 300)

fwrite(res[order(-as.integer(group_n), -as.integer(answer)),
           .(group, n, answer,
             share = round(share, 1), lower = round(lower, 1),
             upper = round(upper, 1))],
       here("results", paste0("figure_justifiability", suffix, ".csv")))
