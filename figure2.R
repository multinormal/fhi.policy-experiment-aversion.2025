################################################################################
## Project: Policy experiment aversion: Survey and embedded randomized trial
## conducted during a national debate about a real-life policy
## experiment on the effectiveness of an in-work tax credit
##
## This script produces a figure with two panels:
##  A: Answer distribution (strongly disagree to strongly agree) for the three
##     statements on implementation, non-implementation and experimentation.
##  B: Relation between the rating of implementation and the rating of
##     experimentation (joint distribution), similar to Dur et al.
##     Bubble size is the share of the population with each combination of
##     ratings. The line is a weighted regression of the experimentation rating
##     on the implementation rating and its square, as in Dur et al.
##
################################################################################

library(here)
library(data.table)
library(survey)
library(ggplot2)
library(patchwork)

# Use untrimmed weights unless `trim` is already set (e.g. by run_analysis.R)
if (!exists("trim")) trim <- FALSE

source(here("weigh_data_2.R"))
d <- raked_data_survey(trimweights = trim)

# Survey design object for the control group
control_raked <- d[[3]]

answer_labels <- c("Strongly disagree", "Disagree", "Neutral",
                   "Agree", "Strongly agree")

############################## Panel A ##########################################

statements <- c(
  agree_imp       = "Implementation",
  agree_notimpl   = "Non-implementation",
  agree_randomize = "Experimentation"
)

# Calibrated share in each answer category for one statement, with 95% CI
fun_distribution <- function(var) {
  rows <- lapply(1:5, function(k) {
    design_k <- update(control_raked,
                       answer_k = as.numeric(get(var) == k))
    est <- svyciprop(~answer_k, design_k, method = "lo")
    ci <- attr(est, "ci")
    data.table(
      statement = statements[[var]],
      answer    = answer_labels[k],
      n_unweighted = sum(design_k$variables$answer_k),
      share     = as.vector(est),
      lower     = as.vector(ci[1]),
      upper     = as.vector(ci[2])
    )
  })
  rbindlist(rows)
}

dist <- rbindlist(lapply(names(statements), fun_distribution))
dist[, `:=`(
  statement = factor(statement, levels = statements),
  answer    = factor(answer, levels = answer_labels)
)]

panel_a <- ggplot(dist, aes(x = answer, y = share * 100, fill = statement)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_errorbar(aes(ymin = lower * 100, ymax = upper * 100),
                position = position_dodge(width = 0.8),
                width = 0.25, linewidth = 0.4) +
  scale_fill_manual(values = c("#2A9D8F", "#C0392B", "#E0B21B")) +
  scale_y_continuous(limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Share of population (%)", fill = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top",
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())

############################## Panel B ##########################################

# Calibrated share of the population with each combination of ratings
ctrl <- as.data.table(control_raked$variables)
ctrl[, w := weights(control_raked)]
joint <- ctrl[, .(n_unweighted = .N, w = sum(w)),
              by = .(agree_imp, agree_randomize)]
joint[, share := w / sum(w)]

# Weighted quadratic regression, as in Dur et al.
fit <- svyglm(agree_randomize ~ agree_imp + I(agree_imp^2),
              design = control_raked)
fit_line <- data.table(agree_imp = seq(1, 5, by = 0.05))
fit_line[, agree_randomize := as.vector(predict(fit, newdata = fit_line))]

panel_b <- ggplot(joint, aes(x = agree_imp, y = agree_randomize)) +
  geom_point(aes(size = share * 100), colour = "#2F6B9A", alpha = 0.85) +
  geom_line(data = fit_line, colour = "grey30", linewidth = 0.7) +
  scale_size_area(max_size = 14, name = "Share of\npopulation (%)") +
  scale_x_continuous(breaks = 1:5, labels = answer_labels,
                     expand = expansion(add = 0.5)) +
  scale_y_continuous(breaks = 1:5, labels = answer_labels,
                     expand = expansion(add = 0.5)) +
  labs(x = "Rating of implementation",
       y = "Rating of experimentation") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 30, hjust = 1))

############################## Combine and save #################################

fig <- panel_a / panel_b +
  plot_annotation(tag_levels = "A") +
  plot_layout(heights = c(1, 1.2))

suffix <- if (trim) "_trimmed" else ""
ggsave(here("results", paste0("figure_2", suffix, ".png")),
       fig, width = 7.5, height = 10, dpi = 300)

# Numbers behind the figure
fwrite(dist[, .(statement, answer, n_unweighted,
                share = round(share * 100, 1),
                lower = round(lower * 100, 1),
                upper = round(upper * 100, 1))],
       here("results", paste0("figure_2_A", suffix, ".csv")))
fwrite(joint[order(agree_imp, agree_randomize),
             .(agree_imp, agree_randomize, n_unweighted,
               share = round(share * 100, 1))],
       here("results", paste0("figure_2_B", suffix, ".csv")))
fwrite(data.table(term = names(coef(fit)),
                  estimate = round(coef(fit), 3),
                  se = round(SE(fit), 3)),
       here("results", paste0("figure_2_B_regression", suffix, ".csv")))
