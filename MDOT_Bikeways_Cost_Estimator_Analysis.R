# =============================================================================
# MDOT Bikeways Cost Estimator: analysis code
# INST 490 Integrated Capstone, Fall 2026
# Team: Ireland Payne, Sai Seyyadri, Mohamed Camara, Andre Wonasue, Jack McKee
# Client: Maryland Department of Transportation, Kim Lamphier Bikeways Network Program
#
# What this script does, in order:
#   1. Reads the 66 eligible single-facility awards from the Award Data tab of
#      "MDOT Cost Estimator.xlsx" and the 2020 planning-tool guide values from
#      the Rate Table tab.
#   2. Rebuilds the Estimator's math exactly as the workbook does it:
#        - length effect b (a project twice as long gets about 22% more)
#        - typical 1-mile award per bikeway type and phase (geometric mean)
#        - low/high range (10th and 90th percentiles)
#        - blending with the 2020 planning tool for types with fewer than 5 awards
#        - design milestone factors (about 1.50 for 100% design, 0.75 for earlier)
#   3. Prints the rate table, so you can check it against the workbook.
#   4. Estimates an example project (5-mile shared-use path).
#   5. Runs leave-one-out testing: each award is hidden, the whole tool is
#      rebuilt from the other 65, and the hidden award is estimated. This gives
#      the step-by-step median errors in the report (54% -> 50% -> 44% -> 39%),
#      the range coverage, and the other accuracy results.
#   6. Runs the length shuffle test and the "groups of projects" test.
#   7. Runs the simulation (made-up data, not MDOT results) showing how much
#      recording applicant cost estimates could improve accuracy.
#   8. Saves charts and CSV results files into an "output" folder.
#
# How to run: put this file in the same folder as "MDOT Cost Estimator.xlsx",
# open it in RStudio, set the working directory to that folder
# (Session > Set Working Directory > To Source File Location), and click Source.
# The length shuffle test (section 6) takes a few minutes to run.
# Required packages: readxl, ggplot2, scales
#   install.packages(c("readxl", "ggplot2", "scales"))
#
# When MDOT adds new awards to the Award Data tab, rerun this script to refit
# the tool and retest its accuracy on the larger data set.
# =============================================================================

library(readxl)
library(ggplot2)

WORKBOOK   <- "MDOT Cost Estimator.xlsx"
if (!file.exists(WORKBOOK) && file.exists("MDOT Cost Estimator..xlsx"))
  WORKBOOK <- "MDOT Cost Estimator..xlsx"   # name used in the team's shared folder
MIN_AWARDS <- 5      # a bikeway type needs this many awards to stand on its own data
PRIOR_N    <- 3      # weight given to the 2020 planning tool when awards are thin
LOW_Q      <- 0.10   # low end of the range
HIGH_Q     <- 0.90   # high end of the range
dir.create("output", showWarnings = FALSE)
set.seed(490)


# -----------------------------------------------------------------------------
# 1. Read the data
# -----------------------------------------------------------------------------

awards <- read_excel(WORKBOOK, sheet = "Award Data", range = cell_cols("A:H"),
                     skip = 3, col_names = c("id", "fiscal_year", "type", "phase",
                                             "design_span", "miles", "award",
                                             "applicant_estimate"))
awards <- as.data.frame(awards[!is.na(awards$id), ])
awards$miles <- suppressWarnings(as.numeric(awards$miles))
awards$award <- suppressWarnings(as.numeric(awards$award))

# Same eligibility rule as the workbook's "Valid Record" column
awards$valid <- with(awards,
  !is.na(type) & type != "Multiple facility types" &
  phase %in% c("Design", "Construction") &
  !is.na(miles) & miles > 0 & !is.na(award) & award > 0 &
  (phase == "Construction" | !is.na(design_span)))
awards <- awards[awards$valid, ]
awards$group <- paste(awards$type, awards$phase, sep = "|")

# Design milestone group, same as the workbook's "Milestone group" column
awards$milestone <- ifelse(
  awards$phase == "Design" & !is.na(awards$design_span) &
    awards$design_span != "All design, no milestone chosen",
  ifelse(grepl("100%", awards$design_span), "Reaches 100%", "Stops earlier"),
  NA)

cat("Eligible awards:", nrow(awards), "\n")
print(table(awards$type, awards$phase))

# 2020 planning-tool guide values (Rate Table columns I-K) for thin bikeway types
rate_sheet <- read_excel(WORKBOOK, sheet = "Rate Table", range = "A3:K16", col_names = FALSE)
guide <- data.frame(type  = rate_sheet[[1]], phase = rate_sheet[[2]],
                    low   = as.numeric(rate_sheet[[9]]),
                    typ   = as.numeric(rate_sheet[[10]]),
                    high  = as.numeric(rate_sheet[[11]]))
guide$group <- paste(guide$type, guide$phase, sep = "|")

# Starting values for the design milestone factors (Rate Table I22 and I23)
milestone_prior <- c("Reaches 100%" = 1.541972894916735,
                     "Stops earlier" = 0.732520601516665)


# -----------------------------------------------------------------------------
# 2. The Estimator's math
# -----------------------------------------------------------------------------

geomean <- function(x) exp(mean(log(x)))

# Blend a statistic from n awards with the 2020 planning tool's value.
# With 5 or more awards the tool uses MDOT's own data only.
blend <- function(own, prior, n) {
  if (n == 0) return(prior)
  if (n >= MIN_AWARDS) return(own)
  exp((PRIOR_N * log(prior) + n * log(own)) / (PRIOR_N + n))
}

# Length effect b: the pooled within-group slope of log(award) on log(miles)
fit_b <- function(d) {
  x <- log(d$miles); y <- log(d$award)
  xd <- x - ave(x, d$group); yd <- y - ave(y, d$group)
  sum(xd * yd) / sum(xd^2)
}

# Fit the full tool from a set of awards.
# Options switch each improvement on or off for the step-by-step test.
fit_tool <- function(d, length_adjust = TRUE, stat = c("geomean", "median"),
                     use_guide = TRUE, use_milestone = TRUE) {
  stat <- match.arg(stat)
  b <- if (length_adjust) fit_b(d) else 1
  d$norm <- d$award / d$miles^b                      # normalized 1-mile award
  center <- if (stat == "geomean") geomean else median

  groups <- unique(c(guide$group, d$group))
  rates <- do.call(rbind, lapply(groups, function(g) {
    v <- d$norm[d$group == g]; n <- length(v)
    gd <- guide[guide$group == g, ]
    has_guide <- nrow(gd) == 1 && !is.na(gd$typ)
    if (use_guide && has_guide) {
      own_t <- if (n > 0) center(v) else NA
      own_l <- if (n > 0) quantile(v, LOW_Q, type = 7) else NA
      own_h <- if (n > 0) quantile(v, HIGH_Q, type = 7) else NA
      data.frame(group = g, n = n,
                 low  = blend(own_l, gd$low, n),
                 typ  = blend(own_t, gd$typ, n),
                 high = blend(own_h, gd$high, n))
    } else if (n > 0) {
      data.frame(group = g, n = n, low = quantile(v, LOW_Q, type = 7),
                 typ = center(v), high = quantile(v, HIGH_Q, type = 7))
    } else {
      data.frame(group = g, n = 0, low = NA, typ = NA, high = NA)
    }
  }))

  # The first version fell back to all awards of the same phase when a type
  # had fewer than 5 awards
  if (!use_guide) {
    for (i in which(rates$n < MIN_AWARDS)) {
      ph <- sub(".*\\|", "", rates$group[i])
      v  <- d$norm[d$phase == ph]
      rates$typ[i]  <- center(v)
      rates$low[i]  <- quantile(v, LOW_Q, type = 7)
      rates$high[i] <- quantile(v, HIGH_Q, type = 7)
    }
  }

  # Design milestone factors: how far each design award sits from its type's
  # typical award, averaged by milestone group and blended with the starting value
  factors <- c("Reaches 100%" = 1, "Stops earlier" = 1)
  if (use_milestone) {
    dd <- d[d$phase == "Design" & !is.na(d$milestone), ]
    rel <- dd$norm / rates$typ[match(dd$group, rates$group)]
    for (m in names(factors)) {
      v <- rel[dd$milestone == m]
      factors[m] <- blend(if (length(v)) geomean(v) else NA,
                          milestone_prior[m], length(v))
    }
  }
  list(b = b, rates = rates, factors = factors)
}

# Estimate an award (and its range) from a fitted tool
estimate <- function(tool, type, phase, miles, milestone = NA) {
  r <- tool$rates[tool$rates$group == paste(type, phase, sep = "|"), ]
  f <- if (phase == "Design" && !is.na(milestone)) tool$factors[[milestone]] else 1
  scale <- miles^tool$b * f
  c(estimate = r$typ * scale, low = r$low * scale, high = r$high * scale)
}


# -----------------------------------------------------------------------------
# 3. Rate table (should match the workbook's Rate Table tab)
# -----------------------------------------------------------------------------

tool <- fit_tool(awards)
cat("\nLength effect b:", round(tool$b, 4),
    sprintf("(doubling the length raises the award by %.0f%%)\n", (2^tool$b - 1) * 100))
cat("Design factor, 100% design:", round(tool$factors[["Reaches 100%"]], 3), "\n")
cat("Design factor, design up to 65%:", round(tool$factors[["Stops earlier"]], 3), "\n\n")
rate_table <- tool$rates
rate_table$status <- ifelse(rate_table$n >= MIN_AWARDS, "Own data", "Planning scenario")
rate_table[, c("low", "typ", "high")] <- round(rate_table[, c("low", "typ", "high")])
names(rate_table) <- c("Type | Phase", "Awards", "Low 1-mile award (10th pct)",
                       "Typical 1-mile award (geometric mean)",
                       "High 1-mile award (90th pct)", "Status")
print(rate_table, row.names = FALSE)


# -----------------------------------------------------------------------------
# 4. Example: 5-mile shared-use path
# -----------------------------------------------------------------------------

cat("\nExample: 5-mile shared-use path\n")
ex_d <- estimate(tool, "Shared-Use Path", "Design", 5)
ex_c <- estimate(tool, "Shared-Use Path", "Construction", 5)
cat(sprintf("  Design award:       $%s (range $%s to $%s)\n",
            format(round(ex_d[1]), big.mark = ","), format(round(ex_d[2]), big.mark = ","),
            format(round(ex_d[3]), big.mark = ",")))
cat(sprintf("  Construction award: $%s (range $%s to $%s)\n",
            format(round(ex_c[1]), big.mark = ","), format(round(ex_c[2]), big.mark = ","),
            format(round(ex_c[3]), big.mark = ",")))


# -----------------------------------------------------------------------------
# 5. Leave-one-out testing
# -----------------------------------------------------------------------------

loo <- function(...) {
  out <- t(sapply(seq_len(nrow(awards)), function(i) {
    tl <- fit_tool(awards[-i, ], ...)
    estimate(tl, awards$type[i], awards$phase[i], awards$miles[i], awards$milestone[i])
  }))
  data.frame(awards[, c("id", "type", "phase", "miles", "award")], out,
             error_pct = abs(out[, "estimate"] - awards$award) / awards$award * 100)
}

steps <- list(
  "First version: one rate per mile (median)" =
    list(length_adjust = FALSE, stat = "median", use_guide = FALSE, use_milestone = FALSE),
  "+ Adjust for project length" =
    list(length_adjust = TRUE, stat = "median", use_guide = FALSE, use_milestone = FALSE),
  "+ Use the typical award (geometric mean)" =
    list(length_adjust = TRUE, stat = "geomean", use_guide = FALSE, use_milestone = FALSE),
  "+ Design milestones and 2020 tool blend (final tool)" =
    list(length_adjust = TRUE, stat = "geomean", use_guide = TRUE, use_milestone = TRUE))

step_results <- lapply(steps, function(s) do.call(loo, s))
step_table <- data.frame(step = names(steps),
                         median_error = sapply(step_results, function(r) median(r$error_pct)))
cat("\nLeave-one-out median error after each change:\n")
print(transform(step_table, median_error = sprintf("%.0f%%", median_error)), row.names = FALSE)

old   <- step_results[[1]]
final <- step_results[[4]]
inside <- final$award >= final$low & final$award <= final$high
old_inside <- old$award >= old$low & old$award <= old$high
cat(sprintf("\nFinal tool closer than the first version on %d of %d awards\n",
            sum(final$error_pct < old$error_pct), nrow(final)))
cat(sprintf("Within 25%% of the actual award: %d (final) vs %d (first version)\n",
            sum(final$error_pct <= 25), sum(old$error_pct <= 25)))
cat(sprintf("Actual award inside the low-to-high range: %.0f%% (%d of %d)\n",
            mean(inside) * 100, sum(inside), nrow(final)))
cat(sprintf("Estimates too high: %d, too low: %d; typical estimate/actual = %.2f\n",
            sum(final$estimate > final$award), sum(final$estimate < final$award),
            exp(median(log(final$estimate / final$award)))))
long <- final$miles >= 2
cat(sprintf("Projects of 2 miles or more: %.0f%% median error vs %.0f%% for the first version\n",
            median(final$error_pct[long]), median(old$error_pct[long])))

# Accuracy on awards the tool has already seen (the floor more data alone cannot fix)
in_sample <- sapply(seq_len(nrow(awards)), function(i)
  estimate(tool, awards$type[i], awards$phase[i], awards$miles[i], awards$milestone[i])[1])
cat(sprintf("Median error on awards the tool has already seen: %.0f%%\n",
            median(abs(in_sample - awards$award) / awards$award * 100)))

# Median error by bikeway type and phase
by_group <- aggregate(error_pct ~ type + phase, data = final,
                      FUN = function(x) c(n = length(x), median_error = median(x)))
cat("\nMedian error by bikeway type and phase:\n")
print(do.call(data.frame, by_group), row.names = FALSE)

# Design milestone on its own, design awards only
with_ms    <- final$phase == "Design"
without_ms <- do.call(loo, list(length_adjust = TRUE, stat = "geomean",
                                use_guide = TRUE, use_milestone = FALSE))
cat(sprintf("\nDesign awards: %.0f%% with the milestone factor vs %.0f%% without (%d of %d improved)\n",
            median(final$error_pct[with_ms]), median(without_ms$error_pct[with_ms]),
            sum(final$error_pct[with_ms] < without_ms$error_pct[with_ms]), sum(with_ms)))


# -----------------------------------------------------------------------------
# 6. Length shuffle test and groups of projects
# -----------------------------------------------------------------------------

# Shuffle project lengths within each type and phase. If length did not matter,
# the shuffled data would test about as well as the real data.
shuffle_runs <- 500
real_error <- median(final$error_pct)
shuffled <- replicate(shuffle_runs, {
  d <- awards
  d$miles <- ave(d$miles, d$group, FUN = function(x) x[sample.int(length(x))])
  errs <- sapply(seq_len(nrow(d)), function(i) {
    tl <- fit_tool(d[-i, ])
    e <- estimate(tl, d$type[i], d$phase[i], d$miles[i], d$milestone[i])[1]
    abs(e - d$award[i]) / d$award[i] * 100
  })
  median(errs)
})
cat(sprintf("\nLength shuffle: results got worse in %d of %d runs\n",
            sum(shuffled > real_error), shuffle_runs))

# Add up estimates for random groups of projects: errors partly cancel out
group_error <- function(k, reps = 2000) {
  median(replicate(reps, {
    s <- sample.int(nrow(final), k)
    abs(sum(final$estimate[s]) - sum(final$award[s])) / sum(final$award[s]) * 100
  }))
}
cat(sprintf("Group totals: median error %.0f%% for 5 projects, %.0f%% for 10, %.0f%% for 20\n",
            group_error(5), group_error(10), group_error(20)))


# -----------------------------------------------------------------------------
# 7. Simulation: the value of better data (SIMULATED, not MDOT results)
# -----------------------------------------------------------------------------
# MDOT does not store project details or applicants' itemized cost estimates
# with the award data, so this section makes up 1,000 awards to show what
# recording them could do. Every bikeway type and phase gets about 71 awards.
#
# Each simulated award = what the tool predicts x unrecorded project details
# (bridges, land, terrain, ...) x other random variation. The settings below
# are ASSUMPTIONS, chosen to match the scenario in the report:
#   - total variation is set so the tool alone has a 39% median error,
#     the same as on MDOT's real awards
#   - recordable project details are set so that knowing them brings the
#     error to about 29%
#   - each applicant estimate is the actual award with about 25% random error
# Results come from 40 runs, each fit on 500 simulated awards and tested on
# the other 500.

typical_error <- function(s) {                 # median error for a given spread
  z <- qnorm(ppoints(20000)) * s
  median(abs(exp(-z) - 1)) * 100
}
sd_total     <- uniroot(function(s) typical_error(s) - 39, c(0.05, 2))$root
sd_left_over <- uniroot(function(s) typical_error(s) - 29, c(0.05, 2))$root
sd_details   <- sqrt(sd_total^2 - sd_left_over^2)
sd_applicant <- 0.25

n_sim <- 1000
sim_runs <- t(replicate(40, {
  g <- sample(tool$rates$group, n_sim, replace = TRUE)
  sim <- data.frame(type  = sub("\\|.*", "", g), phase = sub(".*\\|", "", g),
                    miles = sample(awards$miles, n_sim, replace = TRUE))
  sim$pred <- mapply(function(t, p, m) estimate(tool, t, p, m)[1],
                     sim$type, sim$phase, sim$miles)
  sim$details   <- rnorm(n_sim, 0, sd_details)
  sim$award     <- sim$pred * exp(sim$details + rnorm(n_sim, 0, sd_left_over))
  sim$applicant <- sim$award * exp(rnorm(n_sim, 0, sd_applicant))
  train <- 1:500; test <- 501:1000
  m1 <- lm(log(award) ~ log(pred) + details, data = sim[train, ])
  m2 <- lm(log(award) ~ log(pred) + details + log(applicant), data = sim[train, ])
  err <- function(p) median(abs(p - sim$award[test]) / sim$award[test] * 100)
  c(today        = err(sim$pred[test]),
    with_details = err(exp(predict(m1, sim[test, ]))),
    with_applicant_estimate = err(exp(predict(m2, sim[test, ]))))
}))
sim_summary <- apply(sim_runs, 2, median)
cat(sprintf(paste0("\nSIMULATED (not MDOT results): median error %.0f%% with today's records, ",
                   "%.0f%% with project details, %.0f%% with applicant estimates added\n"),
            sim_summary[1], sim_summary[2], sim_summary[3]))


# -----------------------------------------------------------------------------
# 8. Charts and results file
# -----------------------------------------------------------------------------

step_table$step <- factor(step_table$step, levels = rev(step_table$step))
p1 <- ggplot(step_table, aes(step, median_error)) +
  geom_col(fill = c("grey70", "grey70", "grey70", "#A6192E")) +
  geom_text(aes(label = sprintf("%.0f%%", median_error)), hjust = -0.15) +
  coord_flip() + expand_limits(y = max(step_table$median_error) * 1.15) +
  labs(title = "Median error after each change",
       subtitle = "Leave-one-out testing on the 66 MDOT awards", x = NULL, y = "Median error (%)") +
  theme_minimal()
ggsave("output/median_error_by_step.png", p1, width = 8, height = 4, dpi = 200)

sup_design <- awards[awards$group == "Shared-Use Path|Design", ]
sup_design$norm <- sup_design$award / sup_design$miles^tool$b
p2 <- ggplot(sup_design, aes(norm, 0)) +
  geom_jitter(height = 0.3, width = 0, colour = "#A6192E", size = 2) +
  geom_vline(xintercept = geomean(sup_design$norm), linewidth = 1) +
  geom_vline(xintercept = mean(sup_design$norm), linetype = "dashed") +
  scale_x_continuous(labels = function(x) paste0("$", format(x / 1000, big.mark = ","), "K")) +
  labs(title = "Most awards sit near the typical award",
       subtitle = "40 shared-use path design awards scaled to 1 mile; solid = typical (geometric mean), dashed = plain average",
       x = "Award scaled to a 1-mile project", y = NULL) +
  theme_minimal() + theme(axis.text.y = element_blank())
ggsave("output/shared_use_path_design_awards.png", p2, width = 8, height = 4, dpi = 200)

p3 <- ggplot(final, aes(award, estimate, colour = phase)) +
  geom_abline(linetype = "dashed") + geom_point(size = 2) +
  scale_x_log10(labels = scales::dollar) + scale_y_log10(labels = scales::dollar) +
  labs(title = "Estimated vs. actual award (each award estimated from the other 65)",
       x = "Actual award", y = "Estimate") + theme_minimal()
ggsave("output/estimated_vs_actual.png", p3, width = 7, height = 6, dpi = 200)

results <- final
results$first_version_estimate <- old$estimate
results$first_version_error_pct <- old$error_pct
results$inside_range <- inside
money <- c("award", "estimate", "low", "high", "first_version_estimate")
results[money] <- lapply(results[money], function(x) format(round(x), scientific = FALSE, trim = TRUE))
results$error_pct <- round(results$error_pct, 1)
results$first_version_error_pct <- round(results$first_version_error_pct, 1)
write.csv(results, "output/leave_one_out_results.csv", row.names = FALSE)
write.csv(data.frame(step = as.character(step_table$step),
                     median_error = round(step_table$median_error, 1)),
          "output/median_error_by_step.csv", row.names = FALSE)
write.csv(rate_table, "output/rate_table.csv", row.names = FALSE)
write.csv(data.frame(scenario = names(sim_summary), median_error = round(sim_summary, 1)),
          "output/simulation_results_SIMULATED.csv", row.names = FALSE)

cat("\nDone. Charts and CSV results are in the output folder.\n")
