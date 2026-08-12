# ===============================================================
# Cox Proportional Hazards Regression in R
# ---------------------------------------------------------------
# Fits a Cox PH model, checks the proportional-hazards assumption,
# runs diagnostics, predicts adjusted survival curves, and shows
# the usual extensions (stratification, time-varying effects,
# robust SEs, non-linear terms).
#
# Runs end-to-end with `Rscript cox_regression.R`. Figures are
# written to ./cox_output/ so it also works without a screen.
# ===============================================================

# ---------------------------------------------------------------
# 0. Packages
# ---------------------------------------------------------------
# Run once, if needed (kept out of the main flow so re-running the
# script does not reinstall anything):
#   install.packages(c("survival", "survminer"))

library(survival)

# survminer only adds prettier plots; the script falls back to
# base-R graphics when it is not installed.
has_survminer <- requireNamespace("survminer", quietly = TRUE)
if (has_survminer) library(survminer)

out_dir <- "cox_output"
dir.create(out_dir, showWarnings = FALSE)

# ---------------------------------------------------------------
# 1. Load / prepare data
# ---------------------------------------------------------------
# Example uses the built-in 'lung' dataset from the survival package.
# For your own data:
#   dat <- read.csv("your_data.csv")
# and make sure you have (a) a follow-up time, (b) a 0/1 event
# indicator, (c) your predictors as numeric or factor.
lung <- survival::lung

# time   : follow-up time (days)
# status : event indicator (1 = censored, 2 = dead) -> recode to 0/1
#          Cox models expect 1 = event, 0 = censored.
lung$status <- ifelse(lung$status == 2, 1, 0)

# Categorical predictors must be factors, with the reference level
# first (relevel() if you want a different baseline).
lung$sex     <- factor(lung$sex, levels = c(1, 2), labels = c("Male", "Female"))
lung$ph.ecog <- factor(lung$ph.ecog)

# Keep only the modelling variables and drop incomplete rows up
# front. This matters: coxph() silently drops rows with NAs, and
# anything that compares nested models afterwards (step(), anova(),
# LRTs) then fails with "number of rows in use has changed".
vars <- c("time", "status", "age", "sex", "ph.ecog", "wt.loss", "inst")
dat  <- na.omit(lung[, vars])

cat("Rows:", nrow(dat), "of", nrow(lung),
    "| events:", sum(dat$status), "\n\n")

# Rule of thumb: keep the number of covariates below events / 10.
cat("Events per covariate budget:", floor(sum(dat$status) / 10), "\n\n")

# ---------------------------------------------------------------
# 2. Survival object
# ---------------------------------------------------------------
# Surv(time, event) for right-censored data.
# Surv(tstart, tstop, event) for interval / time-varying data.
#
# Build it inside the model formula rather than as a separate
# object: coxph() then keeps a proper terms/data reference, which
# survfit(), predict() and step() all need.
surv_formula <- Surv(time, status) ~ age + sex + ph.ecog + wt.loss

# Descriptive first: unadjusted Kaplan-Meier by sex + log-rank test.
km_fit <- survfit(Surv(time, status) ~ sex, data = dat)
print(km_fit)
print(survdiff(Surv(time, status) ~ sex, data = dat))

png(file.path(out_dir, "01_kaplan_meier.png"), width = 800, height = 600)
plot(km_fit, col = c("steelblue", "tomato"), lwd = 2,
     xlab = "Days", ylab = "Survival probability",
     main = "Kaplan-Meier by sex")
legend("topright", levels(dat$sex), col = c("steelblue", "tomato"), lwd = 2)
dev.off()

# ---------------------------------------------------------------
# 3. Fit the Cox proportional hazards model
# ---------------------------------------------------------------
# ties = "efron" is the default and the best general choice
# ("breslow" is faster, "exact" for heavily tied discrete times).
cox_model <- coxph(surv_formula, data = dat,
                   ties = "efron", x = TRUE, y = TRUE)

print(summary(cox_model))

# Hazard ratios with 95% CIs, tidied into a table.
hr_table <- data.frame(
  term     = names(coef(cox_model)),
  HR       = exp(coef(cox_model)),
  lower_95 = exp(confint(cox_model))[, 1],
  upper_95 = exp(confint(cox_model))[, 2],
  p_value  = summary(cox_model)$coefficients[, "Pr(>|z|)"],
  row.names = NULL
)
print(hr_table, digits = 3)

# HR > 1 -> higher hazard (worse survival) per one-unit increase.
# HR < 1 -> protective. The CI, not the point estimate, is the story.

# Global fit statistics
cat("\nAIC:", AIC(cox_model),
    "\nConcordance (C-index):", summary(cox_model)$concordance[1], "\n\n")

# ---------------------------------------------------------------
# 4. Check the proportional hazards assumption
# ---------------------------------------------------------------
# cox.zph() tests whether the scaled Schoenfeld residuals trend
# with time. p < 0.05 for a term (or GLOBAL) = PH is violated.
ph_test <- cox.zph(cox_model)
print(ph_test)

# The plots matter more than the p-values: look for a flat line.
png(file.path(out_dir, "02_ph_assumption.png"), width = 1000, height = 800)
op <- par(mfrow = c(2, 2))
plot(ph_test)
par(op)
dev.off()

if (has_survminer) {
  ggsave(file.path(out_dir, "02b_ph_assumption_ggplot.png"),
         plot = ggcoxzph(ph_test)[[1]], width = 7, height = 5, dpi = 120)
}

# If PH is violated for a covariate, the options are:
#   - stratify on it              (section 8a)
#   - let its effect vary in time (section 8b)
#   - add an interaction with a time transform

# ---------------------------------------------------------------
# 5. Residual diagnostics
# ---------------------------------------------------------------
# Deviance residuals: outliers / poorly predicted subjects.
# dfbeta:             influential observations, per coefficient.
# Martingale vs a continuous covariate: functional form (is the
#                     linear-in-log-hazard assumption reasonable?).
png(file.path(out_dir, "03_residuals.png"), width = 1000, height = 800)
op <- par(mfrow = c(2, 2))

plot(predict(cox_model), residuals(cox_model, type = "deviance"),
     xlab = "Linear predictor", ylab = "Deviance residual",
     main = "Outliers"); abline(h = 0, lty = 2)

dfb <- residuals(cox_model, type = "dfbeta")
plot(dfb[, 1], type = "h", ylab = "dfbeta (age)",
     main = "Influence on age coefficient"); abline(h = 0, lty = 2)

mart <- residuals(cox_model, type = "martingale")
plot(dat$age, mart, xlab = "Age", ylab = "Martingale residual",
     main = "Functional form: age")
lines(lowess(dat$age, mart), col = "tomato", lwd = 2); abline(h = 0, lty = 2)

plot(dat$wt.loss, mart, xlab = "Weight loss", ylab = "Martingale residual",
     main = "Functional form: wt.loss")
lines(lowess(dat$wt.loss, mart), col = "tomato", lwd = 2); abline(h = 0, lty = 2)

par(op)
dev.off()

# Multicollinearity check on the model matrix.
cat("Correlation of numeric predictors:\n")
print(round(cor(dat[, c("age", "wt.loss")]), 3))

# ---------------------------------------------------------------
# 6. Predictions and adjusted survival curves
# ---------------------------------------------------------------
# Risk score for each subject (relative to the sample mean).
dat$risk_score <- predict(cox_model, type = "risk")
cat("\nRisk score quantiles:\n")
print(round(quantile(dat$risk_score), 3))

# Baseline cumulative hazard.
bh <- basehaz(cox_model, centered = TRUE)
cat("\nBaseline cumulative hazard (first rows):\n")
print(head(bh))

# Adjusted curves: vary sex, hold everything else fixed. Every
# covariate in the model must appear in newdata, with the same
# factor levels, or survfit() will refuse (or silently use means).
new_data <- data.frame(
  age     = 60,
  sex     = factor(c("Male", "Female"), levels = levels(dat$sex)),
  ph.ecog = factor("0", levels = levels(dat$ph.ecog)),
  wt.loss = 0
)

fit_curve <- survfit(cox_model, newdata = new_data)

png(file.path(out_dir, "04_adjusted_survival.png"), width = 800, height = 600)
plot(fit_curve, col = c("steelblue", "tomato"), lwd = 2, conf.int = TRUE,
     xlab = "Days", ylab = "Survival probability",
     main = "Cox-adjusted survival, age 60 / ECOG 0 / no weight loss")
legend("topright", c("Male", "Female"),
       col = c("steelblue", "tomato"), lwd = 2)
dev.off()

# Median survival and fixed-horizon estimates for those profiles.
print(summary(fit_curve, times = c(180, 365))$surv)

if (has_survminer) {
  ggsave(file.path(out_dir, "05_forest.png"),
         plot = ggforest(cox_model, data = dat), width = 8, height = 6, dpi = 120)
  ggsave(file.path(out_dir, "06_adjusted_survival_ggplot.png"),
         plot = ggsurvplot(fit_curve, data = new_data, conf.int = TRUE,
                           legend.labs = c("Male", "Female"),
                           ggtheme = theme_minimal(),
                           title = "Predicted survival by sex")$plot,
         width = 8, height = 6, dpi = 120)
}

# ---------------------------------------------------------------
# 7. Model comparison / variable selection
# ---------------------------------------------------------------
# Sequential likelihood-ratio tests for the terms in the model.
print(anova(cox_model))

# Explicit LRT between two nested models (fit on the same rows).
cox_reduced <- coxph(Surv(time, status) ~ age + sex, data = dat)
print(anova(cox_reduced, cox_model))

# Stepwise AIC selection. Works now only because `dat` is complete
# cases; on data with NAs step() errors out.
cox_step <- step(cox_model, direction = "both", trace = 0)
cat("\nStepwise-selected model:\n")
print(formula(cox_step))
print(summary(cox_step))

# Caveat: stepwise selection biases p-values and CIs. Prefer a
# model driven by subject knowledge, or a penalized fit
# (glmnet::cv.glmnet(family = "cox")) when you must screen many
# candidate predictors.

# ---------------------------------------------------------------
# 8. Extensions
# ---------------------------------------------------------------
# 8a. Stratified Cox — allows a separate baseline hazard per
#     stratum. Use when a variable violates PH and you do not need
#     its hazard ratio (strata terms get no coefficient).
cox_strata <- coxph(Surv(time, status) ~ age + ph.ecog + wt.loss + strata(sex),
                    data = dat)
cat("\n--- Stratified on sex ---\n")
print(summary(cox_strata))

# 8b. Time-varying coefficient — split follow-up at cut points and
#     estimate a separate effect in each interval. Note the model
#     switches to the (tstart, time, status) counting-process form.
dat_split <- survSplit(Surv(time, status) ~ ., data = dat,
                       cut = c(180, 365), episode = "tgroup", id = "id")
cox_tv <- coxph(Surv(tstart, time, status) ~ age + ph.ecog + wt.loss +
                  sex:strata(tgroup),
                data = dat_split)
cat("\n--- Time-varying effect of sex (0-180 / 180-365 / 365+ days) ---\n")
print(summary(cox_tv))

# 8c. Robust / cluster-robust standard errors — for correlated
#     observations (here: patients within the same institution).
cox_robust <- coxph(surv_formula, data = dat, cluster = inst)
cat("\n--- Cluster-robust SEs by institution ---\n")
print(summary(cox_robust))

# 8d. Non-linear covariate effect via a penalized spline, when the
#     martingale residuals in section 5 show curvature.
cox_spline <- coxph(Surv(time, status) ~ pspline(age, df = 4) + sex +
                      ph.ecog + wt.loss,
                    data = dat)
cat("\n--- Penalized spline on age ---\n")
print(cox_spline)

# ---------------------------------------------------------------
# 9. Export results
# ---------------------------------------------------------------
write.csv(hr_table, file.path(out_dir, "hazard_ratios.csv"), row.names = FALSE)
saveRDS(cox_model, file.path(out_dir, "cox_model.rds"))

cat("\nDone. Tables and figures written to ./", out_dir, "/\n", sep = "")
