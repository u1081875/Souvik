# Cox Proportional Hazards Regression in R
# Requires: survival, survminer (optional, for plotting)

install.packages(c("survival", "survminer"))  # run once if not already installed
library(survival)
library(survminer)

# ---------------------------------------------------------------
# 1. Load / prepare data
# ---------------------------------------------------------------
# Example uses the built-in 'lung' dataset from the survival package.
# Replace this with read.csv("your_data.csv") for your own data.
data(lung)

# time   : follow-up time (days)
# status : event indicator (1 = censored, 2 = dead) -> recode to 0/1
lung$status <- ifelse(lung$status == 2, 1, 0)

# Convert categorical predictors to factors
lung$sex <- factor(lung$sex, levels = c(1, 2), labels = c("Male", "Female"))
lung$ph.ecog <- factor(lung$ph.ecog)

# ---------------------------------------------------------------
# 2. Build the survival object
# ---------------------------------------------------------------
surv_obj <- Surv(time = lung$time, event = lung$status)

# ---------------------------------------------------------------
# 3. Fit the Cox proportional hazards model
# ---------------------------------------------------------------
cox_model <- coxph(surv_obj ~ age + sex + ph.ecog + wt.loss,
                    data = lung)

summary(cox_model)

# Hazard ratios with 95% confidence intervals
exp(cbind(HR = coef(cox_model), confint(cox_model)))

# ---------------------------------------------------------------
# 4. Check the proportional hazards assumption
# ---------------------------------------------------------------
ph_test <- cox.zph(cox_model)
print(ph_test)
ggcoxzph(ph_test)

# ---------------------------------------------------------------
# 5. Visualize adjusted survival curves
# ---------------------------------------------------------------
ggforest(cox_model, data = lung)

new_data <- data.frame(
  age     = c(60, 60),
  sex     = factor(c("Male", "Female"), levels = levels(lung$sex)),
  ph.ecog = factor(c("0", "0"), levels = levels(lung$ph.ecog)),
  wt.loss = c(0, 0)
)

fit_curve <- survfit(cox_model, newdata = new_data)
ggsurvplot(fit_curve, data = new_data, conf.int = TRUE,
           legend.labs = c("Male", "Female"),
           title = "Predicted Survival by Sex (Cox Model)")

# ---------------------------------------------------------------
# 6. Stepwise variable selection (optional)
# ---------------------------------------------------------------
cox_step <- step(cox_model, direction = "both")
summary(cox_step)
