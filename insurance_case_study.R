# Insurance Risk Modeling Case Study
# Claim frequency: Poisson, negative binomial, ZIP, ZINB
# Claim severity: Gamma GLM with log link
# Pure premium = expected frequency x expected severity
#
# Synthetic motor portfolio: all data are simulated for teaching.
# Run from the repository root:  source("insurance_case_study.R")
# Output: printed results in the console + PNG plots in figures/

# ----------------------------- 0. Setup -----------------------------
required <- c("MASS", "pscl", "dplyr", "ggplot2", "tibble")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
invisible(lapply(required, library, character.only = TRUE))
set.seed(2026)

# ---------------------- 1. Simulate policy data ----------------------
n <- 12000
policy <- tibble(
  policy_id = seq_len(n),
  exposure = runif(n, 0.35, 1.00),
  driver_age = pmin(pmax(rnorm(n, 44, 13), 18), 85),
  vehicle_age = pmin(pmax(rnorm(n, 7, 4), 0), 25),
  annual_mileage = pmin(pmax(rnorm(n, 12500, 4200), 2500), 30000),
  territory = factor(sample(c("Urban", "Suburban", "Rural"), n, TRUE,
                            prob = c(0.40, 0.38, 0.22))),
  prior_claims = rpois(n, 0.35)
)

# Structural-zero component: probability of belonging to a low-risk /
# zero-claim state. This is a pedagogical data-generating assumption.
eta_zero <- -1.05 + 0.018 * (policy$driver_age - 40) -
  0.28 * (policy$territory == "Rural") - 0.32 * policy$prior_claims
p_structural_zero <- plogis(eta_zero)
is_structural_zero <- rbinom(n, 1, p_structural_zero)

# Count component: negative binomial claim process with exposure offset.
eta_count <- -2.05 +
  0.025 * (policy$driver_age - 40) +
  0.035 * policy$vehicle_age +
  0.000025 * (policy$annual_mileage - 10000) +
  0.42 * (policy$territory == "Urban") +
  0.22 * (policy$territory == "Suburban") +
  0.30 * policy$prior_claims + log(policy$exposure)
mu_count <- exp(eta_count)
size_nb <- 1.15
n_claims_component <- rnbinom(n, size = size_nb, mu = mu_count)
policy$n_claims <- ifelse(is_structural_zero == 1, 0L, n_claims_component)

# ---------------------- 2. Simulate claim severity -------------------
# Claim-level data are generated only for policies with >= 1 claim.
claim_rows <- policy[rep(seq_len(n), policy$n_claims), ]
claim_rows$claim_id <- seq_len(nrow(claim_rows))
eta_sev <- 7.55 +
  0.012 * (claim_rows$driver_age - 40) +
  0.018 * claim_rows$vehicle_age +
  0.000018 * (claim_rows$annual_mileage - 10000) +
  0.20 * (claim_rows$territory == "Urban") +
  0.10 * (claim_rows$territory == "Suburban") +
  0.07 * claim_rows$prior_claims
mean_severity <- exp(eta_sev)
shape_gamma <- 2.2
claim_rows$severity <- rgamma(nrow(claim_rows), shape = shape_gamma,
                              scale = mean_severity / shape_gamma)

# Mileage in thousands of miles for modelling: same information, but a
# coefficient on a sensible scale (avoids a near-singular Hessian in pscl).
policy$mileage_k <- policy$annual_mileage / 1000
claim_rows$mileage_k <- claim_rows$annual_mileage / 1000

# --------------------------- 3. Split data ---------------------------
train_ids <- sample(policy$policy_id, size = floor(0.70 * n))
train <- policy[policy$policy_id %in% train_ids, ]
test  <- policy[!policy$policy_id %in% train_ids, ]
claims_train <- claim_rows[claim_rows$policy_id %in% train_ids, ]
claims_test  <- claim_rows[!claim_rows$policy_id %in% train_ids, ]

freq_formula <- n_claims ~ driver_age + vehicle_age + mileage_k +
  territory + prior_claims + offset(log(exposure))

# ----------------------- 4. Frequency models ------------------------
fit_pois <- glm(freq_formula, family = poisson(link = "log"), data = train)
fit_nb <- MASS::glm.nb(freq_formula, data = train)

# In pscl::zeroinfl, the left formula is the count component and the
# right formula is the logit zero-inflation component.
# The count component goes left of "|" and the logit zero-inflation
# component goes right of it, written as ONE formula. (Two separate
# formula objects cannot be joined with "|".)
zi_formula <- n_claims ~ driver_age + vehicle_age + mileage_k +
  territory + prior_claims + offset(log(exposure)) |
  driver_age + territory + prior_claims
fit_zip <- pscl::zeroinfl(zi_formula, data = train,
                          dist = "poisson", link = "logit")
fit_zinb <- pscl::zeroinfl(zi_formula, data = train,
                           dist = "negbin", link = "logit")

# Mean claim count, including the probability of a structural zero.
pred_freq <- tibble(
  model = c("Poisson", "Negative binomial", "ZIP", "ZINB"),
  prediction = list(
    predict(fit_pois, newdata = test, type = "response"),
    predict(fit_nb, newdata = test, type = "response"),
    predict(fit_zip, newdata = test, type = "response"),
    predict(fit_zinb, newdata = test, type = "response")
  )
)
rmse <- function(y, yhat) sqrt(mean((y - yhat)^2))
mae <- function(y, yhat) mean(abs(y - yhat))
frequency_metrics <- tibble(
  model = pred_freq$model,
  RMSE = vapply(pred_freq$prediction, function(p) rmse(test$n_claims, p), numeric(1)),
  MAE = vapply(pred_freq$prediction, function(p) mae(test$n_claims, p), numeric(1))
)
print(frequency_metrics)

# AIC is useful for comparing likelihood-based fits to the same response
# and training sample; it is not a substitute for holdout validation.
frequency_aic <- AIC(fit_pois, fit_nb, fit_zip, fit_zinb)
print(frequency_aic)

# ------------- 4b. Testing for excess zeros (simulation) -------------
# Test statistic T = number of zero-claim policies (Fieberg 2024, Ch. 17).
# Simulate T under each fitted model, drawing coefficients from their
# estimated sampling distribution; p-value = P(T_sim >= T_obs).
zero_test <- function(fit, nsims = 2000, nb = FALSE) {
  X <- model.matrix(fit); off <- log(train$exposure)
  b <- MASS::mvrnorm(nsims, coef(fit), vcov(fit))
  if (nb) th <- rnorm(nsims, fit$theta, fit$SE.theta)
  sapply(seq_len(nsims), function(i) {
    mu <- exp(X %*% b[i, ] + off)
    y <- if (nb) rnbinom(length(mu), size = th[i], mu = mu) else rpois(length(mu), mu)
    sum(y == 0)
  })
}
T_obs <- sum(train$n_claims == 0)
zeros_pois <- zero_test(fit_pois)
zeros_nb <- zero_test(fit_nb, nb = TRUE)
cat("Observed zeros:", T_obs, "\n")
cat("Poisson p-value:", mean(zeros_pois >= T_obs), "\n")
cat("NB p-value:", mean(zeros_nb >= T_obs), "\n")

# ------------------------ 5. Severity model -------------------------
# Gamma regression is fitted to positive claim amounts only.
fit_gamma <- glm(
  severity ~ driver_age + vehicle_age + mileage_k + territory + prior_claims,
  family = Gamma(link = "log"), data = claims_train
)

claims_test$pred_severity <- predict(fit_gamma, newdata = claims_test,
                                     type = "response")
severity_metrics <- tibble(
  RMSE = rmse(claims_test$severity, claims_test$pred_severity),
  MAE = mae(claims_test$severity, claims_test$pred_severity),
  Mean_observed = mean(claims_test$severity),
  Mean_predicted = mean(claims_test$pred_severity)
)
print(severity_metrics)

# --------------------- 6. Pure premium prediction -------------------
# Use ZINB expected frequency and Gamma expected severity.
# Pure premium is quoted per exposure-YEAR, so predict the frequency with
# exposure set to 1 (otherwise it is the expected count over the policy's
# actual, shorter exposure and the premium is understated).
test_annual <- transform(test, exposure = 1)
test$pred_frequency <- predict(fit_zinb, newdata = test_annual, type = "response")
test$pred_severity <- predict(fit_gamma, newdata = test, type = "response")
test$pred_pure_premium <- test$pred_frequency * test$pred_severity

# Observed loss cost per earned exposure for each policy.
observed_loss <- aggregate(severity ~ policy_id, data = claims_test, sum)
names(observed_loss)[2] <- "total_loss"
test <- left_join(test, observed_loss, by = "policy_id")
test$total_loss[is.na(test$total_loss)] <- 0
test$observed_loss_cost <- test$total_loss / test$exposure

premium_metrics <- tibble(
  RMSE = rmse(test$observed_loss_cost, test$pred_pure_premium),
  MAE = mae(test$observed_loss_cost, test$pred_pure_premium),
  Mean_observed_loss_cost = mean(test$observed_loss_cost),
  Mean_predicted_pure_premium = mean(test$pred_pure_premium)
)
print(premium_metrics)

# ----------------------------- 7. Plots ------------------------------
# Claim frequency distribution
p1 <- ggplot(policy, aes(x = n_claims)) +
  geom_bar() +
  labs(title = "Annual claim count per policy", x = "Number of claims",
       y = "Number of policies") +
  theme_minimal()
print(p1)

# Positive claim severity distribution
p2 <- ggplot(claim_rows, aes(x = severity)) +
  geom_histogram(bins = 45) +
  labs(title = "Positive claim severity distribution", x = "Claim amount ($)",
       y = "Number of claims") +
  theme_minimal()
print(p2)

# Observed versus predicted pure premium
p3 <- ggplot(test, aes(x = pred_pure_premium, y = observed_loss_cost)) +
  geom_point(alpha = 0.25) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  coord_cartesian(xlim = quantile(test$pred_pure_premium, c(0, .99), na.rm = TRUE),
                  ylim = quantile(test$observed_loss_cost, c(0, .99), na.rm = TRUE)) +
  labs(title = "Holdout: observed loss cost vs predicted pure premium",
       x = "Predicted pure premium ($ per exposure year)",
       y = "Observed loss cost ($ per exposure year)") +
  theme_minimal()
print(p3)

# Save presentation-ready plots in the figures/ folder.
dir.create("figures", showWarnings = FALSE)
ggsave("figures/claim_frequency.png", p1, width = 8.5, height = 4.4, dpi = 200, bg = "white")
ggsave("figures/claim_severity.png", p2, width = 8.5, height = 4.4, dpi = 200, bg = "white")
ggsave("figures/pure_premium_holdout.png", p3, width = 8.5, height = 4.4, dpi = 200, bg = "white")

# Observed vs expected claim-count distribution on the holdout set
k <- 0:4
count_dist <- tibble(
  k = k,
  Observed = sapply(k, function(j) mean(test$n_claims == j)),
  Poisson = sapply(k, function(j) mean(dpois(j, predict(fit_pois, test, type = "response")))),
  NB = sapply(k, function(j) mean(dnbinom(j, size = fit_nb$theta,
                                           mu = predict(fit_nb, test, type = "response")))),
  ZIP = colMeans(predict(fit_zip, newdata = test, type = "prob"))[k + 1],
  ZINB = colMeans(predict(fit_zinb, newdata = test, type = "prob"))[k + 1]
)
print(count_dist)

# Calibration of the annual pure premium by decile of predicted risk
test$decile <- dplyr::ntile(test$pred_pure_premium, 10)
calibration <- test |>
  group_by(decile) |>
  summarise(predicted = mean(pred_pure_premium),
            observed = sum(total_loss) / sum(exposure), .groups = "drop")
print(calibration)
p4 <- ggplot(calibration, aes(x = decile)) +
  geom_col(aes(y = observed), fill = "grey75") +
  geom_line(aes(y = predicted), linewidth = 1) +
  geom_point(aes(y = predicted), size = 2) +
  scale_x_continuous(breaks = 1:10) +
  labs(title = "Holdout calibration by decile of predicted pure premium",
       x = "Decile of predicted pure premium",
       y = "$ per exposure year (bars: observed, line: predicted)") +
  theme_minimal()
print(p4)
ggsave("figures/pure_premium_calibration.png", p4, width = 8.5, height = 4.4, dpi = 200, bg = "white")

# ----------------------- 8. Example policy ---------------------------
example_policy <- data.frame(
  exposure = 1,
  driver_age = 30,
  vehicle_age = 8,
  annual_mileage = 15000,
  mileage_k = 15,
  territory = factor("Urban", levels = levels(policy$territory)),
  prior_claims = 1
)
example_freq <- predict(fit_zinb, newdata = example_policy, type = "response")
example_sev <- predict(fit_gamma, newdata = example_policy, type = "response")
example_pure_premium <- as.numeric(example_freq * example_sev)
cat("\nIllustrative policy\n")
cat("Expected annual claim frequency:", round(example_freq, 4), "\n")
cat("Expected severity conditional on a claim: $", round(example_sev, 2), "\n", sep = "")
cat("Expected pure premium: $", round(example_pure_premium, 2), "\n", sep = "")

# ---------------------------- 9. Notes -------------------------------
# 1) Synthetic data only; results are not market estimates.
# 2) ZIP/ZINB assume a latent zero-generating state. Consider hurdle models
#    if the substantive process is any claim vs positive counts.
# 3) Compare candidate models using diagnostics, calibration, and out-of-
#    sample performance, not AIC alone.
# 4) For production pricing, account for deductibles, limits, inflation,
#    expenses, reinsurance, credibility, regulation, and rate constraints.
