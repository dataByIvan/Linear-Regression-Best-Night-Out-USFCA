###############################################################################
# Q2 - PREDICTING ENJOYMENT: cross-validation check
#
# Question: do the survey predictors improve prediction of enjoyment (y, 0-10)
# compared with simply guessing the average rating?
#
# Model: the final no-neighborhood model (same data as the 3rd code block in
# FinalProjectCode.R): data/actual/actual_clean.csv with `neighborhood` dropped.
#
# Compared methods:
#   - Baseline: predict the training-set average rating for everyone
#   - OLS:      ordinary least squares on all predictors (no penalty)
#   - Ridge:    glmnet alpha = 0, lambda chosen by cross-validation (lambda.min)
#   - Lasso:    glmnet alpha = 1, lambda chosen by cross-validation (lambda.min)
#
# Part 1 repeats the original 50/50 train/test split with 100 different seeds,
#        to show how much a single split's result can vary.
# Part 2 uses nested, repeated 10-fold cross-validation: every person is in the
#        test fold once per repeat, and lambda is tuned only inside each
#        training fold, so test people never influence tuning.
#
# This is internal predictive validation. It says how well the predictors
# predict enjoyment for new respondents, not whether any factor causes it.
#
# Run from the root of the repo (the folder that contains data/).
# Takes about 1-2 minutes.
# Coding agent was used. 
###############################################################################

if (!requireNamespace("glmnet", quietly = TRUE)) {
  install.packages("glmnet", repos = "http://cran.us.r-project.org")
}
library(glmnet, quietly = TRUE)

# ---- Data: final no-neighborhood model ----
CV_DF <- read.csv("data/actual/actual_clean.csv", header = TRUE)
CV_DF <- CV_DF[, names(CV_DF) != "neighborhood"]  # <-- neighborhood dropped here

# Dummy-code the categorical variables once, using the category list from the
# full data. This uses only which categories exist (never anyone's rating), so
# no test information leaks, and it keeps every person even if their category
# is missing from a training fold. [, -1] removes model.matrix's intercept
# column, because glmnet and lm.fit add their own intercept.
CV_x <- model.matrix(y ~ ., data = CV_DF)[, -1]
CV_y <- CV_DF$y
CV_n <- nrow(CV_x)

# Fit a method on the training rows and return predictions for the test rows.
CV_predict <- function(train, test, method, inner_seed) {
  if (method == "Baseline") {
    return(rep(mean(CV_y[train]), length(test)))
  }
  if (method == "OLS") {
    fit <- lm.fit(cbind(1, CV_x[train, ]), CV_y[train])
    b <- fit$coefficients
    b[is.na(b)] <- 0  # a category missing from this training fold gets no effect
    return(as.vector(cbind(1, CV_x[test, , drop = FALSE]) %*% b))
  }
  alpha <- if (method == "Ridge") 0 else 1
  set.seed(inner_seed)
  cv <- cv.glmnet(CV_x[train, ], CV_y[train], alpha = alpha, nfolds = 10)
  as.vector(predict(cv, newx = CV_x[test, , drop = FALSE], s = "lambda.min"))
}

CV_methods <- c("Baseline", "OLS", "Ridge", "Lasso")

###############################################################################
# PART 1: the original 50/50 split, repeated with 100 different seeds
###############################################################################
set.seed(2026)
CV_split_seeds <- sample(1e5, 100)
CV_split_mspe <- t(sapply(CV_split_seeds, function(s) {
  set.seed(s)
  train <- sample(CV_n, CV_n / 2)
  test <- setdiff(1:CV_n, train)
  sapply(CV_methods, function(m) mean((CV_predict(train, test, m, s) - CV_y[test])^2))
}))

cat("\n== PART 1: test MSPE over 100 different 50/50 splits ==\n")
print(round(apply(CV_split_mspe, 2, quantile, c(0.05, 0.5, 0.95)), 2))
cat("\nPercent of splits where each method beats the baseline:\n")
print(round(100 * colMeans(CV_split_mspe[, -1] < CV_split_mspe[, "Baseline"])))

###############################################################################
# PART 2: nested, repeated 10-fold cross-validation (20 repeats)
###############################################################################
CV_repeats <- 20
CV_rep_mspe <- t(sapply(1:CV_repeats, function(r) {
  set.seed(r)
  fold <- sample(rep(1:10, length.out = CV_n))  # same outer folds for every method
  pred <- matrix(NA, CV_n, length(CV_methods), dimnames = list(NULL, CV_methods))
  for (k in 1:10) {
    test <- which(fold == k)
    train <- which(fold != k)
    for (m in CV_methods) {
      pred[test, m] <- CV_predict(train, test, m, inner_seed = r * 100 + k)
    }
  }
  colMeans((pred - CV_y)^2)  # pooled over all 10 folds for this repeat
}))

cat("\n== PART 2: nested repeated 10-fold CV, MSPE ==\n")
CV_summary <- rbind(
  mean_MSPE = colMeans(CV_rep_mspe),
  sd_across_repeats = apply(CV_rep_mspe, 2, sd),
  pct_better_than_baseline = 100 * (1 - colMeans(CV_rep_mspe) / mean(CV_rep_mspe[, "Baseline"]))
)
print(round(CV_summary, 3))
cat("\nRepeats (out of", CV_repeats, ") where each method beats the baseline:\n")
print(colSums(CV_rep_mspe[, -1] < CV_rep_mspe[, "Baseline"]))

# Interpretation (from our run):
# - Ridge predicts about 10% better than guessing the average and beats the
#   baseline in every repeat -> the predictors carry a small, real amount of
#   predictive information.
# - Lasso is slightly weaker and less consistent.
# - OLS without a penalty predicts WORSE than the average (overfitting with
#   ~36 predictors for 105 people) -> regularization was necessary.
# - Most of the variation in enjoyment is still not predictable from the survey.
