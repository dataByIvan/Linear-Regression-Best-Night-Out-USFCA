# Run this script from the root of the repo (the folder that contains data/).
# All data files are read from the data/ folder.

# Install any missing packages (only installs them the first time), then load them.
# glmnet = ridge/lasso, lmtest = Breusch-Pagan and Durbin-Watson tests.
for (pkg in c("glmnet", "lmtest")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "http://cran.us.r-project.org")
  }
}
library(glmnet, quietly = TRUE)
library(lmtest)

###############################################################################
# EARLY EXPLORATORY BLOCK -- DISABLED (kept for reference, does not run)
#
# This was our first modeling attempt. It is turned off with if (FALSE) because:
#   - data/HeightFix.csv is not in the repo.
#   - data/archive/model_bestnightout.csv calls the outcome `y`, but this code
#     expects a column named `score`, so the model fails.
# It is superseded by the blocks below.
###############################################################################
if (FALSE) {
DF <- read.csv("data/HeightFix.csv", header = TRUE)
AltDF <- read.csv("data/archive/model_clean.csv", header = TRUE)
SomeDF <- read.csv("data/archive/model_bestnightout.csv", header = TRUE)
DF <- DF[-c(1, 2), ]
PredictDF <- SomeDF[, -c(29:44)]
sum(is.na(PredictDF))
PredictDF <- na.omit(PredictDF)
OLS <- lm(score ~ ., data = PredictDF)
x <- model.matrix(score ~., data = PredictDF)[, -1]
y <- PredictDF$score
grid.lambda <- 10^seq(10, -2, length = 100)
ridge.model <- glmnet(x, y, alpha = 0, lambda = grid.lambda)
plot(ridge.model)
ridge.model$lambda[50]
coef(ridge.model)[, 50]
sqrt(sum(coef(ridge.model)[-1, 50]^2))
ell2.norm <- numeric()
for(i in 1:length(grid.lambda)){
  ell2.norm[i] <- sqrt(sum(coef(ridge.model)[-1, i]^2))
}
plot(x = grid.lambda, y = ell2.norm, xlab = expression(lambda), ylab = "L2 Norm", xlim = c(0,50))
set.seed(1)
train <- sample(1:nrow(x), nrow(x) / 2)
test <- (-train)
y.train <- y[train]
y.test <- y[test]
ridge.model.train <- glmnet(x[train, ], y.train, alpha = 0, lambda = grid.lambda)
set.seed(1)
cv.out <- cv.glmnet(x[train, ], y.train, alpha = 0)
plot(cv.out)
best.lambda <- cv.out$lambda.min
best.lambda
plot(cv.out)
abline(v = log(best.lambda), col = "blue", lwd = 2)
ridge.pred <- predict(ridge.model.train, s = best.lambda, newx = x[test, ])
mspe.ridge <- mean((ridge.pred - y.test)^2)
mspe.ridge
final.model <- glmnet(x, y, alpha = 0, lambda = best.lambda)
Coef.Ridge <- coef(final.model)[1:233, ]
Coef.Ridge
lasso.model <- glmnet(x, y, alpha = 1, lambda = grid.lambda)
lasso.model.train <- glmnet(x[train, ], y.train, alpha = 1, lambda = grid.lambda)
set.seed(1)
cv.out <- cv.glmnet(x[train, ], y.train, alpha = 1)
best.lambda <- cv.out$lambda.min
lasso.pred <- predict(lasso.model.train, s = best.lambda, newx = x[test,])
mspe.lasso <- mean((lasso.pred - y.test)^2)
mspe.lasso
final.model <- glmnet(x, y, alpha = 1, lambda = best.lambda)
Coef.Lasso <- coef(final.model)[1:233,]
Coef.Lasso
which(Coef.Lasso > 0)
shapiro_result <- shapiro.test(OLS$residuals)
shapiro_result
} # end of disabled early exploratory block



# Start running from here for final project
FinalDF <- read.csv("data/archive/model_filled.csv", header = TRUE)
TestOLS <- lm(y ~ ., data = FinalDF)
x <- model.matrix(y ~., data = FinalDF)
y <- FinalDF$y
grid.lambda <- 10^seq(10, -2, length = 100)
ridge.model <- glmnet(x, y, alpha = 0, lambda = grid.lambda)
plot(ridge.model)
ridge.model$lambda[50]
coef(ridge.model)[, 50]
sqrt(sum(coef(ridge.model)[-1, 50]^2))
ell2.norm <- numeric()
for(i in 1:length(grid.lambda)){
  ell2.norm[i] <- sqrt(sum(coef(ridge.model)[-1, i]^2))
}
plot(x = grid.lambda, y = ell2.norm, xlab = expression(lambda), ylab = "L2 Norm", xlim = c(0,50))
set.seed(1)
train <- sample(1:nrow(x), nrow(x) / 2)
test <- (-train)
y.train <- y[train]
y.test <- y[test]
ridge.model.train <- glmnet(x[train, ], y.train, alpha = 0, lambda = grid.lambda)
set.seed(1)
cv.out <- cv.glmnet(x[train, ], y.train, alpha = 0)
plot(cv.out)
best.lambda <- cv.out$lambda.min
best.lambda
plot(cv.out)
abline(v = log(best.lambda), col = "blue", lwd = 2)
ridge.pred <- predict(ridge.model.train, s = best.lambda, newx = x[test, ])
mspe.ridge <- mean((ridge.pred - y.test)^2)
mspe.ridge
final.model <- glmnet(x, y, alpha = 0, lambda = best.lambda)
Coef.Ridge <- coef(final.model)[1:92, ]
Coef.Ridge
lasso.model <- glmnet(x, y, alpha = 1, lambda = grid.lambda)
lasso.model.train <- glmnet(x[train, ], y.train, alpha = 1, lambda = grid.lambda)
set.seed(1)
cv.out <- cv.glmnet(x[train, ], y.train, alpha = 1)
best.lambda <- cv.out$lambda.min
lasso.pred <- predict(lasso.model.train, s = best.lambda, newx = x[test,])
mspe.lasso <- mean((lasso.pred - y.test)^2)
mspe.lasso
final.model <- glmnet(x, y, alpha = 1, lambda = best.lambda)
Coef.Lasso <- coef(final.model)[1:92,]
Coef.Lasso
which(Coef.Lasso > 0 | Coef.Lasso < 0) # 4 coefs are larger than 0: Intercept, finance, hours_out, education_ranking
shapiro_result <- shapiro.test(TestOLS$residuals)
shapiro_result #p-value=0.004 so normality does not hold
bp_results <- bptest(TestOLS)
bp_results #p-value=0.2564 so constant variance is possible 
hats <- as.data.frame(hatvalues(TestOLS))
indx.high.leverage <- which(hatvalues(TestOLS) > 2*92/103)
indx.high.leverage # 0 leverage points
infl_tab <- influence.measures(TestOLS)
global_influence_measures <- infl_tab$infmat
global_influence_measures <- global_influence_measures[, 93:96]
global_is_influential <- infl_tab$is.inf
global_is_influential <- global_is_influential[, 93:96]
sum(global_is_influential[, 4]) # 0 influential points
which(rowSums(global_is_influential[, 1:3]) >= 2) # 0 points with 2 or more influential indicators 

# First code block run ends here. 


# 2nd code block starts here.

TempDF <- read.csv("data/actual/actual_clean.csv", header = TRUE)
TempOLS <- lm(y ~ ., data = TempDF)
x <- model.matrix(y ~., data = TempDF)
y <- TempDF$y
grid.lambda <- 10^seq(10, -2, length = 100)
ridge.model <- glmnet(x, y, alpha = 0, lambda = grid.lambda)
plot(ridge.model)
ridge.model$lambda[50]
coef(ridge.model)[, 50]
sqrt(sum(coef(ridge.model)[-1, 50]^2))
ell2.norm <- numeric()
for(i in 1:length(grid.lambda)){
  ell2.norm[i] <- sqrt(sum(coef(ridge.model)[-1, i]^2))
}
plot(x = grid.lambda, y = ell2.norm, xlab = expression(lambda), ylab = "L2 Norm", xlim = c(0,50))
set.seed(1)
train <- sample(1:nrow(x), nrow(x) / 2)
test <- (-train)
y.train <- y[train]
y.test <- y[test]
ridge.model.train <- glmnet(x[train, ], y.train, alpha = 0, lambda = grid.lambda)
set.seed(1)
cv.out <- cv.glmnet(x[train, ], y.train, alpha = 0)
plot(cv.out)
best.lambda <- cv.out$lambda.min
best.lambda
plot(cv.out)
abline(v = log(best.lambda), col = "blue", lwd = 2)
ridge.pred <- predict(ridge.model.train, s = best.lambda, newx = x[test, ])
ridge_residuals <- y.test - ridge.pred
ridge_residuals_vec <- as.vector(ridge_residuals)
ridgescaledbp <- (ridge_residuals_vec^2)/ mean(ridge_residuals_vec^2)
ridge_testmodel <- lm(ridgescaledbp ~ as.matrix(x[test, ]))
bp_stat_ridge <- sum((fitted(ridge_testmodel) - mean(ridgescaledbp))^2) / 2
df <- ncol(x[test, ])
p_val_ridge <- pchisq(bp_stat_ridge, df = df, lower.tail = FALSE)
cat("BP =", bp_stat_ridge, "df =", df, "p-value =", p_val_ridge, "\n")
shapiro_result_ridge <- shapiro.test(ridge_residuals)
shapiro_result_ridge
mspe.ridge <- mean((ridge.pred - y.test)^2)
mspe.ridge
final.model <- glmnet(x, y, alpha = 0, lambda = best.lambda)
Coef.Ridge <- coef(final.model)[1:63, ]
Coef.Ridge
lasso.model <- glmnet(x, y, alpha = 1, lambda = grid.lambda)
lasso.model.train <- glmnet(x[train, ], y.train, alpha = 1, lambda = grid.lambda)
set.seed(1)
cv.out <- cv.glmnet(x[train, ], y.train, alpha = 1)
best.lambda <- cv.out$lambda.min
lasso.pred <- predict(lasso.model.train, s = best.lambda, newx = x[test,])
lasso_residuals <- y.test - lasso.pred
shapiro_result_lasso <- shapiro.test(lasso_residuals)
shapiro_result_lasso
lasso_residuals_vec <- as.vector(lasso_residuals)
Scaledbp <- (lasso_residuals_vec^2)/ mean(lasso_residuals_vec^2)
lasso_testmodel <- lm(Scaledbp ~ as.matrix(x[test, ]))
bp_stat_lasso <- sum((fitted(lasso_testmodel) - mean(Scaledbp))^2) / 2
df <- ncol(x[test, ])
p_val_lasso <- pchisq(bp_stat_lasso, df = df, lower.tail = FALSE)
cat("BP =", bp_stat_lasso, "df =", df, "p-value =", p_val_lasso, "\n")
mspe.lasso <- mean((lasso.pred - y.test)^2)
mspe.lasso
final.model <- glmnet(x, y, alpha = 1, lambda = best.lambda)
Coef.Lasso <- coef(final.model)[1:63,]
Coef.Lasso
which(Coef.Lasso > 0 | Coef.Lasso < 0)
shapiro_result <- shapiro.test(TempOLS$residuals)
shapiro_result# p-value is 0.03 so normality does not hold
bp_results <- bptest(TempOLS)
bp_results # p-value is 0.5 so constant variance is likely
hats <- as.data.frame(hatvalues(TempOLS))
indx.high.leverage <- which(hatvalues(TempOLS) > 2*63/105)
indx.high.leverage # 0 leverage points
infl_tab <- influence.measures(TempOLS)
global_influence_measures <- infl_tab$infmat
global_influence_measures <- global_influence_measures[, 64:67]
global_is_influential <- infl_tab$is.inf
global_is_influential <- global_is_influential[, 64:67]
sum(global_is_influential[, 4]) 
which(rowSums(global_is_influential[, 1:3]) >= 2)

# 2nd code block ends here.

###############################################################################
# 3rd code block starts here: NO-NEIGHBORHOOD MODEL (OLS, Ridge, and Lasso)
#
# Same data and same steps as the 2nd code block (actual_clean.csv), but the
# `neighborhood` column is DROPPED before fitting.
#
# Why: neighborhood has 29 categories for 105 people, and most categories have
# only 1 person. Each of those gets its own dummy variable, which fits that one
# person perfectly (18 people had leverage = 1 in the 2nd block). Those
# coefficients can't be estimated in any meaningful way, they use up degrees
# of freedom, and they crowd out the variables we actually care about.
# `location_binned` (where the night was spent) is KEPT, because dropping it
# made the models worse.
#
# Run this block after the library() lines. It does not depend on the 1st or
# 2nd blocks.
###############################################################################
NoNbhdDF <- read.csv("data/actual/actual_clean.csv", header = TRUE)
NoNbhdDF <- NoNbhdDF[, names(NoNbhdDF) != "neighborhood"]  # <-- neighborhood dropped here

# ---- OLS on all remaining variables (no neighborhood) ----
NoNbhdOLS <- lm(y ~ ., data = NoNbhdDF)
summary(NoNbhdOLS) # F-test p = 0.017 -> reject H0 (at least one factor is associated with enjoyment)

# Permutation F-test: re-checks the overall F-test without assuming normal errors.
# Shuffles y 2000 times and counts how often a random F is as large as ours.
set.seed(1)
F.obs <- summary(NoNbhdOLS)$fstatistic[1]
F.perm <- replicate(2000, {
  shuffled <- NoNbhdDF
  shuffled$y <- sample(shuffled$y)
  summary(lm(y ~ ., data = shuffled))$fstatistic[1]
})
mean(c(F.perm, F.obs) >= F.obs) # permutation p = 0.023 -> still reject H0

# ---- OLS assumption checks (no neighborhood) ----
shapiro.test(NoNbhdOLS$residuals) # p = 0.08 -> normality is acceptable (it failed with neighborhood)
bptest(NoNbhdOLS)                 # p = 0.11 -> constant variance is acceptable
dwtest(NoNbhdOLS)                 # independence of errors
sum(hatvalues(NoNbhdOLS) > 0.999) # 1 person fit exactly (was 18 with neighborhood)
sum(cooks.distance(NoNbhdOLS) > 1, na.rm = TRUE) # 0 influential points
plot(NoNbhdOLS$fitted.values, NoNbhdOLS$residuals, xlab = "Fitted", ylab = "Residuals",
     main = "No-neighborhood OLS: residuals vs fitted")
abline(h = 0, col = "red")
qqnorm(NoNbhdOLS$residuals); qqline(NoNbhdOLS$residuals)

# ---- Ridge and Lasso (no neighborhood), same 50/50 split and seed as the 2nd block ----
NoNbhd_x <- model.matrix(y ~ ., data = NoNbhdDF)
NoNbhd_y <- NoNbhdDF$y
grid.lambda <- 10^seq(10, -2, length = 100)
set.seed(1)
NoNbhd_train <- sample(1:nrow(NoNbhd_x), nrow(NoNbhd_x) / 2)
NoNbhd_test <- (-NoNbhd_train)
NoNbhd_y.train <- NoNbhd_y[NoNbhd_train]
NoNbhd_y.test <- NoNbhd_y[NoNbhd_test]

# Baseline: predict every test person with the training average (no predictors).
# A model is only useful if its MSPE is lower than this.
NoNbhd_mspe.baseline <- mean((NoNbhd_y.test - mean(NoNbhd_y.train))^2)
NoNbhd_mspe.baseline # 2.95

# Ridge
NoNbhd_ridge.train <- glmnet(NoNbhd_x[NoNbhd_train, ], NoNbhd_y.train, alpha = 0, lambda = grid.lambda)
set.seed(1)
NoNbhd_cv.ridge <- cv.glmnet(NoNbhd_x[NoNbhd_train, ], NoNbhd_y.train, alpha = 0)
plot(NoNbhd_cv.ridge)
NoNbhd_lambda.ridge <- NoNbhd_cv.ridge$lambda.min
NoNbhd_ridge.pred <- predict(NoNbhd_ridge.train, s = NoNbhd_lambda.ridge, newx = NoNbhd_x[NoNbhd_test, ])
NoNbhd_mspe.ridge <- mean((NoNbhd_ridge.pred - NoNbhd_y.test)^2)
NoNbhd_mspe.ridge # 2.54 -> about 14% better than the baseline (was 2.74 with neighborhood)
NoNbhd_ridge.final <- glmnet(NoNbhd_x, NoNbhd_y, alpha = 0, lambda = NoNbhd_lambda.ridge)
coef(NoNbhd_ridge.final)

# Lasso
NoNbhd_lasso.train <- glmnet(NoNbhd_x[NoNbhd_train, ], NoNbhd_y.train, alpha = 1, lambda = grid.lambda)
set.seed(1)
NoNbhd_cv.lasso <- cv.glmnet(NoNbhd_x[NoNbhd_train, ], NoNbhd_y.train, alpha = 1)
plot(NoNbhd_cv.lasso)
NoNbhd_lambda.lasso <- NoNbhd_cv.lasso$lambda.min
NoNbhd_lasso.pred <- predict(NoNbhd_lasso.train, s = NoNbhd_lambda.lasso, newx = NoNbhd_x[NoNbhd_test, ])
NoNbhd_mspe.lasso <- mean((NoNbhd_lasso.pred - NoNbhd_y.test)^2)
NoNbhd_mspe.lasso # 2.86 -> only slightly better than the baseline
NoNbhd_lasso.final <- glmnet(NoNbhd_x, NoNbhd_y, alpha = 1, lambda = NoNbhd_lambda.lasso)
NoNbhd_Coef.Lasso <- coef(NoNbhd_lasso.final)[, 1]
NoNbhd_Coef.Lasso[NoNbhd_Coef.Lasso != 0] # variables Lasso kept (financial_security, hours_out,
                                          # education_ranking, nightlife, tipsy, with_partner, Wednesday, ...)

# Ridge/Lasso residual checks. Breusch-Pagan here regresses the scaled squared
# residuals on the predictions (df = 1), because regressing on all ~37 columns
# with only 53 test people leaves almost no degrees of freedom.
NoNbhd_bp <- function(pred, resid) {
  scaled <- as.vector(resid)^2 / mean(as.vector(resid)^2)
  aux <- lm(scaled ~ as.vector(pred))
  stat <- sum((fitted(aux) - mean(scaled))^2) / 2
  c(BP = stat, p.value = pchisq(stat, df = 1, lower.tail = FALSE))
}
NoNbhd_ridge.resid <- NoNbhd_y.test - NoNbhd_ridge.pred
NoNbhd_lasso.resid <- NoNbhd_y.test - NoNbhd_lasso.pred
shapiro.test(NoNbhd_ridge.resid)
NoNbhd_bp(NoNbhd_ridge.pred, NoNbhd_ridge.resid)
shapiro.test(NoNbhd_lasso.resid)
NoNbhd_bp(NoNbhd_lasso.pred, NoNbhd_lasso.resid)

# 3rd code block (no-neighborhood model) ends here.
###############################################################################

###############################################################################
# UNFINISHED BLOCK -- DISABLED (kept for reference, does not run)
# data/model_filled_new.csv is not in the repo, so this block is turned off.
###############################################################################
if (FALSE) {
NewDF <-read.csv("data/model_filled_new.csv", header = TRUE)
TestOLS <- lm(y ~ ., data = NewDF)
summary(TestOLS)
x <- model.matrix(y ~., data = NewDF)
y <- NewDF$y
} # end of disabled unfinished block

