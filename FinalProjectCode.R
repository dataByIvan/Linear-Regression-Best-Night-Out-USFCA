install.packages("glmnet", repos='http://cran.us.r-project.org')
install.packages("ISLR", repos='http://cran.us.r-project.org')
install.packages("ISLR2")
install.packages("MASS", repos='http://cran.us.r-project.org')
install.packages("lmtest")
library(ISLR2)
library(glmnet, quietly = TRUE)
library(ISLR, quietly = TRUE)
library(lmtest)
DF <- read.csv("HeightFix.csv", header = TRUE)
AltDF <- read.csv("model_clean.csv", header = TRUE)
SomeDF <- read.csv("model_bestnightout.csv", header = TRUE)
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

FinalDF <- read.csv("model_filled.csv", header = TRUE)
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

TempDF <- read.csv("temp_df_model.txt", header = TRUE)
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

NewDF <- read.csv("model_filled_new.csv", header = TRUE)
TestOLS <- lm(y ~ ., data = NewDF)
summary(TestOLS)
x <- model.matrix(y ~., data = NewDF)
y <- NewDF$y
