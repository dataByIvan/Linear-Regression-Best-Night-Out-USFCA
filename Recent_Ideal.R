install.packages("glmnet", repos='http://cran.us.r-project.org')
install.packages("ISLR", repos='http://cran.us.r-project.org')
install.packages("ISLR2")
install.packages("MASS", repos='http://cran.us.r-project.org')
install.packages("lmtest")
library(ISLR2)
library(glmnet, quietly = TRUE)
library(ISLR, quietly = TRUE)
library(lmtest)

TempDF <- read.csv("actual_clean.csv", header = TRUE)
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
cv.out$glmnet.fit$dev.ratio[which(cv.out$glmnet.fit$lambda == cv.out$lambda.min)] #Rsq for Ridge
ridge_residuals <- y.test - ridge.pred
ridge_residuals_vec <- as.vector(ridge_residuals)
plot(ridge.pred, ridge_residuals)
cor(ridge.pred, ridge_residuals)
ridgescaledbp <- (ridge_residuals_vec^2)/ mean(ridge_residuals_vec^2)
ridge_testmodel <- lm(ridgescaledbp ~ as.matrix(x[test, ]))
bp_stat_ridge <- sum((fitted(ridge_testmodel) - mean(ridgescaledbp))^2) / 2
df <- ncol(x[test, ])
p_val_ridge <- pchisq(bp_stat_ridge, df = df, lower.tail = FALSE)
cat("BP =", bp_stat_ridge, "df =", df, "p-value =", p_val_ridge, "\n")
# p-value of 0.64 so constant variance is possible
shapiro_result_ridge <- shapiro.test(ridge_residuals)
shapiro_result_ridge # p-value of 0.01 so normality does not hold.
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
cv.out$glmnet.fit$dev.ratio[which(cv.out$glmnet.fit$lambda == cv.out$lambda.min)] #Rsq for Lasso
plot(lasso.pred, lasso_residuals)
cor(lasso.pred, lasso_residuals) # s= 0.246503
shapiro_result_lasso <- shapiro.test(lasso_residuals)
shapiro_result_lasso # p-value of 0.02 so normality does not hold.
qqnorm(lasso_residuals)
lasso_residuals_vec <- as.vector(lasso_residuals)
Scaledbp <- (lasso_residuals_vec^2)/ mean(lasso_residuals_vec^2)
lasso_testmodel <- lm(Scaledbp ~ as.matrix(x[test, ]))
bp_stat_lasso <- sum((fitted(lasso_testmodel) - mean(Scaledbp))^2) / 2
df <- ncol(x[test, ])
p_val_lasso <- pchisq(bp_stat_lasso, df = df, lower.tail = FALSE)
cat("BP =", bp_stat_lasso, "df =", df, "p-value =", p_val_lasso, "\n")
# p-value of 0.57 so constant variance is possible.
# plot also supports constant variance
mspe.lasso <- mean((lasso.pred - y.test)^2)
mspe.lasso
final.model <- glmnet(x, y, alpha = 1, lambda = best.lambda)
Coef.Lasso <- coef(final.model)[1:63,]
Coef.Lasso
which(Coef.Lasso > 0 | Coef.Lasso < 0)
OLS.pred <- predict(TempOLS, newx = x)
plot(OLS.pred, TempOLS$residuals)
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
sum(na.omit(global_is_influential[, 4])) # 0 influence points
which(rowSums(na.omit(global_is_influential[, 1:3])) >= 2) # 0 possible outliers










 
idealdf <- read.csv("ideal_model.csv", header = TRUE)
idealOLS <- lm(y ~ ., data = idealdf)
summary(idealOLS)
NewIdealdf <- read.csv("ideal_model_peter.csv", header = TRUE)
NewIdealOLS <- lm(y ~ ., data = NewIdealdf)
summary(NewIdealOLS) # p-value of 0.06 so safe to say coefs are not 0
Ideal_x <- model.matrix(y ~., data = NewIdealdf)
Ideal_y <- NewIdealdf$y
grid.lambda <- 10^seq(10, -2, length = 100)
ridge.model <- glmnet(Ideal_x, Ideal_y, alpha = 0, lambda = grid.lambda)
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
train <- sample(1:nrow(Ideal_x), nrow(Ideal_x) / 2)
test <- (-train)
Ideal_y.train <- Ideal_y[train]
Ideal_y.test <- Ideal_y[test]
Ideal_ridge.model.train <- glmnet(Ideal_x[train, ], Ideal_y.train, alpha = 0, lambda = grid.lambda)
set.seed(1)
cv.out <- cv.glmnet(Ideal_x[train, ], Ideal_y.train, alpha = 0)
plot(cv.out)
Ideal_best.lambda <- cv.out$lambda.min
Ideal_best.lambda
plot(cv.out)
abline(v = log(best.lambda), col = "blue", lwd = 2)
Ideal_ridge.pred <- predict(Ideal_ridge.model.train, s = Ideal_best.lambda, newx = Ideal_x[test, ])
Ideal_ridge_residuals <- Ideal_y.test - ridge.pred
Ideal_ridge_residuals_vec <- as.vector(Ideal_ridge_residuals)
Ideal_ridgescaledbp <- (Ideal_ridge_residuals_vec^2)/ mean(Ideal_ridge_residuals_vec^2)
Ideal_ridge_testmodel <- lm(Ideal_ridgescaledbp ~ as.matrix(Ideal_x[test, ]))
Ideal_bp_stat_ridge <- sum((fitted(Ideal_ridge_testmodel) - mean(Ideal_ridgescaledbp))^2) / 2
Ideal_df <- ncol(Ideal_x[test, ])
Ideal_p_val_ridge <- pchisq(Ideal_bp_stat_ridge, df = Ideal_df, lower.tail = FALSE)
cat("BP =", Ideal_bp_stat_ridge, "df =", Ideal_df, "p-value =", Ideal_p_val_ridge, "\n") # p-value = 0.04 so variance is not constant.
Ideal_shapiro_result_ridge <- shapiro.test(Ideal_ridge_residuals)
Ideal_shapiro_result_ridge # p-value = 0.01 so normality does not hold.
mspe.ridge <- mean((Ideal_ridge.pred - y.test)^2)
mspe.ridge
final.model <- glmnet(x, y, alpha = 0, lambda = Ideal_best.lambda)
Coef.Ridge <- coef(final.model)[1:63, ]
Coef.Ridge
lasso.model <- glmnet(x, y, alpha = 1, lambda = grid.lambda)
lasso.model.train <- glmnet(x[train, ], y.train, alpha = 1, lambda = grid.lambda)
set.seed(1)
cv.out <- cv.glmnet(x[train, ], y.train, alpha = 1)
best.lambda <- cv.out$lambda.min
Ideal_lasso.pred <- predict(lasso.model.train, s = best.lambda, newx = x[test,])
Ideal_lasso_residuals <- y.test - lasso.pred
Ideal_shapiro_result_lasso <- shapiro.test(Ideal_lasso_residuals)
Ideal_shapiro_result_lasso #p-value = 0.02 so normality does not hold.
Ideal_lasso_residuals_vec <- as.vector(Ideal_lasso_residuals)
Ideal_Scaledbp <- (Ideal_lasso_residuals_vec^2)/ mean(Ideal_lasso_residuals_vec^2)
Ideal_lasso_testmodel <- lm(Ideal_Scaledbp ~ as.matrix(Ideal_x[test, ]))
Ideal_bp_stat_lasso <- sum((fitted(Ideal_lasso_testmodel) - mean(Ideal_Scaledbp))^2) / 2
df <- ncol(Ideal_x[test, ])
Ideal_p_val_lasso <- pchisq(Ideal_bp_stat_lasso, df = Ideal_df, lower.tail = FALSE)
cat("BP =", Ideal_bp_stat_lasso, "df =", df, "p-value =", Ideal_p_val_lasso, "\n") # p-value of 0.02 so variance is not constant.
mspe.lasso <- mean((Ideal_lasso.pred - y.test)^2)
mspe.lasso
final.model <- glmnet(x, y, alpha = 1, lambda = Ideal_best.lambda)
Coef.Lasso <- coef(final.model)[1:63,]
Coef.Lasso
which(Coef.Lasso > 0 | Coef.Lasso < 0) #Only the intercept matters fck me
Ideal_OLS_pred <- predict(TempOLS)
Ideal_y <- rep(10, times = 105)
Ideal_y_residuals <- Ideal_y - Ideal_OLS_pred
plot(Ideal_OLS_pred, Ideal_y_residuals)
mspe.RecentOLS.on.Ideal <- mean((Ideal_y_residuals)^2) #6.4 so low accuracy
cor(Ideal_OLS_pred, Ideal_y_residuals)
