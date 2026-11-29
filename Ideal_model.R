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
