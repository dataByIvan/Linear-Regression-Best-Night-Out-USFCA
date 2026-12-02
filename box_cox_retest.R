# Install once if needed:
# install.packages(c("MASS", "lmtest"))

root <- "/Users/matthewb/Downloads/Linear-Regression-Best-Night-Out-USFCA-main 2" #manually adjust root if needed

retest <- function(data, question) {
  stopifnot(all(is.finite(data$y)), all(data$y > 0))
  
  original <- lm(y ~ ., data = data, na.action = na.fail, y = TRUE)
  profile <- MASS::boxcox(
    original, lambda = seq(-6, 8, by = 0.001), plotit = FALSE
  )
  
  peak <- which.max(profile$y)
  if (peak %in% c(1, length(profile$x))) {
    stop("Widen the Box-Cox search grid.")
  }
  
  lambda <- profile$x[peak]
  relative <- profile$y - profile$y[peak]
  cutoff <- -qchisq(.95, df = 1) / 2
  interval <- range(profile$x[relative >= cutoff])
  
  transformed_data <- data
  transformed_data$y <- data$y^2
  transformed <- lm(y ~ ., data = transformed_data, na.action = na.fail)
  
  diagnostics <- function(fit) {
    f <- unname(summary(fit)$fstatistic)
    c(
      F = f[1],
      model_df = f[2],
      residual_df = f[3],
      F_p = pf(f[1], f[2], f[3], lower.tail = FALSE),
      Shapiro_Wilk_p = shapiro.test(residuals(fit))$p.value,
      Breusch_Pagan_p = unname(lmtest::bptest(fit, studentize = TRUE)$p.value)
    )
  }
  
  cat(sprintf(
    "\n%s\nBox-Cox lambda = %.3f (approx. 95%% profile interval %.3f to %.3f)\n",
    question, lambda, interval[1], interval[2]
  ))
  print(rbind(
    original = diagnostics(original),
    box_cox = diagnostics(transformed)
  ), digits = 6)
  
  invisible(list(
    power = profile$x, relative = relative, lambda = lambda,
    interval = interval, cutoff = cutoff
  ))
}

actual <- read.csv(file.path(root, "data", "actual", "actual_clean.csv"))
q1 <- retest(actual, "Q1: Most-recent-night characteristics")

delta <- read.csv(file.path(root, "Delta_Final_Mach3.csv"), check.names = FALSE)
outcome <- "\u0394Y"
stopifnot(ncol(delta) == 10, outcome %in% names(delta))
enjoyment <- delta[[outcome]] + 10
delta[[outcome]] <- NULL
delta[] <- lapply(delta, abs)
delta$y <- enjoyment
q3 <- retest(delta, "Q3: Actual-ideal mismatch")

#likelihood curve, estimated lambda, and 95% interval. AI assisted in creation of the plot, including its color and text within curve
draw_profile <- function(result, title) {
  plot(
    result$power, result$relative, type = "n",
    xlim = c(.5, 4), ylim = c(-12, .8),
    xlab = expression(lambda ~ "(transformation power)"),
    ylab = "Relative profile log-likelihood", main = title
  )
  
  bounds <- par("usr")
  rect(result$interval[1], bounds[3], result$interval[2], bounds[4],
       col = "#E4F1F8", border = NA)
  abline(h = result$cutoff, lty = 2, col = "#657785")
  abline(v = 1, lty = 3, col = "#657785")
  abline(v = result$lambda, lty = 2, col = "#0876A4")
  lines(result$power, result$relative, col = "#143A54", lwd = 2)
  points(result$lambda, 0, pch = 19, col = "#0876A4")
  
  legend(
    "bottom", bty = "o", box.col = NA, bg = "white", cex = .8,
    legend = c(
      sprintf("Peak: %.3f", result$lambda),
      sprintf("95%% interval: %.3f to %.3f",
              result$interval[1], result$interval[2]),
      "Dotted vertical: original scale"
    )
  )
  box()
}

draw_both <- function() {
  old_par <- par(mfrow = c(1, 2), mar = c(5, 4.5, 4, 1), las = 1)
  on.exit(par(old_par))
  draw_profile(q1, "Q1: Most-recent-night model")
  draw_profile(q3, "Q3: Actual-ideal mismatch model")
}

#save the full-size figure.
plot_path <- file.path(root, "box-cox-profiles.png")
png(plot_path, width = 2100, height = 1000, res = 210)
tryCatch(draw_both(), finally = dev.off())
cat("\nSaved figure to:", plot_path, "\n")

#show the figure in the RStudio Plots pane.
if (interactive()) draw_both()