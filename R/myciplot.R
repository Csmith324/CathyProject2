#' Plot model diagnostics and compute confidence intervals
#'
#' @param x A linear model object
#' @param alpha Significance level for confidence intervals
#' @param f Smoothing parameter
#' @param ... Additional arguments passed to lowess
#' @importFrom stats coef confint fitted lm lowess qchisq resid sd dnorm
#' @importFrom graphics hist curve lines
#' @importFrom grDevices rgb
#' @return A list
#'
#' @export
#' @examples
#' data(dowsing)
#' ylm <- lm(PIPE ~ GUESS, data = dowsing)
#' myciplot(ylm, alpha = 0.05, f = 0.6)
myciplot <- function(x, alpha = 0.05, f = 0.5, ...) {
  coefs <- coef(x)
  sigma2_hat <- summary(x)$sigma^2
  n <- length(resid(x))
  df <- n - length(coefs)

  ci_b <- confint(x, level = 1 - alpha)

  chi_low <- qchisq(1 - alpha/2, df)
  chi_high <- qchisq(alpha/2, df)
  ci_sigma2 <- c((df * sigma2_hat) / chi_low,
                 (df * sigma2_hat) / chi_high)

  fitted_vals <- fitted(x)
  residuals_vals <- resid(x)
  h <- hist(residuals_vals, plot = FALSE)
  hcol <- h$density / max(h$density)

  hist(residuals_vals, prob = TRUE, main = "Distribution of Residuals",
       xlab = "Residuals", ylab = "Density",
       col = rgb(hcol, hcol^2, 0), border = "black")
  curve(dnorm(x, mean = mean(residuals_vals), sd = sd(residuals_vals)),
        col = "green", lwd = 2, add = TRUE)

  plot(fitted_vals, residuals_vals, main = "Diagnostic Plot",
       xlab = "Fitted", ylab = "Residuals", pch = 19, col = "green")
  lines(lowess(fitted_vals, residuals_vals, f = f, ...), col = "blue", lwd = 2)

  invisible(list(
    bh0 = coefs[1],
    bh1 = coefs[2],
    sigmah2 = sigma2_hat,
    cisig2 = ci_sigma2,
    cib = ci_b,
    fitted = fitted_vals,
    residuals = residuals_vals
  ))
}

