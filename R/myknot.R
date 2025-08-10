#' Find R-squared for piecewise regression at given knot
#'
#' @param x_k Knot position to test
#' @param x Predictor variable
#' @param y Response variable
#' @return R-squared value for the model y ~ x + I((x - x_k)*(x > x_k))
#' @importFrom stats lm
#' @export
#' @examples
#' data(spruce)
#' myknot(x_k = 17, x = spruce$BHDiameter, y = spruce$Height)
myknot <- function(x_k, x, y) {
  ind <- (x - x_k) * (x > x_k)
  summary(lm(y ~ x + ind))$r.squared
}
