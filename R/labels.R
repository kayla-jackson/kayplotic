#' Display names for method identifiers
#'
#' @param x Character vector.
#' @export
label_methods <- function(x) {
  map <- c(bayesspace = "BayesSpace", giotto = "Giotto", banksy = "BANKSY",
           gaston = "GASTON", spagcn = "SpaGCN", stagate = "STAGATE")
  x <- as.character(x)
  hit <- tolower(x) %in% names(map)
  x[hit] <- map[tolower(x[hit])]
  x
}

#' Colourbar breaks at the limits and evenly between, rounded inward
#'
#' @param n Number of breaks.
#' @param digits Decimal places.
#' @export
breaks_limits <- function(n = 3, digits = 2) {
  function(limits) {
    k <- 10^digits
    lo <- ceiling(limits[1] * k) / k
    hi <- floor(limits[2] * k) / k
    round(seq(lo, hi, length.out = n), digits)
  }
}
