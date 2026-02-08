#' Calculate the Mode of a Vector
#'
#' Computes the statistical mode (most frequently occurring value) of a vector.
#' If multiple values share the highest frequency, all modes are returned.
#'
#' @param x A vector of numeric, character, or factor values.
#'
#' @return A vector containing the mode value(s).
#'
#' @examples
#' mode_vec(c(1, 2, 2, 3, 3, 4))
#' mode_vec(c("a", "b", "b", "c"))
#'
#' @export
mode_vec <- function(x) {
  if (length(x) == 0) {
    stop("Input vector 'x' must not be empty.")
  }

  tab <- table(x)
  modes <- names(tab)[tab == max(tab)]

  # Preserve original data type if numeric
  if (is.numeric(x)) {
    modes <- as.numeric(modes)
  }

  return(modes)
}
