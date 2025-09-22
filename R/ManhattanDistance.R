#' Manhattan distance
#'
#' This function calculates the Manhattan distance between two vectors
#'
#' @param x vector
#' @param y vector
#'
#'
#'@returns A number with the distance between \code{x} and \code{y}.
#'
#'
#'@examples
#'
#'   ManhattanDistance(c(1,2,3), c(4,5,6))
#'
#' @export



ManhattanDistance <- function(x, y) {

  dista <- sum(abs(x - y))
  return(dista)
}
