#' Aitchison distance
#'
#' This function calculates the Aitchison distance between two vectors.
#'
#' @param vect1 vector
#' @param vect2 vector
#'
#'
#'@returns A number with the distance between \code{vect1} and \code{vect2}.
#'
#'
#'@examples
#'
#'   AitchisonDistance(c(1,2,3), c(4,5,6))
#'
#' @export



AitchisonDistance<-function(vect1, vect2){

  Euclideandistance(compositions::clr(vect1), compositions::clr(vect2))



}
