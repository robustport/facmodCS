#' @title Decompose portfolio standard deviation into individual factor contributions
#'
#' @description Compute the factor contributions to standard deviation (Sd) of
#' portfolio returns based on Euler's theorem, given the fitted factor model.
#'
#' @importFrom stats quantile residuals cov resid qnorm
#' @importFrom zoo index as.yearmon
#'
#' @details The factor model for a portfolio's return at time \code{t} has the
#' form \cr \cr \code{R(t) = beta'f(t) + e(t) = beta.star'f.star(t)} \cr \cr
#' where, \code{beta.star=(beta,sig.e)} and \code{f.star(t)=[f(t)',z(t)]'}. Here
#' beta = w'B are the portfolio's current factor exposures (those of the last
#' period in the fit) and \code{sig.e = sqrt(sum(w_i^2 sig.e_i^2))} is the residual
#' "exposure"; the residual term is labelled \code{"Resid"}.
#' \cr \cr By Euler's theorem, the standard deviation of the portfolio's return
#' is given as: \cr \cr
#' \code{portSd = sum(cSd_k) = sum(beta.star_k*mSd_k)} \cr \cr
#' where, summation is across the \code{K} factors and the residual,
#' \code{cSd} and \code{mSd} are the component and marginal
#' contributions to \code{Sd} respectively. Computing \code{portSd} and
#' \code{mSd} is very straight forward. The formulas are given below and
#' details are in the references. The covariance term is approximated by the
#' sample covariance. \cr \cr
#' \code{portSd = sqrt(beta.star''cov(F.star)beta.star)} \cr
#' \code{mSd = cov(F.star)beta.star / portSd}
#'
#' This function returns the portfolio results of \code{\link{riskDecomp.ffm}} with
#' \code{risk = "Sd"}.
#'
#' @param object fit object of class \code{tsfm}, or \code{ffm}.
#' @param weights a vector of weights of the assets in the portfolio, names of
#' the vector should match with asset names. Default is NULL, in which case an
#' equal weights will be used.
#' @param factor.cov optional user specified factor covariance matrix with
#' named columns; defaults to the sample covariance matrix.
#' @param ... optional arguments passed to \code{\link[stats]{cov}}.
#'
#' @return A list containing
#' \item{portSd}{factor model Sd of portfolio return.}
#' \item{mSd}{length-(K + 1) vector of marginal contributions to Sd.}
#' \item{cSd}{length-(K + 1) vector of component contributions to Sd.}
#' \item{pcSd}{length-(K + 1) vector of percentage component contributions to Sd.}
#' Where, K is the number of factors.
#'
#' @author Eric Zivot, Yi-An Chen, Sangeetha Srinivasan, Lingjie Yi and Avinash Acharya
#'
#'
#' @seealso \code{\link{fitFfm}}
#' for the different factor model fitting functions.
#'
#' \code{\link{riskDecomp.ffm}} for Sd, VaR and ES decompositions of the portfolio
#' or of each asset.
#' \code{\link{portVaRDecomp}} for portfolio factor model VaR decomposition.
#' \code{\link{portEsDecomp}} for portfolio factor model ES decomposition.
#'
#'
#' @examples
#' args(portSdDecomp)
#' @export


portSdDecomp <- function(object, ...){
  # check input object validity
  if (!inherits(object, c("tsfm", "ffm"))) {
    stop("Invalid argument: Object should be of class 'tsfm',  or 'ffm'.")
  }
  UseMethod("portSdDecomp")
}

#' @rdname portSdDecomp
#' @method portSdDecomp ffm
#' @export

portSdDecomp.ffm <- function(object, weights = NULL, factor.cov, ...) {
  
  # The portfolio Sd decomposition is computed by riskDecomp.ffm, so that the two
  # functions always return the same results
  out <- riskDecomp.ffm(object, risk = "Sd", weights = weights, portDecomp = TRUE,
                        factor.cov = factor.cov, ...)
  out$portSd <- drop(out$portSd)
  out
}


