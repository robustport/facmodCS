#' @title Decompose portfolio ES into individual factor contributions
#'
#' @description Compute the factor contributions to Expected Tail Loss or
#' Expected Shortfall (ES) of portfolio returns  based on Euler's theorem, given
#' the fitted factor model. The partial derivative of ES with respect to factor
#' beta is computed as the expected factor return given portfolio return is less
#' than or equal to its value-at-risk (VaR). Option to choose between
#' non-parametric and Normal.
#'
#' @importFrom stats quantile residuals cov resid qnorm
#' @importFrom xts as.xts
#' @importFrom zoo zoo as.yearmon index
#'
#' @details The factor model for a portfolio's return at time \code{t} has the
#' form \cr \cr \code{R(t) = beta'f(t) + e(t) = beta.star'f.star(t)} \cr \cr
#' where, \code{beta.star=(beta,sig.e)} and \code{f.star(t)=[f(t)',z(t)]'}. Here
#' beta = w'B are the portfolio's current factor exposures (those of the last
#' period in the fit), e(t) = w'e_i(t) is the portfolio residual,
#' \code{sig.e = sqrt(sum(w_i^2 sig.e_i^2))} is the residual "exposure", and
#' \code{z(t) = e(t)/sig.e}; the residual term is labelled \code{"Resid"}. By
#' Euler's theorem, the ES of the portfolio's return is given by:
#' \cr \cr \code{ES.fm = sum(cES_k) = sum(beta.star_k*mES_k)} \cr \cr
#' where, summation is across the \code{K} factors and the residual,
#' \code{cES} and \code{mES} are the component and marginal
#' contributions to \code{ES} respectively. The marginal contribution to ES is
#' defined as the expected value of \code{F.star}, conditional on the loss
#' being less than or equal to \code{portVaR}. This is estimated as a sample
#' average of the observations in that data window.
#'
#' The argument \code{tailMethod} selects the method: \code{"exAnte"} (default,
#' historical simulation at the current exposures, for which the contributions add
#' up to ES exactly), \code{"hybrid"} (realized tail, current exposures, rescaled by
#' the correction factor \code{cf}) or \code{"exPost"} (not yet implemented). See
#' \code{\link{riskDecomp.ffm}} for details.
#'
#' By default (\code{invert = TRUE}) ES and its marginal and component contributions
#' are returned as typically positive numbers.
#'
#' This function returns the portfolio results of \code{\link{riskDecomp.ffm}} with
#' \code{risk = "ES"}.
#'
#' @param object fit object of class  \code{ffm}.
#' @param weights a vector of weights of the assets in the portfolio, names of
#' the vector should match with asset names. Default is NULL, in which case an
#' equal weights will be used.
#' @param factor.cov optional user specified factor covariance matrix with
#' named columns; defaults to the sample covariance matrix.
#' @param p tail probability for calculation. Default is 0.05.
#' @param type one of "np" (non-parametric) or "normal" for calculating Es.
#' Default is "np".
#' @param tailMethod one of "exAnte", "hybrid" or "exPost": the method used to form
#' the tail. See Details. Default is "exAnte".
#' @param invert logical. ES computed from returns is typically negative.
#' \code{invert = TRUE} changes the sign of ES and of its marginal and component
#' contributions, so that risk is typically positive; \code{invert = FALSE} leaves the
#' typically negative values unchanged. Percentage contributions are not affected.
#' Default is \code{TRUE}.
#' @param ... other optional arguments passed to \code{\link[stats]{quantile}} and
#' optional arguments passed to \code{\link[stats]{cov}}
#'
#' @return A list containing
#' \item{portES}{factor model ES of portfolio returns.}
#' \item{mES}{length-(K + 1) vector of marginal contributions to Es.}
#' \item{cES}{length-(K + 1) vector of component contributions to Es.}
#' \item{pcES}{length-(K + 1) vector of percentage component contributions to Es.}
#' \item{tailMethod}{the method used.}
#' \item{cf}{\code{"hybrid"} only: the correction factor that rescales the
#' contributions to add up to ES.}
#' Where, K is the number of factors.
#'
#' @author Eric Zivot, Yi-An Chen, Sangeetha Srinivasan, Lingjie Yi and Avinash Acharya
#'
#' @seealso \code{\link{fitFfm}}
#' for the different factor model fitting functions.
#'
#' \code{\link{riskDecomp.ffm}} for the details of the methods.
#' \code{\link{portSdDecomp}} for factor model Sd decomposition.
#' \code{\link{portVaRDecomp}} for factor model VaR decomposition.
#'
#' @examples
#' args(portEsDecomp)
#' @export

portEsDecomp <- function(object, ...){
  # check input object validity
  if (!inherits(object, c("tsfm", "ffm"))) {
    stop("Invalid argument: Object should be of class 'tsfm', or 'ffm'.")
  }
  UseMethod("portEsDecomp")
}



#' @rdname portEsDecomp
#' @method portEsDecomp ffm
#' @export

portEsDecomp.ffm <- function(object, weights = NULL, factor.cov, p=0.05, type=c("np","normal"),
                             tailMethod = c("exAnte", "hybrid", "exPost"), invert = TRUE, ...){
  
  # The portfolio ES decomposition is computed by riskDecomp.ffm, so that the two
  # functions always return the same results
  riskDecomp.ffm(object, risk = "ES", weights = weights, portDecomp = TRUE,
                 factor.cov = factor.cov, p = p, type = type, tailMethod = tailMethod,
                 invert = invert, ...)
}

  
