#' @title Decompose portfolio VaR into individual factor contributions
#'
#' @description Compute the factor contributions to Value-at-Risk (VaR) of
#' portfolio returns based on Euler's theorem, given the fitted factor model.
#' The partial derivative of VaR w.r.t. factor beta is computed as the expected
#' factor return given portfolio return is equal to its VaR and approximated by a
#' kernel estimator. Option to choose between non-parametric and Normal.
#'
#' @importFrom stats quantile residuals cov resid qnorm
#' @importFrom xts as.xts
#' @importFrom zoo as.yearmon index
#'
#' @details The factor model for a portfolio's return at time \code{t} has the
#' form \cr \cr \code{R(t) = beta'f(t) + e(t) = beta.star'f.star(t)} \cr \cr
#' where, \code{beta.star=(beta,sig.e)} and \code{f.star(t)=[f(t)',z(t)]'}. Here
#' beta = w'B are the portfolio's current factor exposures (those of the last
#' period in the fit), e(t) = w'e_i(t) is the portfolio residual,
#' \code{sig.e = sqrt(sum(w_i^2 sig.e_i^2))} is the residual "exposure", and
#' \code{z(t) = e(t)/sig.e}; the residual term is labelled \code{"Resid"}. By
#' Euler's theorem, the VaR of the portfolio's return is given by:
#' \cr \cr \code{VaR.fm = sum(cVaR_k) = sum(beta.star_k*mVaR_k)} \cr \cr
#' where, summation is across the \code{K} factors and the residual,
#' \code{cVaR} and \code{mVaR} are the component and marginal
#' contributions to \code{VaR} respectively. The marginal contribution to VaR
#' is defined as the expectation of \code{F.star}, conditional on the loss
#' being equal to \code{portVaR}. This is approximated as described in
#' Epperlein & Smillie (2006); a triangular smoothing kernel is used here.
#'
#' The argument \code{tailMethod} selects the method: \code{"exAnte"} (default,
#' historical simulation at the current exposures, with the kernel smoothing
#' adjustment \code{cksa}), \code{"hybrid"} (realized tail, current exposures,
#' rescaled by the correction factor \code{cf}) or \code{"exPost"} (not yet
#' implemented). See \code{\link{riskDecomp.ffm}} for details.
#'
#' By default (\code{invert = TRUE}) VaR and its marginal and component contributions
#' are returned as typically positive numbers.
#'
#' This function returns the portfolio results of \code{\link{riskDecomp.ffm}} with
#' \code{risk = "VaR"}.
#'
#' @param object fit object of class \code{tsfm}, or \code{ffm}.
#' @param weights a vector of weights of the assets in the portfolio, names of
#' the vector should match with asset names. Default is NULL, in which case an
#' equal weights will be used.
#' @param factor.cov optional user specified factor covariance matrix with
#' named columns; defaults to the sample covariance matrix.
#' @param p tail probability for calculation. Default is 0.05.
#' @param type one of "np" (non-parametric) or "normal" for calculating VaR.
#' Default is "np".
#' @param tailMethod one of "exAnte", "hybrid" or "exPost": the method used to form
#' the tail. See Details. Default is "exAnte".
#' @param invert logical. VaR computed from returns is typically negative.
#' \code{invert = TRUE} changes the sign of VaR and of its marginal and component
#' contributions, so that risk is typically positive; \code{invert = FALSE} leaves the
#' typically negative values unchanged. Percentage contributions are not affected.
#' Default is \code{TRUE}.
#' @param ... other optional arguments passed to \code{\link[stats]{quantile}} and
#' optional arguments passed to \code{\link[stats]{cov}}
#'
#' @return A list containing
#' \item{portVaR}{factor model VaR of portfolio return.}
#' \item{n.exceed}{number of observations at or below VaR (of the ex-ante returns
#' under \code{"exAnte"} with \code{type = "np"}, otherwise of the realized returns).}
#' \item{idx.exceed}{a numeric vector of index values of exceedances.}
#' \item{mVaR}{length-(K + 1) vector of marginal contributions to VaR.}
#' \item{cVaR}{length-(K + 1) vector of component contributions to VaR.}
#' \item{pcVaR}{length-(K + 1) vector of percentage component contributions to VaR.}
#' \item{tailMethod}{the method used.}
#' \item{cf}{\code{"hybrid"} only: the correction factor that rescales the
#' contributions to add up to VaR.}
#' \item{cksa}{\code{"exAnte"} with \code{type = "np"} only: the kernel smoothing
#' adjustment.}
#' Where, K is the number of factors.
#'
#' @author Eric Zivot, Yi-An Chen, Sangeetha Srinivasan, Lingjie Yi and Avinash Acharya
#'
#' @seealso \code{\link{fitFfm}}
#' for the different factor model fitting functions.
#'
#' \code{\link{riskDecomp.ffm}} for the details of the methods.
#' \code{\link{portSdDecomp}} for factor model Sd decomposition.
#' \code{\link{portEsDecomp}} for factor model ES decomposition.
#'
#' @examples
#' args(portVaRDecomp)
#' @export

portVaRDecomp <- function(object,  ...){
  # check input object validity
  if (!inherits(object, c("tsfm", "ffm"))) {
    stop("Invalid argument: Object should be of class 'tsfm', or 'ffm'.")
  }
  UseMethod("portVaRDecomp")
}



#' @rdname portVaRDecomp
#' @method portVaRDecomp ffm
#' @export

portVaRDecomp.ffm <- function(object, weights = NULL, factor.cov, p=0.05, type=c("np","normal"),
                              tailMethod = c("exAnte", "hybrid", "exPost"), invert = TRUE, ...) {
  
  # The portfolio VaR decomposition is computed by riskDecomp.ffm, so that the two
  # functions always return the same results
  riskDecomp.ffm(object, risk = "VaR", weights = weights, portDecomp = TRUE,
                 factor.cov = factor.cov, p = p, type = type, tailMethod = tailMethod,
                 invert = invert, ...)
}
