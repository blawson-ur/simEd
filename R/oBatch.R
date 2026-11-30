################################################################################
#' Overlapping Batch (OBatch) Confidence Interval
#'
#' @description Computes a point estimate and a confidence interval for the
#'    mean or a quantile of a (possibly autocorrelated) output sequence, such
#'    as the waiting times from a queueing simulation, using overlapping
#'    batches.
#'
#' @param y
#'    A numeric vector of 10 or more observations, in the order generated
#'    (e.g., \code{waitTimes} from \code{\link{ssq}} or \code{\link{msq}}).
#'    Missing values are not allowed.
#' @param theta
#'    The measure of performance: \code{mean} (default) or \code{quantile}.
#'    May be given as a function or as a string (\code{"mean"} or
#'    \code{"quantile"}).
#' @param alpha
#'    significance level for the confidence interval.  Default is \code{NULL}.
#'    (Currently \code{alpha} is not used and the confidence interval critical
#'    value is fixed consistent with OB-I (see Su et al. 2024); a value other
#'    than \code{NULL} is ignored, with a warning.  However, the parameter is
#'    being retained for a future software extension.)
#' @param q
#'    The quantile to estimate, with \eqn{0 < q < 1}.  Required when
#'    \code{theta} is \code{quantile}; ignored (with a warning) when
#'    \code{theta} is \code{mean}.
#' @param d
#'    Positive integer offset (in observations) between the starts of successive
#'    batches.  Default is 1.  Smaller values use more batches (and therefore
#'    take longer to compute); larger values use fewer, less overlapping
#'    batches.
#'
#' @returns a list with components
#'    \itemize{
#'      \item \code{estimate}, the point estimate, computed from all of
#'          \code{y};
#'      \item \code{standard.error}, the estimated standard error of
#'          \code{estimate}; and
#'      \item \code{conf.int}, a vector of the lower and upper limits of the
#'          confidence interval.
#'    }
#'
#' @details
#'    Let \eqn{n} be the length of \code{y}.  Batches of
#'    \eqn{m = \lfloor 0.2 n \rfloor}{m = floor(0.2 n)} consecutive observations
#'    are formed, the first beginning at observation 1 and each subsequent batch
#'    beginning \code{d} observations after the previous one.  The batches
#'    therefore overlap (when \code{d} < \eqn{m}), and there are
#'    \eqn{b = \lfloor (n - m) / d \rfloor + 1}{b = floor((n - m) / d) + 1}
#'    of them; at least two batches are required.  The measure of performance
#'    \code{theta} (mean or quantile) is estimated from each batch and for all 
#'    of \code{y}. The standard error is
#'    \deqn{\sqrt{\frac{m}{b (n - m)} \sum_{i=1}^{b}
#'       (\hat\theta_i - \hat\theta_n)^2}}{
#'       sqrt(m / (b (n - m)) * sum((theta_i - theta_n)^2))}
#'    where \eqn{\hat\theta_i}{theta_i} is each batch estimator from batch 
#'    \eqn{i} and \eqn{\hat\theta_n}{theta_n} is the grand estimator from all 
#'    of \code{y}.  The confidence interval is computed as the point estimate 
#'    plus or minus the standard error times the critical value 2.822, the OB-I
#'    critical value for a 95% confidence interval (see Su et al. 2024).
#'
#'    When \code{theta} is \code{quantile}, sample quantiles are computed with
#'    \code{\link[stats]{quantile}} using its default method (\code{type = 7}).
#'
#' @references
#'    Chiang, D., Lawson, B., Leemis, L., and Pasupathy, R. (2026).  pysimed: A
#'    Python Package for Simulation Education with General-Purpose Confidence
#'    Interval Construction Using oBatch.  _Proceedings of the 2026 Winter
#'    Simulation Conference_, Glasgow, Scotland, December 2026.
#'
#'    Su, Z., Pasupathy, R., Yeh, Y., and Glynn, P. W. (2024).  Overlapping Batch
#'    Confidence Intervals on Statistical Functionals Constructed from Time
#'    Series: Application to Quantiles, Optimization, and Estimation.
#'    _ACM Transactions on Modeling and Computer Simulation_, **34**(2), 1--43.
#'    \doi{10.1145/3649437}
#'
#' @author
#'    Barry Lawson (\email{blawson@@richmond.edu}), \cr
#'    Larry Leemis (\email{leemis@@math.wm.edu}), \cr
#'    Raghu Pasupathy (\email{pasupath@@purdue.edu})
#' @keywords utilities
#' @concept  output analysis
#'
#' @importFrom stats quantile
#'
#' @examples
#'  # confidence interval for the mean of 1000 waiting times from an M/M/1 queue
#'  output <- ssq(maxArrivals = 1000, seed = 54321, saveAllStats = TRUE,
#'                showOutput = FALSE)
#'  oBatch(output$waitTimes)
#'
#'  # same data, using a larger offset between batches (fewer batches)
#'  oBatch(output$waitTimes, d = 10)
#'
#'  # point estimate and confidence interval for the 90th percentile
#'  oBatch(output$waitTimes, theta = quantile, q = 0.9)
#'
#' @export
################################################################################
oBatch <- function(
            y,
            theta = mean,
            alpha = NULL,
            q     = NULL,
            d     = 1
          ) 
{
    if (is.null(y) || !is.numeric(y) || length(y) < 10 || anyNA(y))
        stop("'y' must be a vector of 10 or more numeric values")

    # user should be able to pass in any of "mean", mean, 
    # "quantile", or quantile, and match.fun will make it work
    # (perhaps upgrade later to accept user-specific functions)
    theta_fcn <- match.fun(theta)
    if (identical(theta_fcn, mean)) {
        theta_fcn <- function(data_) { mean(data_) }
        if (!is.null(q)) {
            warning("'q' ignored when 'theta' is mean")
        }
    } else if (identical(theta_fcn, quantile)) {
        # only need q value if using quantile
        checkVal(q, "r", minex = 0, maxex = 1)
        # use unname on quantile to drop its names
        theta_fcn <- function(data_) { unname(quantile(data_, q)) }
    } else {
        stop("'theta' must be either mean or quantile")
    }

    #checkVal(alpha, "r", minex = 0, maxex = 1)
    if (!is.null(alpha)) {
        warning(paste0("'alpha' value is being ignored, but the parameter is ",
                       "retained for future function extensions"))
    }
    
    checkVal(d, "i", min = 1)
        
    n      <- length(y)
    beta_  <- 0.2  # default value via Raghu
    m_n    <- floor(beta_ * n)              # batch size
    d_n    <- d                             # batch offset (for overlapping)
    b_n    <- floor((n - m_n) / d_n) + 1    # number of batches
    if (b_n < 2) {
        msg <- paste("For given 'y' and 'd', number of batches is ",
                     b_n, ". Must have at least two batches.", sep='')
        stop(msg)
    }

    thetas <- numeric(b_n)  # batch estimators

    for (i in 1:b_n) 
    {
        lo_index  <- (i-1) * d_n + 1
        hi_index  <- (i-1) * d_n + m_n
        batch_i   <- y[lo_index:hi_index]  # both inclusive
        # compute batch estimator i
        thetas[i] <- theta_fcn(batch_i)
    }
    # compute grand estimator
    theta_n <- theta_fcn(y)

    # compute standard error
    std_err <- 
        sqrt((m_n / (b_n * (n - m_n))) * sum((thetas - theta_n)^2))
  
    crit  <- 2.822  # hard-coded for OB-1
    half  <- crit * std_err
    lower <- theta_n - half
    upper <- theta_n + half

    return( list(estimate       = theta_n,
                 standard.error = std_err, 
                 conf.int       = c(lower, upper)) )
}
