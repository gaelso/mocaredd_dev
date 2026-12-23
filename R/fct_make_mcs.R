#' Generate Monte Carlo Simulations for a given PDF
#'
#' @description Draw simulated values of one input (an area, a carbon element or
#' a ratio) from its probability distribution function (PDF).
#'
#' @details
#' Supported distributions and their inputs:
#' \describe{
#'   \item{\code{"normal"}}{\code{.mean} and \code{.se}. Values below 0 are
#'     possible, unless \code{.trunc = TRUE} (they are then set to 0, which
#'     raises the mean).}
#'   \item{\code{"lognormal"}}{For values above 0. From \code{.mean} and
#'     \code{.se}: \eqn{sdlog = \sqrt{\ln(1 + (se / mean)^2)}} and
#'     \eqn{meanlog = \ln(mean) - sdlog^2 / 2}. Or \code{.params = c(meanlog,
#'     sdlog)}, the mean and standard deviation of the logarithm of the values.}
#'   \item{\code{"gamma"}}{For values above 0. From \code{.mean} and \code{.se}:
#'     \eqn{shape = (mean / se)^2} and \eqn{scale = se^2 / mean}. Or
#'     \code{.params = c(shape, scale)}.}
#'   \item{\code{"beta"}}{For values between 0 and 1. From \code{.mean} and
#'     \code{.se}, with \eqn{se^2 < mean (1 - mean)}:
#'     \eqn{\nu = mean (1 - mean) / se^2 - 1}, \eqn{shape1 = mean \times \nu} and
#'     \eqn{shape2 = (1 - mean) \times \nu}. Or \code{.params = c(shape1, shape2)}.}
#' }
#' For lognormal, gamma and beta, the two parameters of \code{.params} are used
#' when both are given, otherwise they are calculated from \code{.mean} and
#' \code{.se} so that the simulations keep this mean and this standard error.
#' With \code{.se = 0}, all the simulations are equal to \code{.mean}.
#'
#' The parameters are those of the spreadsheet functions
#' \code{LOGNORM.INV(RAND(), meanlog, sdlog)},
#' \code{GAMMA.INV(RAND(), shape, scale)} and
#' \code{BETA.INV(RAND(), shape1, shape2)}.
#'
#' @param .n_iter Number of iterations of the Monte Carlo simulations
#' @param .pdf Probability Distribution Function name: "normal", "lognormal",
#'             "gamma" or "beta" (not case sensitive).
#' @param .mean Mean value (the estimate)
#' @param .se Standard error of the mean value
#' @param .params Vector of parameters of the lognormal, gamma or beta
#'                distributions (see Details), instead of \code{.mean} and
#'                \code{.se}. Only the first two are used.
#' @param .trunc TRUE or FALSE, should simulations be truncated to allow only values
#'                above 0 where negative values are impossible (normal only)
#' @param .digits Number of decimals of the simulated values (\code{setup$digits}
#'                of the template), default 3.
#'
#' @return a vector of N simulation with N, the number of iterations (.n_iter)
#'
#' @examples
#' tt <- fct_make_mcs(.pdf = "normal", .mean = 0, .se = 1)
#' hist(tt)
#'
#' ## Same mean and standard error, values above 0 only
#' tt <- fct_make_mcs(.pdf = "lognormal", .mean = 100, .se = 80)
#' c(mean(tt), sd(tt), min(tt))
#' tt <- fct_make_mcs(.pdf = "gamma", .mean = 100, .se = 80)
#' c(mean(tt), sd(tt), min(tt))
#'
#' ## A ratio between 0 and 1
#' tt <- fct_make_mcs(.pdf = "beta", .mean = 0.47, .se = 0.02)
#' c(mean(tt), sd(tt))
#'
#' @export
fct_make_mcs <- function(.n_iter = 10000, .pdf, .mean = NA, .se = NA, .params = NULL, .trunc = FALSE, .digits = 3){

  pdf <- tolower(.pdf)

  if (!pdf %in% c("normal", "lognormal", "gamma", "beta")) {
    stop("fct_make_mcs(): PDF '", .pdf, "' is not supported (normal, lognormal, gamma or beta).")
  }

  ## 1. Normal: mean and standard error ####
  if (pdf == "normal") {
    SIMS <- stats::rnorm(n = .n_iter, mean = .mean, sd = .se)
    if (.trunc) SIMS[SIMS < 0] <- 0
    return(round(SIMS, .digits))
  }

  ## 2. Lognormal, gamma and beta: two parameters ####
  ## The parameters given are used first. Without them, they are calculated
  ## from the mean and its standard error (method of moments), so that the
  ## simulations keep this mean and this standard error.
  has_params <- length(.params) >= 2 && !anyNA(.params[1:2])

  if (has_params) {
    p1 <- .params[1]
    p2 <- .params[2]
  } else {

    if (is.na(.mean) || is.na(.se)) {
      stop("fct_make_mcs(): PDF '", pdf, "' needs a mean and a standard error, or two parameters.")
    }

    ## No uncertainty: the value itself
    if (.se == 0) return(round(rep(.mean, .n_iter), .digits))

    if (pdf %in% c("lognormal", "gamma") && .mean <= 0) {
      stop("fct_make_mcs(): PDF '", pdf, "' needs a mean above 0 (mean: ", .mean, ").")
    }
    if (pdf == "beta" && (.mean <= 0 || .mean >= 1 || .se^2 >= .mean * (1 - .mean))) {
      stop(
        "fct_make_mcs(): PDF 'beta' needs a mean between 0 and 1 and se^2 below mean * (1 - mean) (mean: ",
        .mean, ", se: ", .se, ")."
      )
    }

    if (pdf == "lognormal") {
      ## p1 = mean, p2 = standard deviation of the logarithm of the values
      p2 <- sqrt(log(1 + (.se / .mean)^2))
      p1 <- log(.mean) - p2^2 / 2
    } else if (pdf == "gamma") {
      ## p1 = shape, p2 = scale
      p1 <- (.mean / .se)^2
      p2 <- .se^2 / .mean
    } else {
      ## p1 = shape1 (alpha), p2 = shape2 (beta)
      nu <- .mean * (1 - .mean) / .se^2 - 1
      p1 <- .mean * nu
      p2 <- (1 - .mean) * nu
    }

  }

  SIMS <- if (pdf == "lognormal") {
    stats::rlnorm(n = .n_iter, meanlog = p1, sdlog = p2)
  } else if (pdf == "gamma") {
    stats::rgamma(n = .n_iter, shape = p1, scale = p2)
  } else {
    stats::rbeta(n = .n_iter, shape1 = p1, shape2 = p2)
  }

  round(SIMS, .digits)

}
