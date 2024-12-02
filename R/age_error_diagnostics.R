#' Run model diagnostics on AgeingError results
#'
#' @export

calc_rmse <- function(observed, predicted) {
  rmse <- sqrt(mean((observed - predicted)^2))
  return(rmse)
}

# AIC and BIC no longer needed as AgeingError package produces them --------

# age_error_aic <- function (run_dir) {
#   load(file.path(run_dir, "workspace.RData"))
#     Df <- as.numeric(scan(file.path(run_dir, "agemat.par"), comment.char = "%", what = "character",
#                           quiet = TRUE)[6])
#     Nll <- as.numeric(scan(file.path(RunFile, "agemat.par"), comment.char = "%", what = "character",
#                            quiet = TRUE)[11])
#     n <- sum(ifelse(dat[, -1] == -999, 0, 1))
#     Aic <- 2 * Nll + 2 * Df
#     Aicc <- Aic + 2 * Df * (Df + 1)/(n - Df - 1)
#     return(Aicc)
# }

# age_error_bic <- function() {
#   BIC=(num pars)*ln(num data) + 2*NLL
#
#   the code currently is
#
#   Df <- as.numeric(scan(file.path(RunFile, "agemat.par"), comment.char = "%", what = "character",
#                         quiet = TRUE)[6])
#   Nll <- as.numeric(scan(file.path(RunFile, "agemat.par"), comment.char = "%", what = "character",
#                          quiet = TRUE)[11])
#   n <- sum(ifelse(dat[, -1] == -999, 0, 1))
#   Aic <- 2 * Nll + 2 * Df
#
#   so
#
#   BIC <-2*Nll + Df*log(n)
# }
