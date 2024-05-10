#' Simulate a reader age from true age and error parameters
#'
#' @export

sim_age <- function(age_true, sd, bias=0) {
  age <- age_true + bias
  age_sim = round(rnorm(1, mean=age, sd=sd))
  return(age_sim)
}
