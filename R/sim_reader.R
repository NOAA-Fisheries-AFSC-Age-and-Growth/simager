#' Simulate Ages
#' @export

sim_reader <- function(age_data=NULL, name) {
  require(tidyverse)

## Check inputs
  if (length(ages) != length(age_sd)) stop("age and standard deviation vectors are unequal")
  if (is.null(age_bias)) {
    message("no biases provided")
  } else {
    if (length(ages) != length(age_bias)) stop("age and bias vectors are unequal")
  }
}

sim_age <- function(age_true, sd, bias=0) {
  age <- age_true + bias
  age_sim = round(rnorm(1, mean=age, sd=sd))
  return(age_sim)
}


sim_read_age <- age_data %>%
  rowwise %>%
  mutate(age_sim = sim_age() )

