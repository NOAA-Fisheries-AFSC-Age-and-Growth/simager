#' Simulate Ages
#'
#' Given a true age and reader error, provides
#' @export
## Test data, delete before build
# load("Z:/Research/SimAger/data/pollock_TMA_errors.rda")
# age_error_data = data.frame(true_age = sample(seq(3,17), 100, replace=T)) %>%
#   inner_join(pollock_TMA_errors, by = c('true_age'='age'), relationship = "many-to-many")


sim_reader <- function(true_ages, reader_errors) {

# Check inputs
# TODO:  reapply after code functions correctly, issue #1
  # if (!c("true_age") %in% names(age_error_data)) stop("column 'true_age' not found in data")
  # if (!c("reader") %in% names(age_error_data)) stop("column 'reader' not found in data")
  # if (!c("sd") %in% names(age_error_data)) stop("column 'sd' not found in data")
  # if (!c("bias") %in% names(age_error_data)) {
  #   message("no biases provided")
  # }

  # Combine true ages and errors
  age_data <- true_ages %>%
    inner_join(reader_errors, by = c('true_age'='age'), relationship = "many-to-many")

  #Assign ages
  age_estimates <- age_data %>%
    rowwise %>%
    mutate(age_sim = sim_age(true_age,sd,bias) ) %>%
    pivot_wider(id_cols = c(sample_id, true_age), names_from = reader, values_from = age_sim)

  return(age_estimates)
}
