#' Simulate Ages
#'
#' Given a vector of true ages and set of reader-testers with error (SD and bias),
#' simulates observed ages formatted into a dataframe. The third column of
#' reader_errors must be the primary reader.
#'
#' @export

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

  # Assign ages
  # If an estimated age is less than 1, code as 1
  age_estimates <- age_data %>%
    rowwise %>%
    mutate(age_sim = sim_age(true_age,sd,bias) ) %>%
    mutate(age_sim = ifelse(age_sim < 1, 1, age_sim) ) %>%
    pivot_wider(id_cols = c(sample_id, true_age), names_from = reader, values_from = age_sim)

  return(age_estimates)
}
