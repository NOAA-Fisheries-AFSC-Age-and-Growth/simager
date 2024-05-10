#' Simulate Ages
#'
#' Given a true age and reader error, provides
#' @export
## Test data, delete before build
# load("Z:/Research/SimAger/data/pollock_TMA_errors.rda")
# age_error_data = data.frame(true_age = sample(seq(3,17), 100, replace=T)) %>%
#   inner_join(pollock_TMA_errors, by = c('true_age'='age'), relationship = "many-to-many")


sim_reader <- function(age_error_data=NULL) {

# Check inputs
  if (!c("true_age") %in% names(age_error_data)) stop("column 'true_age' not found in data")
  if (!c("reader") %in% names(age_error_data)) stop("column 'reader' not found in data")
  if (!c("sd") %in% names(age_error_data)) stop("column 'sd' not found in data")
  if (!c("bias") %in% names(age_error_data)) {
    message("no biases provided")
  }

  #Assign ages
  sim_read_age <- age_error_data %>%
    rowwise %>%
    mutate(age_sim = sim_age(true_age,sd,bias) )

  return(sim_read_age)
}
