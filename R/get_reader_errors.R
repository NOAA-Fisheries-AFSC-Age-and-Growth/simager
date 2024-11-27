#' Simulate Ages
#'
#' Given a vector of true ages and set of reader-testers with error (SD and bias),
#' simulates observed ages formatted into a dataframe. The third column of
#' reader_errors must be the primary reader.
#'
#' @export

get_reader_errors <- function(google_key='1493mfvHBZ5L3gx1eWYFNjzO_AdNBGlTlmtP08Q6Vo2w') {
  # Simulate readers with different errors using constant CV to start
  reader_errors <- data.frame(
    age = rep(age_vec, reader_num),
    reader = c(rep('read',age_num), rep('test',age_num), rep('test2',age_num)),
    cv = c(rep(.17,age_num),rep(0.07,age_num),rep(0.09,age_num)), #study range = .07:.17, mean = .11
    bias = c(rep(1.6,age_num),rep(0,age_num),rep(.6,age_num))  #study range = -.5:1.6, mean = .08
  ) %>%
    mutate(sd = cv*age)

  ## Or pull data from Google Sheet
  reader_errors <- googlesheets4::read_sheet(google_key)
  run_name <- googlesheets4::sheet_names(google_key)
  reader_error_list <- list(run_name, reader_errors)

  return(reader_error_list)
}
