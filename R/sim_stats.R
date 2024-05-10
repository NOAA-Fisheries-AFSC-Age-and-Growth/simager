#' Analyze Ageing results
#'
#' Given a true age and reader error, provides
#' @export
## Test data, delete before build

#sim_reader_data = sim_read_age


sim_stats <- function(sim_reader_data=NULL) {
  sim_reader_stats <- sim_reader_data %>%
    mutate(sq_residuals= (true_age-age_sim)^2
    ) %>%
    group_by(true_age,reader) %>%
    summarize(rmse=sqrt(mean(sq_residuals)),
              rel_rmse=rmse/mean(age_sim)
              )

}
