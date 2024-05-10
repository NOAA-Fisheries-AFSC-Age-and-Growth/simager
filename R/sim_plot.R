#' Plot Ageing results
#'
#' Given a true age and reader error, provides
#' @export
## Test data, delete before build

#sim_reader_data = sim_read_age


sim_plot <- function(sim_reader_data, tester_ratio=.2) {
  N <- round( length(sim_reader_data$reader) / length(unique(sim_reader_data$reader)) )

  reader_pairs <- expand_grid(reader=unique(sim_reader_data$reader),tester=unique(sim_reader_data$reader)) %>%
    filter(reader!=tester)

  tester_reads <- sim_reader_data %>%
    group_by(reader) %>%
    slice_sample(n=N * tester_ratio)

  sim_reader_stats <- sim_reader_data %>%
    mutate(sq_residuals= (true_age-age_sim)^2
    ) %>%
    group_by(true_age,reader) %>%
    summarize(rmse=sqrt(mean(sq_residuals)),
              rel_rmse=rmse/mean(age_sim)
    )

}
