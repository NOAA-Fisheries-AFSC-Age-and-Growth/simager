#' Run simulation scenarios
#'
#' Given a true age and reader error, provides
#' @export

sim_scenario <- function(age_estimates, reader_errors, tester_ratio=.2, tester_num=2, prioritize=T, seed = 123) {
  set.seed(seed)

  N <- nrow(age_estimates)

  # If prioritize is set to TRUE, then order the list of testers by smallest mean
  # absolute error, otherwise use order reader_errors were provided
  if (prioritize) {
    read_compare <- reader_errors %>%
      mutate(abs_error = sd+abs(bias)) %>%
      group_by(reader) %>%
      summarize(mean_abs_error =mean(abs_error)) %>%
      # mutate(flag = c(1, rep(2,tester_num))) %>%
      arrange(mean_abs_error)
    reader_list <- read_compare$reader
  } else {
    # Use the order the readers were provided
    reader_list <- unique(reader_errors$reader)
    read_compare <- NULL
  }

  reader_order <- data.frame(reader=reader_list) %>%
    mutate(reader_pos = row_number())
  reader_errors <- reader_errors %>%
    inner_join(reader_order, by = 'reader') %>%
    arrange(reader_pos)

  # Randomly sample the number of tests
  # TODO: allow user to specify multiple testers use the same or different subsamples
  # TODO: select samples for each tester independently
  test_id <- sample(age_estimates$sample_id, size = round(N * tester_ratio), replace = FALSE)
  tester_reads <- filter(age_estimates, sample_id %in% test_id) %>%
    select(-c(2:3))

  # TODO: Loop through reader pairs and...
  reader_data <- age_estimates %>%
    select(1:3) %>%
    left_join(tester_reads, by='sample_id') %>%
    mutate(test_set = 1) %>%
    select(sample_id, test_set, true_age, all_of(reader_list))


## Old code for permuting many readers
##
  # select(sample_id, true_age, all_of(reader_list[2]))
  # mutate(index = row_number(),
  #        test_set=0) %>%
  # relocate(index, .before=true_age) %>%
  # ungroup()
  #

  # tester_reads <- reader_data %>%
  #   group_by(reader) %>%
  #   slice_sample(n=N * tester_ratio) %>%
  #   ungroup()
  #
  # # Append tester reads, recoding tester to 'reader' when a self-test occurs
  # reader_tester_wide <- reader_tester_long <- reader_data # wide for readable table, long for ageing error processing
  # for (i in 1:tester_num) {
  #   col_tester <- paste0('tester_',reader_list[i])
  #   col_age <- paste0('test_age_',reader_list[i])
  #
  #   reader_tester_wide <- filter(tester_reads, reader==reader_list[i]) %>%
  #     select(index, tester=reader, test_age=age_sim) %>%
  #     rename(!!col_tester:=tester, !!col_age:=test_age) %>%
  #     left_join(reader_tester_wide, . , by='index') %>%
  #     mutate( !!col_age:= if_else(reader == !!sym(col_tester), NA, !!sym(col_age)),
  #             !!col_tester:= if_else(reader == !!sym(col_tester), NA, !!sym(col_tester)))
  #
  #   reader_tester_long <- reader_tester_wide %>%
  #     filter(!is.na(!!sym(col_tester))) %>%
  #     transmute(index=index,
  #               reader=!!sym(col_tester),
  #               age_sim=!!sym(col_age),
  #               test_set=i) %>%
  #     bind_rows(reader_tester_long, .)
  # }

  return(list(reader_data = reader_data,
              reader_list = reader_list,
              seed=seed,
              tester_ratio=tester_ratio,
              tester_num=tester_num,
              prioritize=prioritize,
              reader_errors = reader_errors,
              read_compare = read_compare
              ))

}
