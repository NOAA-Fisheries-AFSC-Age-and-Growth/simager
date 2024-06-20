#' Run simulation scenarios
#'
#' Given a true age and reader error, provides
#' @export

sim_scenario <- function(sim_reader_data, tester_ratio=.2, tester_num=2, prioritize=T, seed = 123) {
  set.seed(seed)
  N <- round( length(sim_reader_data$reader) / length(unique(sim_reader_data$reader)) )
  if (prioritize) {
    read_compare <- sim_reader_data %>%
      mutate(abs_error = sd+abs(bias)) %>%
      group_by(reader) %>%
      summarize(mean_abs_error =mean(abs_error)) %>%
      arrange(mean_abs_error)
    reader_list <- read_compare$reader
  } else {
    # randomize - not sure this works at all with Punt program
    reader_list <- sample(unique(sim_reader_data$reader))
  }

  # reader_pairs <- expand_grid(reader=unique(sim_reader_data$reader),tester=unique(sim_reader_data$reader)) %>%
  #   filter(reader!=tester)
  reader_data <-sim_reader_data %>%
    group_by(reader) %>%
    mutate(index = row_number(),
           test_set=0) %>%
    relocate(index, .before=true_age) %>%
    ungroup()

  tester_reads <- reader_data %>%
    group_by(reader) %>%
    slice_sample(n=N * tester_ratio) %>%
    ungroup()

  # Append tester reads, recoding tester to 'reader' when a self-test occurs
  reader_tester_wide <- reader_tester_long <- reader_data # wide for readable table, long for ageing error processing
  for (i in 1:tester_num) {
    col_tester <- paste0('tester_',reader_list[i])
    col_age <- paste0('test_age_',reader_list[i])

    reader_tester_wide <- filter(tester_reads, reader==reader_list[i]) %>%
      select(index, tester=reader, test_age=age_sim) %>%
      rename(!!col_tester:=tester, !!col_age:=test_age) %>%
      left_join(reader_tester_wide, . , by='index') %>%
      mutate( !!col_age:= if_else(reader == !!sym(col_tester), NA, !!sym(col_age)),
              !!col_tester:= if_else(reader == !!sym(col_tester), NA, !!sym(col_tester)))

    reader_tester_long <- reader_tester_wide %>%
      filter(!is.na(!!sym(col_tester))) %>%
      transmute(index=index,
                reader=!!sym(col_tester),
                age_sim=!!sym(col_age),
                test_set=i) %>%
      bind_rows(reader_tester_long, .)
  }

  return(list(tester_wide=reader_tester_wide,
              tester_long=reader_tester_long,
              seed=seed,
              tester_ratio=tester_ratio,
              tester_num=tester_num,
              prioritize=prioritize,
              read_compare = read_compare
              ))

}
