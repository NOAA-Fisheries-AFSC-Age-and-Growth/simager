library(tidyverse)

dat_prime <- read_csv(here::here('data-raw','EBS_Pollock_Study_2024.csv'))

pollock_study_data <- dat_prime %>%
  pivot_longer(cols=c(-survey,-vessel,-specimen,-length_mm,-collection_date),
                          names_to = 'age_type',
                          values_to = 'age') %>%
  separate_wider_delim(age_type, '_age', names = c('age_method', 'age_reader'))

usethis::use_data(pollock_study_data, overwrite=T)


dat_prime <- read_csv(here::here('data-raw','Reader_Errors_EBS_Pollock_Study_2024.csv'))

pollock_TMA_errors <- dat_prime

usethis::use_data(pollock_TMA_errors, overwrite=T)


# dat_prime <- read_csv(here::here('data-raw','Reader_Errors_EBS_Pollock_Study_2024.csv'))
#
# pollock_TMA_errors <- dat_prime
#
# usethis::use_data(pollock_study_errors, overwrite=T)
