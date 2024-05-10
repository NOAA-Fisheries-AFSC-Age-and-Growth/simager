## Make tables
library(tidyverse)
library(insight)


# Reader error summary ----------------------------------------------------
load("Z:/Research/SimAger/data/pollock_TMA_errors.rda")

reader_sd <- pollock_TMA_errors %>%
  arrange(reader, age) %>%
  pivot_wider(id_cols=age, names_from=reader, values_from=c(sd)) %>%
  format_table() %>%
  export_table(format = "html") %>%
  print()

reader_bias <- pollock_TMA_errors %>%
  arrange(reader, age) %>%
  pivot_wider(id_cols=age, names_from=reader, values_from=c(bias)) %>%
  format_table() %>%
  export_table(format = "html") %>%
  print()

reader_cv <- pollock_TMA_errors %>%
  arrange(reader, age) %>%
  pivot_wider(id_cols=age, names_from=reader, values_from=c(CV)) %>%
  format_table() %>%
  export_table(format = "html") %>%
  print()
