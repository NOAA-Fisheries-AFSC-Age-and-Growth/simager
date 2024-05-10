#' Run AgeingError on read or simulated ages
#'
#' @export

run_age_error <- function (age_data, age_specs, minus_group=1, plus_group=17, ref_age=5,
                           run_name="beta_1", SaveDir=paste0("age_error_results/",run_name,"/"))
  {
  # Make and set directory
  if (!dir.exists(SaveDir)) dir.create(SaveDir, recursive=T)
  file_dat <- file.path(paste0(SaveDir,'age_error', '.dat'))
  file_spc <- file.path(paste0(SaveDir,'age_error', '.spc'))
  file_out <- file.path(paste0(SaveDir,'age_error', '.out'))
  # Data processing --------------------------------------------------

  # format age_data from sim_scenario() for TMB processing
  all_ages <- age_data[[1]] %>%
    ungroup() %>%
    select(contains("age"), -contains("true")) %>%
    mutate_all(coalesce, -999) %>%
    group_by_all() %>%
    summarize(n_otoliths=n(), .groups='drop') %>%
    relocate(n_otoliths) %>%
    as.matrix()

  # Create files necessary for TMB
  # age_data <- reader_tester_data

  # .dat file from data inputs
  header <- rbind("Range_of_ages",
                  paste(min(age_data$tester_long$age_sim),max(age_data$tester_long$age_sim), sep=" "),
                  "Data_set_1",
                  nrow(all_ages),
                  ncol(all_ages)-1,
                  paste(minus_group, plus_group, ref_age, sep= " "),
                  paste(" ", paste(seq(1, ncol(all_ages)-1), collapse=" "), sep=" ")
  )
  write.table(header,file=file_dat, append=F, quote=F, row.names=F, col.names=F)
  write.table(all_ages, file=file_dat, append=T, quote=F, row.names=F, col.names=F)

  # .spc file
  spec_file <- rbind("# reader BiasOpt SigmaOpt",
                     data.frame(x=apply(age_specs$opts,1, function(r) paste(r, collapse=" "))),
                     "Bias_Pars (low high init, on/off)",
                     data.frame(x=apply(age_specs$bias,1, function(r) paste(r, collapse=" "))),
                     "Sigma_Pars (low high init, on/off)",
                     data.frame(x=apply(age_specs$sigma,1, function(r) paste(r, collapse=" ")))
  )
  write.table(spec_file,file=file_spc, append=F, quote=F, row.names=F, col.names=F)

  # Import TMB data into R
  age_error_dat <- AgeingError:::CreateData(file_dat, NDataSet=1,
                                          verbose=TRUE, EchoFile=file_out)

  age_error_spc <- AgeingError:::CreateSpecs(file_spc,
                                           DataSpecs=age_error_dat, verbose=TRUE)

  age_error_model <- AgeingError::DoApplyAgeError(Species = run_name,
                                                  DataSpecs = age_error_dat,
                                                  ModelSpecsInp = age_error_spc,
                                                  SaveDir = SaveDir,
                                                  verbose = FALSE)

  age_error_out <- AgeingError:::ProcessResults(Species = run_name, SaveDir = SaveDir, CalcEff = F, verbose = FALSE)

  save.image(file=file.path(paste0(SaveDir,'workspace.RData')))
}
