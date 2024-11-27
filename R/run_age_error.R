#' Run AgeingError on read or simulated ages
#'
#' @export

run_age_error <- function (age_data, age_specs, minus_group=1, plus_group=22, ref_age=5,
                           run_name="folder_name", SaveDir=file.path("age_error_results",run_name))
  {

# Data formatting ---------------------------------------------------------
  #run_data_list <- group_split(group_by(age_data[[1]], reader))
  run_data_list <- list(age_data[[1]]) # TODO: this is just the reader-tester scenario, change for multiple readers later
  run_data <- run_data_list[[1]] # this is just the reader-tester scenario
  # read_compare <- age_data$read_compare
  # run_data=run_data_list[[1]] %>% relocate(test_age_test) # for testing only

  # Function for per-reader parallel runs --------------------------------------------------
  run_fn <- function(run_data) {
    # Make and set directory
    run_dir <- file.path(SaveDir, "reader_tester") #hardcoded for reader-tester scenario
    if (!dir.exists(run_dir)) dir.create(run_dir, recursive=T)
    file_dat <- file.path(paste0(run_dir,'/age_error', '.dat'))
    file_spc <- file.path(paste0(run_dir,'/age_error', '.spc'))
    file_out <- file.path(paste0(run_dir,'/age_error', '.out'))


  # format age_data from sim_scenario() for TMB processing
    # calculate min and max ages for all observations
    age_stats <- run_data %>%
      ungroup() %>%
      select(4:ncol(run_data)) %>%
      pivot_longer(cols=everything()) %>%
      summarize(min = min(value, na.rm=T),
                max = max(value, na.rm=T)
      )

    all_ages <- run_data %>%
      ungroup() %>%
      select(4:ncol(run_data)) %>%
      mutate_all(coalesce, -999) %>%
      group_by_all() %>%
      summarize(n_otoliths=n(), .groups='drop') %>%
      relocate(n_otoliths) %>%
      as.matrix()

    # Create files necessary for TMB
    # .dat file from data inputs
    header <- rbind("Range_of_ages",
                    paste(age_stats$min,age_stats$max, sep=" "),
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
                                                    SaveDir = run_dir,
                                                    verbose = FALSE)

    age_error_out <- AgeingError:::ProcessResults(Species = run_name, SaveDir = run_dir, CalcEff = F, verbose = FALSE)

    model_report <- list(file_location = run_dir,
                         model = age_error_model,
                         report = age_error_out)
    write_rds(model_report, file=file.path(paste0(run_dir,'/model_report.rds')))
    save.image(file=file.path(paste0(run_dir,'/workspace.RData')))
    print(age_error_out$ModelSelection)
    write.table(age_error_out$ModelSelection, file=file.path(paste0(run_dir,'/model_selection.txt')))

    return(model_report)
  }


# Execute parallel runs of model to different directories -----------------
  # Order run_data so least-biased is first column
  age_error_runs <- lapply(X=run_data_list, FUN=run_fn)
  return(age_error_runs)

}
