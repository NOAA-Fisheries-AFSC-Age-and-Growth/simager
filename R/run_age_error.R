#' Run AgeingError on read or simulated ages
#'
#' @export

run_age_error <- function (age_data, age_specs, minus_group=1, plus_group=17, ref_age=2,
                           run_name="folder_name", SaveDir=file.path("age_error_results",run_name))
  {

# Data formatting ---------------------------------------------------------
  # reorder read and test so unbiased is first
  run_data <- age_data$reader_data %>%
  select(1:3,5,4,everything())

  # Make and set directory
  run_dir <- SaveDir
  if (!dir.exists(run_dir)) dir.create(run_dir, recursive=T)
  file_dat <- 'age_error.dat'
  file_spc <- 'age_error.spc'
  file_out <- 'age_error.out'
  file_dat_path <- file.path(run_dir,'age_error.dat')
  file_spc_path <- file.path(run_dir,'age_error.spc')
  file_out_path <- file.path(run_dir,'age_error.out')

# format age_data from sim_scenario() for TMB processing
  all_ages <- run_data %>%
    ungroup() %>%
    select(4:ncol(run_data))

  # Create files necessary for TMB
  # .dat file from data inputs
  write_data_file(dat = all_ages,  
  dir=run_dir,
  file_name=file_dat,
  minage = 1,
  maxage = 30,
  plusage = 15)
  
  write_files(
    dat = all_ages,
    dir=run_dir,
    file_dat = file_dat,
    file_specs = file_spc,
    minage = 1,
    maxage = 30,
    plusage = 15,
    biasopt = age_specs$biasopt,
    sigopt = age_specs$sigopt
  )
 
  
  # Import TMB data into R
  age_error_dat <- AgeingError:::load_data(file_dat_path, NDataSet=1,
                                          verbose=TRUE, EchoFile=file_out_path)

  age_error_spc <- AgeingError:::load_specs(file_spc_path,
                                           DataSpecs=age_error_dat, verbose=TRUE)

  age_error_model <- AgeingError::DoApplyAgeError(Species = run_name,
                                                  DataSpecs = age_error_dat,
                                                  ModelSpecsInp = age_error_spc,
                                                  SaveDir = run_dir,
                                                  verbose = TRUE)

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
