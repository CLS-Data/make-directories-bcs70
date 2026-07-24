library(tidyverse)
library(glue)

get_ukds_folders <- function(){
  tribble(
    ~code, ~ukds_fld, ~sweep_fld,
    "2666", "Birth and 22-Month Subsample, 1970-1972", "0y",
    "2690", "42-Month Subsample, 1973", "42m",
    "2699", "Age 5, Sweep 2 1975", "5y",
    "3535", "Age 16, Sweep 4, 1986", "16y",
    "3723", "Age 10, Sweep 3, 1980", "10y",
    "3833", "Age 26, Sweep 5, 1996", "26y",
    "4715", "Age 21 Sample Survey, 1992", "21y",
    "5225", "Age 16, Sweep 4 Head Teacher Questionnaire, 1986", "16y",
    "5558", "Age 29, Sweep 6, 1999-2000", "29y",
    "5585", "Age 34, Sweep 7, 2004-2005", "34y",
    "5641", "Response Dataset, 1970-2021", "xwave",
    "6095", "Age 16, Sweep 4 Arithmetic Test, 1986", "16y",
    "6557", "Age 38, Sweep 8, 2008-2009", "38y",
    "6941", "Partnership Histories, 1986-2024", "xwave",
    "6943", "Activity Histories, 1986-2024", "xwave",
    "7064", "Age 10, Sweep 3 Special Needs Survey, 1980", "10y",
    "7473", "Age 42, Sweep 9, 2012", "42y",
    "8288", "Age 16, Sweep 4 Reading and Matrices Tests, 1986", "16y",
    "8547", "Age 46, Sweep 10, 2016-2018", "46y",
    "8611", "Age 46, Sweep 10 Accelerometry Data, 2016-2018", "46y",
    "8618", "Age 16, Sweep 4 Dietary Diaries, 1986", "16y",
    "9347", "Age 51, Sweep 11, 2021-2024", "51y"
  )
}

normalize_ext <- function(file_ext){
  ext <- str_to_lower(str_replace(file_ext, "^\\.", ""))
  if(!(ext %in% c("tab", "dta"))){
    stop("file_ext must be 'tab' or 'dta'.")
  }
  ext
}

run_shuffle_data <- function(file_ext = "tab"){
  file_ext <- normalize_ext(file_ext)

  ukds_folders <- get_ukds_folders()
  ukds_dict <- ukds_folders %>%
    select(code, ukds_fld) %>%
    deframe()

  dir.create("UKDS", showWarnings = FALSE)

  unzip_folder <- function(zipped){
    sn <- str_match(basename(zipped), "(\\d{4})")[, 2]
    if(is.na(sn) || !(sn %in% names(ukds_dict))){
      warning(glue("Skipping zip with unknown study code: {zipped}"))
      return(invisible(NULL))
    }

    exdir <- glue("UKDS/{ukds_dict[sn]}")
    unzip(zipped, exdir = exdir)

    # Extract nested UKDA dictionary archives inside mrdoc.
    dict_zips <- list.files(
      exdir,
      pattern = "ukda_data_dictionar(y|ies).*\\.zip$",
      recursive = TRUE,
      full.names = TRUE,
      ignore.case = TRUE
    )

    walk(dict_zips, function(z){
      unzip(z, exdir = file.path(dirname(z), "ukda_data_dictionary"))
    })
  }

  list.files("Zipped", "\\.zip$", full.names = TRUE) %>%
    walk(unzip_folder)

  unique(ukds_folders$sweep_fld) %>%
    walk(~ dir.create(.x, showWarnings = FALSE))

  fld_to_sweep <- function(file){
    parts <- str_split(file, "\\/")[[1]]
    if(length(parts) < 2){
      return(NA_character_)
    }
    ukds_fld <- parts[2]
    sweep_fld <- ukds_folders$sweep_fld[ukds_folders$ukds_fld == ukds_fld]
    if(length(sweep_fld) == 0) NA_character_ else sweep_fld[1]
  }

  data_pattern <- glue("\\.{file_ext}$")
  df_file <- list.files("UKDS", data_pattern, recursive = TRUE, full.names = TRUE) %>%
    tibble(file = .) %>%
    mutate(
      file_name = basename(file),
      folder = map_chr(file, fld_to_sweep),
      new_path = glue("{folder}/{file_name}")
    )

  if(any(is.na(df_file$folder))){
    stop("Could not map one or more data files to a sweep folder.")
  }

  df_file %>%
    select(file, new_path) %>%
    pwalk(~ file.copy(..1, ..2, overwrite = TRUE))

  df_mrdoc <- list.files("UKDS", recursive = TRUE, full.names = TRUE) %>%
    tibble(file = .) %>%
    filter(
      !dir.exists(file),
      str_detect(file, "\\/mrdoc\\/(pdf|ukda_data_dictionary)\\/") |
        str_detect(file, "_file_information\\.rtf$")
    ) %>%
    mutate(
      folder = map_chr(file, fld_to_sweep),
      study_number = str_match(file, "UKDA-([0-9]{4})-tab")[, 2],
      metadata_type = case_when(
        str_detect(file, "_file_information\\.rtf$") ~ "file_information",
        str_detect(file, "\\/mrdoc\\/ukda_data_dictionary\\/") ~ "data_dictionaries",
        str_detect(file, "\\/mrdoc\\/pdf\\/") ~ "pdfs",
        TRUE ~ NA_character_
      ),
      file_name = basename(file),
      new_path = glue("{folder}/metadata/{study_number}/{metadata_type}/{file_name}")
    )

  if(any(is.na(df_mrdoc$folder))){
    stop("Could not map one or more metadata files to a sweep folder.")
  }

  if(any(is.na(df_mrdoc$study_number))){
    stop("Could not parse UKDA study number for one or more metadata files.")
  }

  if(any(is.na(df_mrdoc$metadata_type))){
    stop("Could not classify one or more metadata files into file_information, data_dictionaries, or pdfs.")
  }

  if(anyDuplicated(df_mrdoc$new_path) > 0){
    dup_paths <- unique(df_mrdoc$new_path[duplicated(df_mrdoc$new_path)])
    stop(glue("Metadata filename collision after flattening: {paste(head(dup_paths, 5), collapse = '; ')}"))
  }

  walk(unique(dirname(df_mrdoc$new_path)), ~ dir.create(.x, recursive = TRUE, showWarnings = FALSE))
  df_mrdoc %>%
    select(file, new_path) %>%
    pwalk(~ file.copy(..1, ..2, overwrite = TRUE))

  invisible(list(data_files = df_file, metadata_files = df_mrdoc))
}

if(sys.nframe() == 0){
  args <- commandArgs(trailingOnly = TRUE)
  ext <- if(length(args) >= 1) args[1] else "tab"
  run_shuffle_data(ext)
}