library(tidyverse)
library(glue)
library(haven)
library(labelled)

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

convert_rtf_to_txt <- function(rtf_file){
  txt_file <- str_replace(rtf_file, "(?i)\\.rtf$", ".txt")

  if(!nzchar(Sys.which("textutil"))){
    stop("textutil was not found. RTF-to-text conversion requires macOS textutil.")
  }

  txt_lines <- system2("textutil", c("-convert", "txt", "-stdout", rtf_file), stdout = TRUE)
  write_lines(txt_lines, txt_file)
}

convert_rtf_to_html <- function(rtf_file){
  html_file <- str_replace(rtf_file, "(?i)\\.rtf$", ".html")

  if(!nzchar(Sys.which("textutil"))){
    stop("textutil was not found. RTF-to-HTML conversion requires macOS textutil.")
  }

  html_lines <- system2("textutil", c("-convert", "html", "-stdout", rtf_file), stdout = TRUE)
  write_lines(html_lines, html_file)
  html_file
}

# The file-information RTFs are real tables, so they are read as tables.
#
# The previous version converted them to plain text and paired the resulting
# lines off two at a time - file name, description, file name, description.
# That assumes every cell occupies exactly one line, and a wrapped description
# breaks it silently: from that row on, names and descriptions are swapped.
# In study 8547 the description of `bcs_age46_main` wraps, and the six data
# files listed after it - medication, nutrients, persongrid, qualifications,
# relationships, unfolding - all landed in the description column, were never
# looked for on disk, and so never reached master_file_info_lookup.csv. The
# names that took their place ("Nutrient Data File", ...) matched nothing and
# were dropped. Nothing warned, because the line count stayed even.
#
# Converting to HTML keeps the cell boundaries, so a wrapped description stays
# one cell and no assumption about line counts is needed.
parse_file_information_html <- function(html_file){
  tables <- rvest::read_html(html_file) %>% rvest::html_elements("table")

  if(length(tables) == 0){
    warning(glue("No table found in {html_file}"))
    return(invisible(NULL))
  }

  clean_cell <- function(x) str_squish(str_replace_all(x, " ", " "))

  out <- tables %>%
    map(~ rvest::html_table(.x, header = FALSE, trim = TRUE)) %>%
    keep(~ ncol(.x) >= 2) %>%
    map(~ .x %>%
          select(file_name = 1, description = 2) %>%
          mutate(across(everything(), as.character))) %>%
    bind_rows() %>%
    mutate(across(everything(), clean_cell)) %>%
    filter(
      file_name != "",
      !(str_to_lower(file_name) == "file name" &
          str_to_lower(description) == "description of file")
    )

  if(nrow(out) == 0){
    warning(glue("No table rows found in {html_file}"))
    return(invisible(NULL))
  }

  # A real file name never contains whitespace. One that does means the table
  # was not read as a table and every row after it is suspect. Stop, rather
  # than write a CSV that looks plausible and quietly loses files.
  suspect <- out %>% filter(str_detect(file_name, "\\s"))
  if(nrow(suspect) > 0){
    stop(glue(
      "{html_file}: {nrow(suspect)} file name(s) contain whitespace, so the ",
      "table was not parsed as a table: ",
      "{paste(head(suspect$file_name, 3), collapse = ' | ')}"
    ))
  }

  out_file <- str_replace(html_file, "(?i)\\.html$", "_table.csv")
  write_csv(out, out_file)
  invisible(out)
}

parse_data_dictionary_txt <- function(txt_file){
  json_escape <- function(x){
    x %>%
      str_replace_all("\\\\", "\\\\\\\\") %>%
      str_replace_all('"', '\\\\"')
  }

  lines <- read_lines(txt_file)
  lines <- str_replace_all(lines, "\t", " ")

  pos_idx <- which(str_detect(lines, "^\\s*Pos\\.\\s*=\\s*\\d+"))
  if(length(pos_idx) == 0){
    warning(glue("No variable blocks found in {txt_file}"))
    return(invisible(NULL))
  }

  block_ends <- c(pos_idx[-1] - 1, length(lines))
  var_rows <- vector("list", length(pos_idx))
  label_rows <- list()

  for(i in seq_along(pos_idx)){
    block <- lines[pos_idx[i]:block_ends[i]]
    block_trim <- str_trim(block)

    header <- str_squish(block_trim[1])
    pos_val <- as.integer(str_match(header, "Pos\\.\\s*=\\s*(\\d+)")[, 2])
    var_name <- str_match(header, "Variable\\s*=\\s*([^=]+?)\\s+Variable\\s+label\\s*=")[, 2] %>% str_squish()
    var_label <- str_match(header, "Variable\\s+label\\s*=\\s*(.*)$")[, 2] %>% str_squish()

    type_line <- block_trim[str_detect(block_trim, "^This variable is")][1]
    var_type <- ifelse(
      is.na(type_line),
      NA_character_,
      str_match(type_line, "^This variable is\\s+([^,]+),")[, 2] %>% str_squish()
    )
    measure_level <- ifelse(
      is.na(type_line),
      NA_character_,
      str_match(type_line, "measurement level is\\s+(.+)$")[, 2] %>% str_squish()
    )

    missing_line <- block_trim[str_detect(block_trim, "^SPSS user missing values\\s*=")][1]
    missing_values <- ifelse(
      is.na(missing_line),
      NA_character_,
      str_match(missing_line, "^SPSS user missing values\\s*=\\s*(.*)$")[, 2] %>% str_squish()
    )

    var_rows[[i]] <- tibble(
      pos = pos_val,
      variable = var_name,
      variable_label = var_label,
      variable_type = var_type,
      measurement_level = measure_level,
      spss_user_missing_values = missing_values
    )

    value_lines <- block_trim[str_detect(block_trim, "^Value\\s*=")]
    if(length(value_lines) > 0){
      value_tbl <- tibble(raw = value_lines) %>%
        mutate(
          value = str_match(raw, "^Value\\s*=\\s*(.*?)\\s+Label\\s*=")[, 2] %>% str_squish(),
          label = str_match(raw, "Label\\s*=\\s*(.*)$")[, 2] %>% str_squish(),
          pos = pos_val,
          variable = var_name
        ) %>%
        select(pos, variable, value, label)
      label_rows[[length(label_rows) + 1]] <- value_tbl
    }
  }

  var_out <- bind_rows(var_rows) %>% arrange(pos)
  val_out <- if(length(label_rows) == 0) {
    tibble(pos = integer(), variable = character(), value = character(), label = character())
  } else {
    bind_rows(label_rows) %>% arrange(pos)
  }

  val_json <- if(nrow(val_out) == 0){
    tibble(pos = integer(), variable = character(), value_labels_json = character())
  } else {
    val_out %>%
      mutate(
        value = coalesce(value, ""),
        label = coalesce(label, ""),
        value_esc = json_escape(value),
        label_esc = json_escape(label),
        item_json = glue('{{"value":"{value_esc}","label":"{label_esc}"}}')
      ) %>%
      group_by(pos, variable) %>%
      summarise(value_labels_json = glue("[{paste(item_json, collapse = ',')}]"), .groups = "drop")
  }

  var_out <- var_out %>%
    left_join(val_json, by = c("pos", "variable")) %>%
    mutate(value_labels_json = coalesce(value_labels_json, "[]"))

  var_file <- str_replace(txt_file, "(?i)\\.txt$", "_variables.csv")
  write_csv(var_out, var_file)
}

build_master_file_info_lookup <- function(output_file = "master_file_info_lookup.csv"){
  table_paths <- list.files(
    pattern = "_file_information_table\\.csv$",
    recursive = TRUE,
    full.names = FALSE,
    ignore.case = TRUE
  ) %>%
    tibble(source_table_path = .) %>%
    filter(str_detect(source_table_path, "^[^/]+/metadata/[0-9]{4}/file_information/"))

  if(nrow(table_paths) == 0){
    write_csv(
      tibble(
        study_number = character(),
        sweep = character(),
        file_name = character(),
        description = character(),
        file_type = character(),
        path = character(),
        source_table_path = character()
      ),
      output_file
    )
    return(invisible(NULL))
  }

  combined <- table_paths %>%
    mutate(
      sweep = str_match(source_table_path, "^([^/]+)/")[, 2],
      study_number = str_match(source_table_path, "/metadata/([0-9]{4})/")[, 2],
      rows = map(source_table_path, ~ read_csv(.x, show_col_types = FALSE))
    ) %>%
    select(source_table_path, sweep, study_number, rows) %>%
    unnest(cols = rows)

  sweep_index <- combined %>%
    distinct(sweep) %>%
    mutate(
      idx = map(sweep, function(sw){
        list.files(sw, recursive = TRUE, full.names = FALSE) %>%
          tibble(path = .) %>%
          mutate(
            sweep = sw,
            base_no_ext = tools::file_path_sans_ext(basename(path)),
            file_type = str_to_lower(tools::file_ext(path))
          ) %>%
          filter(
            !str_detect(path, "_file_information_table\\.csv$"),
            !str_detect(path, "(^|/)master_file_info_lookup\\.csv$"),
            !str_detect(path, "(^|/)lookup\\.(csv|Rds)$")
          )
      })
    ) %>%
    pull(idx) %>%
    bind_rows()

  # Prefer same-study matches first; if none exist, fallback to any sweep-level match.
  candidates <- combined %>%
    left_join(
      sweep_index,
      by = c("sweep" = "sweep", "file_name" = "base_no_ext"),
      relationship = "many-to-many"
    ) %>%
    mutate(
      path_check = ifelse(is.na(path), "", path),
      same_study_match = str_detect(path_check, glue("/metadata/{study_number}/")),
      has_path = !is.na(path)
    )

  best_matches <- candidates %>%
    group_by(study_number, sweep, file_name, description, source_table_path) %>%
    arrange(desc(has_path), desc(same_study_match), path, .by_group = TRUE) %>%
    slice(1) %>%
    ungroup() %>%
    filter(has_path)

  master <- best_matches %>%
    select(study_number, sweep, file_name, description, file_type, path, source_table_path) %>%
    distinct() %>%
    arrange(sweep, study_number, file_name, path)

  write_csv(master, output_file)
}

cleanup_metadata_text_files <- function(rtf_path){
  # .html as well as .txt now: file_information is converted to HTML, and an
  # orphaned intermediate would be picked up by a later list.files() sweep.
  for(ext in c(".txt", ".html")){
    intermediate <- str_replace(rtf_path, "(?i)\\.rtf$", ext)
    if(file.exists(intermediate)){
      file.remove(intermediate)
    }
  }

  if(file.exists(rtf_path)){
    file.remove(rtf_path)
  }
}

cleanup_legacy_value_labels_csv <- function(){
  legacy_files <- list.files(
    pattern = "_value_labels\\.csv$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  if(length(legacy_files) > 0){
    file.remove(legacy_files)
  }
}

make_lookfor <- function(file, file_ext){
  if(file_ext == "dta"){
    data <- read_dta(file, n_max = 1)
    labels <- var_label(data, unlist = TRUE) %>% unname()
    value_labels <- map(data, val_labels)
  } else {
    data <- read_tsv(file, n_max = 1, show_col_types = FALSE)
    labels <- rep(NA_character_, ncol(data))
    value_labels <- rep(list(NULL), ncol(data))
  }

  tibble(
    pos = seq_len(ncol(data)),
    variable = names(data),
    label = labels,
    col_type = map_chr(data, vctrs::vec_ptype_abbr),
    value_labels = value_labels
  )
}

run_parsing <- function(file_ext = "tab"){
  file_ext <- normalize_ext(file_ext)

  rtf_files <- list.files(pattern = "\\.rtf$", recursive = TRUE, full.names = FALSE, ignore.case = TRUE) %>%
    tibble(new_path = .) %>%
    filter(str_detect(new_path, "^[^/]+/metadata/[0-9]{4}/(file_information|data_dictionaries|pdfs)/")) %>%
    mutate(
      metadata_type = case_when(
        str_detect(new_path, "/file_information/") ~ "file_information",
        str_detect(new_path, "/data_dictionaries/") ~ "data_dictionaries",
        TRUE ~ "pdfs"
      )
    )

  # file_information is a table, so it goes through HTML where the cell
  # boundaries survive. data_dictionaries is a line-oriented block format
  # ("Pos. = 1 Variable = ..."), which plain text reads correctly.
  rtf_files %>%
    filter(metadata_type == "file_information") %>%
    pull(new_path) %>%
    walk(~ parse_file_information_html(convert_rtf_to_html(.x)))

  rtf_files %>%
    filter(metadata_type == "data_dictionaries") %>%
    pull(new_path) %>%
    walk(convert_rtf_to_txt)

  rtf_files %>%
    filter(metadata_type == "data_dictionaries") %>%
    mutate(txt_path = str_replace(new_path, "(?i)\\.rtf$", ".txt")) %>%
    pull(txt_path) %>%
    walk(parse_data_dictionary_txt)

  rtf_files %>%
    filter(metadata_type %in% c("file_information", "data_dictionaries")) %>%
    pull(new_path) %>%
    walk(cleanup_metadata_text_files)

  cleanup_legacy_value_labels_csv()

  sweeps <- get_ukds_folders() %>%
    pull(sweep_fld) %>%
    unique()

  sweep_regex <- glue("^({paste(sweeps, collapse = '|')})/")
  data_pattern <- glue("\\.{file_ext}$")

  df_file <- list.files(pattern = data_pattern, recursive = TRUE, full.names = FALSE) %>%
    tibble(new_path = .) %>%
    filter(
      str_detect(new_path, sweep_regex),
      !str_detect(new_path, "/metadata/")
    ) %>%
    mutate(
      folder = str_extract(new_path, "^[^/]+"),
      dta = basename(new_path)
    )

  if(nrow(df_file) == 0){
    stop(glue("No .{file_ext} files were found in sweep folders."))
  }

  lookup <- df_file %>%
    mutate(lookup = map(new_path, ~ make_lookfor(.x, file_ext))) %>%
    select(folder, dta, lookup) %>%
    unnest(cols = lookup)

  lookup %>%
    select(-any_of("value_labels")) %>%
    write_csv("lookup.csv")

  saveRDS(lookup, file = "lookup.Rds")

  build_master_file_info_lookup("master_file_info_lookup.csv")

  invisible(lookup)
}

if(sys.nframe() == 0){
  args <- commandArgs(trailingOnly = TRUE)
  ext <- if(length(args) >= 1) args[1] else "tab"
  run_parsing(ext)
}
