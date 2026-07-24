args <- commandArgs(trailingOnly = TRUE)
file_ext <- if(length(args) >= 1) args[1] else "tab"

source("shuffle_data.R")
source("parsing.R")

run_shuffle_data(file_ext)
run_parsing(file_ext)
