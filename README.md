# Formatting BCS70 UKDS EUL Data Files

This project formats BCS70 UKDS downloads into sweep-level folders, organizes metadata, and creates lookup tables for analysis.

The workflow supports both:
- `.tab` datasets
- `.dta` datasets

## Scripts

The code is split into three scripts:

1. `shuffle_data.R`
- Unzips UKDS study archives in `Zipped/`
- Creates sweep folders (`0y`, `5y`, ..., `xwave`)
- Copies data files into sweep folders
- Copies metadata into:
	- `metadata/<study_number>/file_information/`
	- `metadata/<study_number>/data_dictionaries/`
	- `metadata/<study_number>/pdfs/`

2. `parsing.R`
- Parses metadata after shuffling:
	- `file_information` RTF -> parsed `*_file_information_table.csv`
	- `data_dictionaries` RTF -> parsed `*_variables.csv`
- Encodes each variable's value-label pairs as JSON in `value_labels_json` inside `*_variables.csv`
- Builds:
	- `lookup.csv`
	- `lookup.Rds`
	- `master_file_info_lookup.csv` (root-level concatenated file-info lookup)
- Removes intermediate `.rtf` and `.txt` files for parsed metadata folders

3. `mkdirs_bcs70.R`
- Orchestrator script that chains `shuffle_data.R` then `parsing.R`

## Requirements

- R (https://cran.r-project.org/)
- Optional: RStudio (https://posit.co/download/rstudio-desktop/)
- R packages:
	- `tidyverse`
	- `glue`
	- `haven`
	- `labelled`
- macOS `textutil` is used to convert RTF metadata for parsing

## How To Run

From the `make-directories-bcs70` folder:

```bash
Rscript mkdirs_bcs70.R tab
```

or

```bash
Rscript mkdirs_bcs70.R dta
```

Notes:
- Keep UKDS study downloads zipped and place them in `Zipped/`.
- Use `tab` when your study data files are `.tab`.
- Use `dta` when your study data files are `.dta`.

## Key Outputs

### Sweep data folders

Each sweep folder contains flattened data files (for the chosen extension mode).

### Metadata folders

Per study, metadata is stored under:

`<sweep>/metadata/<study_number>/`

with subfolders:
- `file_information/`
- `data_dictionaries/`
- `pdfs/`

### Lookup files at project root

- `lookup.csv`
- `lookup.Rds`
- `master_file_info_lookup.csv`

`master_file_info_lookup.csv` is built by concatenating all parsed file-information tables, adding:
- resolved `path`
- `file_type`

Rows are removed from the master table if no real file match exists.

## Coverage

This script set is configured for UKDS assets:

2666, 2690, 2699, 3535, 3723, 3833, 4715, 5225, 5558, 5585, 5641, 6095, 6557, 6941, 6943, 7064, 7473, 8288, 8547, 8611, 8618, 9347.