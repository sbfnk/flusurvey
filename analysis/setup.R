## Paths shared by the analysis scripts. The survey responses and everything
## derived from them stay outside the repository: FLUSURVEY_DATA names the
## combined data file, and results go to FLUSURVEY_OUTPUT, by default an
## "outputs" folder next to the data file. A script that only reads earlier
## results needs FLUSURVEY_OUTPUT alone.
data_file <- Sys.getenv("FLUSURVEY_DATA")

## The combined data file, for the scripts that read it
survey_data_file <- function() {
  if (!nzchar(data_file) || !file.exists(data_file)) {
    stop(
      "Set FLUSURVEY_DATA to the combined data file ",
      "(flusurvey_raw_<first year>_<last year>.rds).",
      call. = FALSE
    )
  }
  data_file
}

output_dir <- Sys.getenv("FLUSURVEY_OUTPUT")
if (!nzchar(output_dir)) {
  if (!nzchar(data_file) || !file.exists(data_file)) {
    stop(
      "Set FLUSURVEY_DATA to the combined data file ",
      "(flusurvey_raw_<first year>_<last year>.rds), ",
      "or FLUSURVEY_OUTPUT to the folder for results.",
      call. = FALSE
    )
  }
  output_dir <- file.path(dirname(data_file), "outputs")
}
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

## The path of a file in the output folder
output_path <- function(...) file.path(output_dir, ...)
