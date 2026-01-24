# 01_import.R
read_ts <- function(file) {
  if (!file.exists(file) || file.size(file) == 0) return(NULL)
  scan(file, quiet = TRUE)
}

import_collection <- function(path) {
  files <- list.files(path, pattern = "\\.txt$", full.names = TRUE)
  ts_list <- lapply(files, read_ts)
  ts_list[!sapply(ts_list, is.null)]
}

