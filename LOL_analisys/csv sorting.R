filter_league <- function(input_file,
                          target_value,
                          output_file = "filtered_league.csv",
                          column = "league",
                          sep = "auto") {
  
  # ---- Check the input file --------------------------------
  if (!file.exists(input_file)) stop("Input file not found: ", input_file)
  if (file.size(input_file) == 0) stop("Input file is empty: ", input_file)
  
  # ---- Read the file ---------------------------------------
  use_dt <- requireNamespace("data.table", quietly = TRUE)
  
  if (use_dt) {
    df <- data.table::fread(input_file, sep = sep, encoding = "UTF-8",
                            data.table = FALSE)
  } else {
    message("data.table not installed: using base R (slower on large files).")
    if (sep == "auto") {
      first_line <- readLines(input_file, n = 1, encoding = "UTF-8")
      sep <- if (grepl(";", first_line)) ";" else ","
    }
    df <- read.csv(input_file, sep = sep, stringsAsFactors = FALSE,
                   encoding = "UTF-8", check.names = FALSE)
  }
  
  # ---- Check the column exists -----------------------------
  if (!column %in% names(df)) {
    stop("Column '", column, "' not found. Available columns: ",
         paste(names(df), collapse = ", "))
  }
  
  # ---- Filter (ignores extra spaces and capitalization) ----
  keep <- tolower(trimws(df[[column]])) == tolower(trimws(target_value))
  keep[is.na(keep)] <- FALSE
  filtered <- df[keep, , drop = FALSE]
  
  # ---- Report ----------------------------------------------
  cat("Total rows in input :", nrow(df), "\n")
  cat("Rows matching       :", nrow(filtered), "\n")
  
  # ---- Save (append, never overwrite) ----------------------
  if (nrow(filtered) > 0) {
    
    # does the output file already contain a header line?
    file_has_data <- FALSE
    if (file.exists(output_file) && file.size(output_file) > 0) {
      lines <- readLines(output_file, n = 5, warn = FALSE, encoding = "UTF-8")
      lines <- lines[nzchar(trimws(lines))]      # drop blank lines
      if (length(lines) > 0) {
        file_has_data <- TRUE
        existing_header <- strsplit(lines[1], ",", fixed = TRUE)[[1]]
        existing_header <- gsub('^"|"$', "", trimws(existing_header))
        if (!identical(existing_header, names(filtered))) {
          stop("Columns of the existing output file do not match the new rows.\n",
               "Existing: ", paste(existing_header, collapse = ", "), "\n",
               "New     : ", paste(names(filtered), collapse = ", "))
        }
      }
    }
    
    # if the file existed but was blank, start it fresh
    if (!file_has_data && file.exists(output_file)) file.remove(output_file)
    
    if (use_dt) {
      data.table::fwrite(filtered, output_file,
                         append = file_has_data,
                         col.names = !file_has_data)
    } else {
      write.table(filtered, output_file, sep = ",",
                  row.names = FALSE,
                  col.names = !file_has_data,
                  append = file_has_data,
                  fileEncoding = "UTF-8")
    }
    
    cat(if (file_has_data) "Appended to: " else "Created: ",
        output_file, "\n", sep = "")
  } else {
    cat("No rows matched '", target_value, "'. Nothing saved.\n", sep = "")
    cat("Values found in", column, ":\n")
    print(unique(df[[column]]))
  }
  
  invisible(filtered)
}

# basic call
filter_league("../LoL_2021_2026/LoL_matches_2021_2026.csv", "KeSPA Cup")

filter_league("../LoL_2021_2026/LoL_matches_2021_2026.csv", "LCK")

filter_league("../LoL_2021_2026/LoL_matches_2021_2026.csv", "LPL")

filter_league("../LoL_2021_2026/LoL_matches_2021_2026.csv", "LEC")

filter_league("../LoL_2021_2026/LoL_matches_2021_2026.csv", "LCS")

filter_league("../LoL_2021_2026/LoL_matches_2021_2026.csv", "CBLOL")

filter_league("../LoL_2021_2026/LoL_matches_2021_2026.csv", "MSI")

filter_league("../LoL_2021_2026/LoL_matches_2021_2026.csv", "WLDs")








