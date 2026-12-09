# R/helpers.R
# Helper functions for data loading, validation, filtering, and metrics.
# Relies on untouched `flag_points()` and `ad_pvalue()` sourced from functions.R.

validate_and_load_csv <- function(file_path) {
  df <- tryCatch(
    read.csv(file_path, stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e) stop("Could not read CSV file: ", e$message)
  )
  
  if (ncol(df) < 2) {
    stop("The uploaded file must contain a 'date' column and at least one product column.")
  }
  
  # Normalize date column name check (case-insensitive)
  date_col_idx <- which(tolower(trimws(names(df))) == "date")
  if (length(date_col_idx) != 1) {
    stop("The uploaded file must contain exactly one 'date' column.")
  }
  names(df)[date_col_idx] <- "date"
  
  # Parse dates strictly as Date objects
  parsed_dates <- as.Date(as.character(df$date))
  if (any(is.na(parsed_dates))) {
    stop("Some entries in the 'date' column could not be parsed as YYYY-MM-DD dates.")
  }
  df$date <- parsed_dates
  
  # Record original CSV line number (Row 1 = header, Row 2 = first data row)
  # Also store 1-based data row index for clarity
  df$.csv_line <- seq_len(nrow(df)) + 1L
  df$.data_row <- seq_len(nrow(df))
  
  # Identify product columns and coerce to numeric
  product_cols <- setdiff(names(df), c("date", ".csv_line", ".data_row"))
  for (col in product_cols) {
    df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
  }
  
  list(
    data = df,
    products = product_cols,
    min_date = min(df$date, na.rm = TRUE),
    max_date = max(df$date, na.rm = TRUE)
  )
}

prepare_product_series <- function(df, product, date_range,
                                   run_threshold = 70,
                                   run_length = 3,
                                   single_threshold = 140) {
  if (is.null(product) || !(product %in% names(df))) {
    return(NULL)
  }
  
  sub_df <- df[
    df$date >= date_range[1] &
      df$date <= date_range[2] &
      !is.na(df[[product]]),
    c("date", ".csv_line", ".data_row", product),
    drop = FALSE
  ]
  
  names(sub_df)[4] <- "residue"
  
  if (nrow(sub_df) == 0) {
    return(data.frame(
      date = as.Date(character()),
      .csv_line = integer(),
      .data_row = integer(),
      residue = numeric(),
      flagged = logical()
    ))
  }
  
  # Sort chronologically so run-length encoding reflects true production sequence
  sub_df <- sub_df[order(sub_df$date, sub_df$.data_row), , drop = FALSE]
  rownames(sub_df) <- NULL
  
  # Call client's unmodified flag_points() function
  sub_df$flagged <- flag_points(
    values = sub_df$residue,
    run_threshold = run_threshold,
    run_length = run_length,
    single_threshold = single_threshold
  )
  
  sub_df
}

compute_residue_metrics <- function(active_df) {
  if (is.null(active_df) || nrow(active_df) == 0) {
    return(list(
      total_days = 0L,
      zero_count = 0L,
      positive_values = numeric(0),
      positive_count = 0L,
      ad_p = NA_real_,
      ad_note = "No production days in selected range."
    ))
  }
  
  vals <- active_df$residue
  zero_count <- sum(vals == 0, na.rm = TRUE)
  pos_vals <- vals[vals > 0]
  pos_count <- length(pos_vals)
  
  # nortest::ad.test requires sample size > 7
  if (pos_count < 8) {
    ad_p <- NA_real_
    ad_note <- sprintf("Need at least 8 positive results for Anderson-Darling test (currently %d).", pos_count)
  } else if (length(unique(pos_vals)) < 2) {
    ad_p <- NA_real_
    ad_note <- "All positive results are identical; normality test undefined."
  } else {
    ad_p <- ad_pvalue(pos_vals)
    ad_note <- if (ad_p < 0.05) {
      "p < 0.05: departs from normality"
    } else {
      "p >= 0.05: consistent with normality"
    }
  }
  
  list(
    total_days = nrow(active_df),
    zero_count = as.integer(zero_count),
    positive_values = pos_vals,
    positive_count = as.integer(pos_count),
    ad_p = ad_p,
    ad_note = ad_note
  )
}