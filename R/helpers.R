# R/helpers.R
# Helper functions for data loading, validation, filtering, and metrics.
# Relies on `flag_points()` and `ad_pvalue()` from functions.R.

# I separated the helper functions to keep the app focused on just the UI, functions
# can also be tested and edited in here without confusing the app functionality 
# with functions.

# Function 1: load and validate uploaded CSV 
validate_and_load_csv <- function(file_path) {
  # tryCatch and stringsAsFactors = FALSE, check.names = FALSE ensures an incorrectly
  # formatted CSV will fail with an error message rather than the app just crashing.
  df <- tryCatch(
    read.csv(file_path, stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e) stop("Could not read CSV file: ", e$message)
  )
  
  if (ncol(df) < 2) {
    stop("The uploaded file must contain a 'date' column and at least one product column.")
  }
  # This function requires at least two columns, as we know each file has one date
  # column and at least one column, as each column contains the residue values of
  # each product made that day. It is possible for there only to be 2 columns,
  # but never less than that.
  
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
  
  # Store the data row number as we will call this later in the table of 
  # flagged values under the time series plot.
  df$.data_row <- seq_len(nrow(df))
  
  # Identify product columns and coerce them to numeric data type
  # It's very common for data that should be numeric to be entered as different 
  # datatypes, this is an easily avoidable error. 
  # Text and blanks marked NA.
  product_cols <- setdiff(names(df), c("date", ".data_row"))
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

# Function 2: narrows down dataset to one product and date range to be displayed
# on KPI cards and plots
prepare_product_series <- function(df, product, date_range,
                                   run_threshold = 70,
                                   run_length = 3,
                                   single_threshold = 140)
  # Input default thresholds laid out by business
  {
  if (is.null(product) || !(product %in% names(df))) {
    return(NULL)
  } 

# Makes sure if a product hasn't been selected yet or doesn't exist in df,
# just shows NULL
  
  sub_df <- df[
    df$date >= date_range[1] &
      df$date <= date_range[2] &
      !is.na(df[[product]]),
    c("date", ".data_row", product),
    drop = FALSE
  ]
# Filters to date range input by user, drops any blank values as we know that
# product just wasn't measured that day. Ensures app doesn't crash at expected
# blanks in time series.

  names(sub_df)[names(sub_df) == product] <- "residue"
# Rename selected product column so downstream plots and metrics using one
  # standardized name
  
  if (nrow(sub_df) == 0) {
    return(data.frame(
      date = as.Date(character()),
      .data_row = integer(),
      residue = numeric(),
      flagged = logical()
    ))
  }
# Return empty dataframe if nothing in the dataset matches the date range and/or
  # product selected by user. Prevents errors.
  
  # Sort chronologically as possible for raw data to be out of order
  sub_df <- sub_df[order(sub_df$date, sub_df$.data_row), , drop = FALSE]
  rownames(sub_df) <- NULL
  
  # Call client's flag_points() function

  sub_df$flagged <- flag_points(
    values = sub_df$residue,
    run_threshold = run_threshold,
    run_length = run_length,
    single_threshold = single_threshold
  )
  
  sub_df
# This attaches the additional column marking data value as flagged or not,
# must calculate this within the function so the data reflects live threshold changes.
}

# Function 3: Calculating summary numbers for KPI and normality test cards and
# the positive residue density plot.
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
# returns structured list with zeroed counts and error message so KPI cards and 
# density plot don't error out due to inconsistent data frame shape caused by no records.
  
  vals <- active_df$residue
  zero_count <- sum(vals == 0, na.rm = TRUE)
  pos_vals <- vals[vals > 0]
  pos_count <- length(pos_vals)
# Separate zero values and above zero values and count each

# nortest::ad.test() requires at least 8 observations, wrap this in an if statement
# to ensure a logical error message is displayed to user 

  if (pos_count < 8) {
    ad_p <- NA_real_
    ad_note <- sprintf("Need at least 8 positive results for Anderson-Darling test (currently %d).", pos_count)
  } else if (length(unique(pos_vals)) < 2) {
    ad_p <- NA_real_
    ad_note <- "All positive results are identical; normality test undefined."
# If all values are the same, variance is zero and normality testing isn't well
    # defined. This returns the error to the user for further data inspection.
    # This error ensures there isn't a misleading p-value displayed.
  } else {
    ad_p <- ad_pvalue(pos_vals)
    ad_note <- if (ad_p < 0.05) {
      "p < 0.05: departs from normality"
    } else {
      "p >= 0.05: consistent with normality"
    }
  }
# Check p-value against standard 0.05 threshold; threshold is not specified in  
# brief so 0.05 chosen. Ensure messages at bottom of KPI card are clear and informative.
  list(
    total_days = nrow(active_df),
    zero_count = as.integer(zero_count),
    positive_values = pos_vals,
    positive_count = as.integer(pos_count),
    ad_p = ad_p,
    ad_note = ad_note
  )
}
# Store all of this information in a list so server doesn't have to refilter
# for each visual that uses this information (KPIS, Anderson-Darling, Density plot)

# Function 4: clean up any vector to TRUE/FALSE logical vector with no NAs
# This logic is the same across the entire app, so creating a function is clearer,
# more readable, and ensures consistent business logic definition across app.
isTRUE_vec <- function(x) {
  !is.na(x) & as.logical(x)
}

# Function 5: classify and store flag reasons to be displayed in table under time-
# series plot. Ensures clarity, as the user can look at the flag reason rather than 
# deducing thresholds and consecutive runs themselves.
classify_flag_reasons <- function(values,
                                  run_threshold = 70,
                                  run_length = 3,
                                  single_threshold = 140) {
  n <- length(values)
  if (n == 0) {
    return(character(0))
  }
# Returns zero-length character if there is nothing to display
  
  single_hit <- !is.na(values) & (values > single_threshold)
# Flags observations at or above the single threshold, which defaults to
# 140 according to initial brief, if user doesn't input anything in UI

# This block marks each point meeting or exceeding the run threshold of 70, ensures
# NAs stay false, compresses consecutive identical Booleans into run lengths,
# compares that to the default run length of 3 or above, and marks each point
# identified in consecutive run, so each run value is flagged. This block also 
  # uses default values if user does not input new values to UI.
  in_run_zone <- !is.na(values) & (values > run_threshold)
  r <- rle(in_run_zone)
  run_hit <- rep(FALSE, n)
  idx <- 1L
  for (i in seq_along(r$lengths)) {
    len <- r$lengths[i]
    val <- r$values[i]
    if (isTRUE(val) && len >= run_length) {
      run_hit[idx:(idx + len - 1L)] <- TRUE
    }
    idx <- idx + len
  }
  
  vapply(seq_len(n), function(i) {
    s <- isTRUE(single_hit[i])
    rn <- isTRUE(run_hit[i])
    if (s && rn) {
      "Single Limit + Consecutive Run"
    } else if (s) {
      "Single Limit"
    } else if (rn) {
      "Consecutive Run"
    } else {
      "Flagged"
    }
  }, character(1))
}

# Function 6: null/empty fallback operator used when building export file names before a
# selection is populated.
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}