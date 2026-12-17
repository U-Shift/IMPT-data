# Compare all columns, row by row, between a remote CSV URL and a local CSV file

url_csv  <- "https://ushift.tecnico.ulisboa.pt/content/impt/freguesias_aggregated.csv"
file_csv <- "/data/IMPT/dashboard_data/freguesias_aggregated.csv"

url_csv  <- "https://ushift.tecnico.ulisboa.pt/content/impt/municipios_aggregated.csv"
file_csv <- "/data/IMPT/dashboard_data/municipios_aggregated.csv"

url_csv  <- "https://ushift.tecnico.ulisboa.pt/content/impt/grid_aggregated.csv"
file_csv <- "/data/IMPT/dashboard_data/grid_aggregated.csv"

# 1. Read both datasets -----------------------------------------------------
# Using base utils::read.csv with stringsAsFactors = FALSE so no extra packages
# are strictly required (swap in data.table::fread or readr::read_csv for very
# large files if desired).
read_clean_csv <- function(path) {
  df <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  # Normalize CRLF line endings inside character columns if present
  char_cols <- vapply(df, is.character, logical(1))
  df[char_cols] <- lapply(df[char_cols], function(col) gsub("\r\n", "\n", col, fixed = TRUE))
  df
}

df_remote <- read_clean_csv(url_csv)
df_local  <- read_clean_csv(file_csv)

cat(sprintf("Remote dimensions: %d rows x %d cols\n", nrow(df_remote), ncol(df_remote)))
cat(sprintf("Local dimensions:  %d rows x %d cols\n\n", nrow(df_local), ncol(df_local)))

# 2. Check column alignment ------------------------------------------------
cols_remote <- names(df_remote)
cols_local  <- names(df_local)

only_in_remote <- setdiff(cols_remote, cols_local)
only_in_local  <- setdiff(cols_local, cols_remote)
common_cols    <- intersect(cols_remote, cols_local)

if (length(only_in_remote) > 0) {
  cat("Columns only in remote:\n")
  print(only_in_remote)
}
if (length(only_in_local) > 0) {
  cat("Columns only in local:\n")
  print(only_in_local)
}
if (!identical(cols_remote, cols_local)) {
  cat("Note: Column names or order differ; comparing", length(common_cols), "common columns in remote column order.\n\n")
}

# 3. Align row count & optional key/row ordering -----------------------------
# By default, compares row 1..min(nrow) positionally. If your dataset has a
# unique ID column (e.g., "grid_id" or "timestamp"), sort both data frames by
# that key first so row positions match even if rows were reordered.
n_rows <- min(nrow(df_remote), nrow(df_local))
if (nrow(df_remote) != nrow(df_local)) {
  cat(sprintf("Warning: Row counts differ (%d vs %d). Comparing first %d rows.\n\n",
              nrow(df_remote), nrow(df_local), n_rows))
}

r_sub <- df_remote[seq_len(n_rows), common_cols, drop = FALSE]
l_sub <- df_local[seq_len(n_rows), common_cols, drop = FALSE]

# 4. Row-by-row comparison across all common columns -----------------------
tol <- 1e-9  # Adjust tolerance for floating-point comparisons if needed

cells_equal <- function(a, b, tolerance = 1e-9) {
  both_na <- is.na(a) & is.na(b)
  either_na <- is.na(a) | is.na(b)

  if (is.numeric(a) && is.numeric(b)) {
    num_eq <- abs(a - b) <= tolerance
    num_eq[either_na] <- FALSE
    return(both_na | num_eq)
  }

  # Coerce differing non-numeric types to character for safe comparison
  if (typeof(a) != typeof(b)) {
    a <- as.character(a)
    b <- as.character(b)
    both_na <- is.na(a) & is.na(b)
    either_na <- is.na(a) | is.na(b)
  }

  exact_eq <- (a == b)
  exact_eq[either_na] <- FALSE
  both_na | exact_eq
}

summary_list <- vector("list", length(common_cols))
names(summary_list) <- common_cols

diff_records <- list()

for (col in common_cols) {
  a <- r_sub[[col]]
  b <- l_sub[[col]]

  eq <- cells_equal(a, b, tolerance = tol)
  mismatch_rows <- which(!eq)
  n_mismatch <- length(mismatch_rows)

  summary_list[[col]] <- data.frame(
    column         = col,
    remote_class   = paste(class(a), collapse = ","),
    local_class    = paste(class(b), collapse = ","),
    compared_rows  = n_rows,
    mismatches     = n_mismatch,
    match_pct      = round(100 * (n_rows - n_mismatch) / max(n_rows, 1), 4),
    stringsAsFactors = FALSE
  )

  if (n_mismatch > 0) {
    diff_records[[col]] <- data.frame(
      row_index    = mismatch_rows,
      column       = col,
      remote_value = as.character(a[mismatch_rows]),
      local_value  = as.character(b[mismatch_rows]),
      stringsAsFactors = FALSE
    )
  }
}

summary_df <- do.call(rbind, summary_list)
rownames(summary_df) <- NULL

cat("=== Column-by-Column Summary ===\n")
print(summary_df, row.names = FALSE)

# 5. Inspect & optionally save detailed row-level differences -----------
if (length(diff_records) > 0) {
  all_diffs <- do.call(rbind, diff_records)
  all_diffs <- all_diffs[order(all_diffs$row_index, all_diffs$column), ]
  rownames(all_diffs) <- NULL

  cat(sprintf("\nTotal cell mismatches across compared rows/columns: %d\n", nrow(all_diffs)))
  cat("First 25 mismatches:\n")
  print(head(all_diffs, 25), row.names = FALSE)

  # Optional: write full mismatch log to disk
  # write.csv(all_diffs, "grid_aggregated_diffs.csv", row.names = FALSE)
} else {
  cat("\nAll compared columns and rows match identically!\n")
}
