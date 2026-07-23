periods.merger <- function(
    df,
    field.id,
    col.values,
    col.period.focus,
    periods           = c("harvest", "preparation"),
    col.value.annual,
    transition.val    = 0,
    digits.Cfac       = 2
) {

  # If df is a list, merge elements by rows
  if (is.list(df) && !is.data.frame(df)) {
    df <- do.call(rbind, df)
    rownames(df) <- NULL
  }

  # Convert to data frame
  df <- as.data.frame(df)

  # Group by Field.ID and process each field
  merged.results <- lapply(unique(df[[field.id]]), function(fid) {

    # Subset data for this field
    field.data <- df[df[[field.id]] == fid, ]

    # Separate end and start periods
    end.row <- field.data[field.data[[col.period.focus]] == periods[[1]], ]
    start.row <- field.data[field.data[[col.period.focus]] == periods[[2]], ]

    # Check if both rows exist
    if (nrow(end.row) == 0 | nrow(start.row) == 0) {
      return(field.data)  # Return as-is if incomplete
    }

    # Convert C factor col.values to numeric for comparison
    values.end <- as.numeric(end.row[1, col.values])
    values.start <- as.numeric(start.row[1, col.values])

    # Find first index where start_values becomes non-zero
    transition.index <- which(values.start != transition.val)[1]

    # Create merged row
    if (is.na(transition.index)) {
      # If start period has no non-zero values, use all end period values
      values.merged <- values.end
    } else {
      # Use end values until transition, then start values
      values.merged <- values.end
      values.merged[transition.index:length(values.merged)] <- values.start[transition.index:length(values.start)]
    }

    # Create result row (using end_row as base)
    result.row <- end.row
    result.row[1, col.values] <- values.merged
    result.row[[col.period.focus]] <- "merged"  # Optional: mark as merged

    # Calculate new annual
    result.row[[col.value.annual]] <- sum(result.row[col.values])

    return(result.row)
  })

  # Combine all fields
  final.result <- do.call(rbind, merged.results)
  rownames(final.result) <- NULL

  return(final.result)
}
