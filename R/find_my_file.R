find.my.file <- function(
    path,
    patterns,
    extension = NULL,
    verbose   = TRUE
) {

  # ----- Input validation -----

  if (missing(path) || missing(patterns)) {
    stop("`path` and `patterns` must both be supplied.")
  }
  # if (!dir.exists(path) && !file.exists(path)) {
  #   stop("The provided `path` does not exist: ", path)
  # }
  if (!is.character(patterns) || length(patterns) == 0) {
    stop("`patterns` must be a non-empty character vector.")
  }


  # ----- Step 1: List content of the given path -----

  content       <- list.files(path, full.names = TRUE)
  content.names <- basename(content)

  is.dir <- dir.exists(content)


  # ----- Step 2: If sub-folders are present, narrow down using the first pattern -----

  if (any(is.dir)) {

    folder.pattern <- patterns[1]

    if (verbose) {
      message("Sub-folders detected: looking for folder matching '", folder.pattern, "'.")
    }

    matching.folder <- content[is.dir & grepl(folder.pattern, content.names, fixed = TRUE)]

    if (length(matching.folder) == 0) {
      message("No folder found matching '", folder.pattern, "' in: ", path)
    }
    if (length(matching.folder) > 1) {
      stop("Multiple folders match '", folder.pattern, "': ",
           paste(matching.folder, collapse = "; "))
    }

    # Update path: now point to the matching sub-folder
    path <- matching.folder

    # Re-list content: should now be files
    content       <- list.files(path, full.names = TRUE)
    content.names <- basename(content)
  }


  # ----- Step 3: Build the regex pattern from all patterns (+ optional extension) -----

  file.pattern <- paste(patterns, collapse = ".*")

  if (!is.null(extension)) {
    file.pattern <- paste0(
      file.pattern, ".*",
      gsub("\\.", "\\\\.", extension), "$"
    )
  }

  if (verbose) {
    message("Looking for file matching pattern: '", file.pattern, "'.")
  }


  # ----- Step 4: Search for the matching file -----

  matching.file <- content[grepl(file.pattern, content.names)]

  if (length(matching.file) == 0) {
    message("No file found matching pattern: '", file.pattern, "' in: ", path)
    matching.file <- NULL
  }
  if (length(matching.file) > 1) {
    stop("Multiple files match the given pattern: ",
         paste(matching.file, collapse = "; "))
  }

  if (verbose && !is.null(matching.file)) {
    message("File found: ", matching.file)
  }

  return(matching.file)
}
