#' Copy a TIFF and all its associated files
#'
#' @param from (character) path to a TIFF to be copied
#' @param to (character) path where copy will be created
#' @param includeVrt (logical) if `TRUE` also copy an associated `.vrt` file
#' with same base name.
#' @param overwrite (logical) if `TRUE` overwrite existing file if `FALSE`
#' don't.
#' @return Nothing is returned.
#' @export

copyTif <- function(from, to, includeVrt = TRUE, overwrite = FALSE) {
  # Rename a tif file (and it's associated files)
  stopifnot(grepl(".tif$", from, ignore.case = TRUE))
  stopifnot(grepl(".tif$", to, ignore.case = TRUE))

  from <- normalizePath(from, winslash = "/")
  to <- normalizePath(to, winslash = "/", mustWork = FALSE)

  targets <- findTifFiles(from, includeVrt = includeVrt) |>
    normalizePath(winslash = "/")
  from <- normalizePath(from, winslash = "/")
  to <- normalizePath(to, winslash = "/", mustWork = FALSE)

  a <- gsub(".tif$", "", from, ignore.case = TRUE)
  b <- gsub(".tif$", "", to, ignore.case = TRUE)

  # Replace the literal `a` prefix of each target with `b`. This is done
  # with substring() rather than gsub(a, b, targets) because `a` (a file
  # path) may contain regex metacharacters, e.g. the backslashes of a UNC
  # path, which gsub would otherwise interpret as regex syntax instead of
  # literal characters.
  new <- paste0(b, substring(targets, nchar(a) + 1))
  if (rasterPrepOptions()$verbose)
    print(data.frame(from = targets, to = new))
  file.copy(from = targets, to = new, overwrite = overwrite)
}
