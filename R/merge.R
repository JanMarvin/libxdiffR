#' @useDynLib libxdiffR R_merge_file
merge_file <- function(base, merge1, merge2, difffile, level, favor, style) {
  stopifnot(is.character(base))
  stopifnot(is.character(merge1))
  stopifnot(is.character(merge2))
  stopifnot(is.character(difffile))
  stopifnot(is.integer(level))
  stopifnot(is.integer(favor))
  stopifnot(is.integer(style))
  .Call(R_merge_file, base, merge1, merge2, difffile, level, favor, style)
}

#' Compare Files Using Three-Way Merges
#'
#' `merge3()` is a function designed to perform three-way merges between files or text inputs. Three-way merging is commonly used in version control systems to reconcile changes made by multiple contributors, allowing for the integration of modifications from different branches or versions with a shared common ancestor.
#'
#' The `merge3()` function takes three inputs—an ancestor version and two modified versions—and attempts to reconcile the differences between them, producing a single merged output. This process is crucial in collaborative development environments where multiple team members work on the same files.
#' The function supports different levels of merging aggressiveness, allowing users to tailor the merge process according to their needs. Additionally, users can specify which version's changes should be favored in case of conflicts, and choose between standard and zealous diff3-style outputs.
#' The function also supports inputs from URLs, making it versatile for remote file merging scenarios.
#'
#' @param base The common ancestor file or text input. This is the original version from which the two modified versions (`merge1` and `merge2`) were derived.
#' @param merge1,merge2 The first and second modified files or text input to be merged.
#' @param level A string specifying the merging aggressiveness level. Options include:
#'   - `"minimal"`: Only essential changes are merged, minimizing potential conflicts.
#'   - `"eager"`: Merges more eagerly, potentially leading to more conflicts but also more comprehensive merges.
#'   - `"zealous"`: Aggressively merges changes, resolving conflicts where possible.
#'   - `"zealous_alnum"`: Similar to "zealous", but with additional handling for alphanumeric characters.
#' @param favor favor: A string specifying which changes to favor in case of conflicts. Options are:
#'   - `"ours"`: Favor the changes from merge1.
#'   - `"theirs"`: Favor the changes from merge2.
#'   - `"union"`: Combine the changes from both merge1 and merge2 when possible.
#' @param style A string specifying the merge style. Options include:
#'   - `"diff3"`: Standard diff3-style merge output.
#'   - `"zdiff3"`: A zealous variant of the diff3-style merge, offering more comprehensive conflict resolution.
#' @importFrom utils download.file
#' @examples
#' base <- "function(x) print(x) \n"
#' merge1 <- "function(x) print(x) \n message(x)\n"
#' merge2 <- "function(x) print(x) \n cat(x)\n"
#'
#' cat(merge3(base, merge1, merge2))
#' @return A character string containing the three way merge.
#' @export
merge3 <- function(base, merge1, merge2, level = "minimal", favor = NULL, style = NULL) {

  if (!is.character(base) || !is.character(merge1) || !is.character(merge2)) {
    stop("base, merge1, and merge2 must be characters")
  }

  base   <- force(base)
  merge1 <- force(merge1)
  merge2 <- force(merge2)

  base_name <- ifelse(is.null(names(base)), "base", names(base))
  if (is.null(names(base)) && isTRUE(tryCatch(suppressWarnings(file.exists(base)), error = function(e) FALSE))) {
    base_name <- base
  }
  base <- read_input(base, strip_newline = TRUE)

  merge1_name <- ifelse(is.null(names(merge1)), "merge1", names(merge1))
  if (is.null(names(merge1)) && isTRUE(tryCatch(suppressWarnings(file.exists(merge1)), error = function(e) FALSE))) {
    merge1_name <- merge1
  }
  merge1 <- read_input(merge1, strip_newline = TRUE)

  merge2_name <- ifelse(is.null(names(merge2)), "merge2", names(merge2))
  if (is.null(names(merge2)) && isTRUE(tryCatch(suppressWarnings(file.exists(merge2)), error = function(e) FALSE))) {
    merge2_name <- merge2
  }
  merge2 <- read_input(merge2, strip_newline = TRUE)

  if (is.raw(base) || is.raw(merge1) || is.raw(merge2)) {
    stop("binary files cannot be merged")
  }

  if (!is.character(level) || length(level) != 1L || !level %in% c("minimal", "eager", "zealous", "zealous_alnum")) {
    stop("level must be one of 'minimal', 'eager', 'zealous' and 'zealous_alnum'")
  }

  level <- switch(
    level,
    "minimal"        = 0L, # XDL_MERGE_MINIMAL
    "eager"          = 1L, # XDL_MERGE_EAGER
    "zealous"        = 2L, # XDL_MERGE_ZEALOUS
    "zealous_alnum"  = 3L  # XDL_MERGE_ZEALOUS_ALNUM
  )

  if (is.null(favor)) favor <- "null"

  if (!is.character(favor) || length(favor) != 1L || !favor %in% c("null", "ours", "theirs", "union")) {
    stop("favor must be NULL or one of 'ours', 'theirs' and 'union'")
  }

  favor <- switch(
    favor,
    "null"   = 0L,
    "ours"   = 1L, # XDL_MERGE_FAVOR_OURS
    "theirs" = 2L, # XDL_MERGE_FAVOR_THEIRS
    "union"  = 3L  # XDL_MERGE_FAVOR_UNION
  )

  if (is.null(style)) style <- "null"

  if (!is.character(style) || length(style) != 1L || !style %in% c("null", "diff3", "zdiff3")) {
    stop("style must be NULL or one of 'diff3' and 'zdiff3'")
  }

  style <- switch(
    style,
    "null"   = 0L,
    "diff3"  = 1L, # XDL_MERGE_DIFF3
    "zdiff3" = 2L  # XDL_MERGE_ZEALOUS_DIFF3
  )

  tmp <- tempfile()
  merge_file(base, merge1, merge2, tmp, level, favor, style)

  bytes <- readBin(tmp, what = "raw", n = file.size(tmp))
  if (length(bytes) && bytes[length(bytes)] == as.raw(10L)) bytes <- bytes[-length(bytes)]
  body <- rawToChar(bytes)
  Encoding(body) <- "UTF-8"

  body
}
