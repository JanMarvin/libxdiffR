read_input <- function(x, strip_newline = FALSE) {
  nms <- names(x)
  if (is.na(x)) return(x)

  is_url <- isTRUE(tryCatch(
    (startsWith(x, "http://") || startsWith(x, "https://")) && !grepl("[[:space:]]", x, useBytes = TRUE),
    error = function(e) FALSE
  ))

  # R 4.1 on Windows errors if the string cannot be converted to a file name
  is_file <- !is_url && isTRUE(tryCatch(suppressWarnings(file.exists(x)), error = function(e) FALSE))

  if (is_url || is_file) {
    path <- x
    if (is_url) {
      path <- tempfile()
      on.exit(unlink(path))
      download.file(url = x, destfile = path, cacheOK = FALSE, mode = "wb", quiet = TRUE)
    }
    bytes <- readBin(path, what = "raw", n = file.size(path))
    if (any(bytes == as.raw(0L))) {
      return(bytes)
    }
    txt <- gsub("\r\n", "\n", rawToChar(bytes), fixed = TRUE, useBytes = TRUE)
    if (strip_newline && endsWith(txt, "\n")) {
      txt <- rawToChar(head(charToRaw(txt), -1L))
    }
    native_utf8 <- TRUE
  } else {
    txt <- x
    native_utf8 <- l10n_info()[["UTF-8"]]
  }

  enc <- Encoding(txt)
  if (enc == "latin1" || (enc == "unknown" && !native_utf8)) {
    txt <- enc2utf8(txt)
  } else if (validUTF8(txt)) {
    Encoding(txt) <- "UTF-8"
  } else {
    cp1252 <- iconv(txt, from = "CP1252", to = "UTF-8")
    txt <- if (is.na(cp1252)) iconv(txt, from = "latin1", to = "UTF-8") else cp1252
  }

  names(txt) <- nms
  txt
}

#' @useDynLib libxdiffR R_diff_file
diff_file <- function(ofile, nfile, difffile, funccontext, cntxtlen, ignore_whitespace, algorithm, indent, ignore) {
  stopifnot(is.character(ofile))
  stopifnot(is.character(nfile))
  stopifnot(is.character(difffile))
  stopifnot(is.logical(funccontext))
  stopifnot(is.integer(cntxtlen))
  stopifnot(is.integer(ignore_whitespace))
  stopifnot(is.integer(algorithm))
  stopifnot(is.logical(indent))
  stopifnot(is.character(ignore))
  .Call(R_diff_file, ofile, nfile, difffile, funccontext, cntxtlen, ignore_whitespace, algorithm, indent, ignore)
}

#' Compare Files Using Unified Diffs
#'
#' `unidiff()` is a function designed to generate unified diffs between two files or text inputs. Unified diffs are widely used in version control systems to highlight differences between two versions of a file in a compact and readable format.
#'
#' The `unidiff()` function compares two inputs—whether they are files, URLs, or raw text—and generates a unified diff that highlights the differences between them. It supports advanced features like customizable context, whitespace handling, and different diff algorithms to suit various needs. The function can also handle inputs from URLs, making it flexible for remote file comparisons.
#' The output is a unified diff string, which can be directly used in version control systems or for manual inspection of changes.
#' For identical files, no diff is returned, and an empty character string is provided.
#' Files containing NUL bytes are treated as binary and only reported as differing.
#' If regex support is not available on the current platform and a non-empty pattern is provided, an error will be raised.
#' @param old The original file or text input. This can be a file path, a URL, or a string of text.
#' @param new The modified file or text input to compare against the original. This can also be a file path, a URL, or a string of text.
#' @param create_head A logical flag (default `TRUE`) indicating whether to include a header in the diff output. The header contains the filenames or identifiers of the files being compared.
#' @param with_context A logical flag (default `FALSE`) specifying whether to include the full context in the diff output. Including context helps to provide a more complete view of the changes.
#' @param context_length An integer value (default `3`) that determines the number of lines of context to include around each change. This is only relevant if with_context is `TRUE`.
#' @param ignore_whitespace A character vector indicating how whitespace differences should be treated. Options include `"all"`, `"change"`, `"at_eol"`, `"cr_at_eol"`, and `"blank_lines"`, allowing for fine-grained control over which whitespace differences to ignore.
#' @param algorithm  A string specifying the diff algorithm to use. Options are `"minimal"`, `"myers"`, `"patience"`, and `"histogram"`, with `"minimal"` being the default. `"myers"` is an alias for `"minimal"`. Each algorithm has different characteristics suited to various types of text comparisons.
#' @param indent_heuristic A logical flag (default `FALSE`) that, when enabled, applies an additional heuristic to better handle indented lines, improving the accuracy of the diff in some cases.
#' @param ignore A single string specifying the regex pattern to use for ignoring lines in the diff process. If this is a non-empty string, it should be a valid regex pattern. Lines in the texts that match this pattern will be ignored in the diff.
#'
#' @importFrom utils download.file
#' @examples
#' cat(unidiff(old = "foo bar", new = "foo baz"))
#' @return A character string containing the unified diff.
#' @export
unidiff <- function(old, new, create_head = TRUE, with_context = FALSE, context_length = 3, ignore_whitespace = NULL, algorithm = "minimal", indent_heuristic = FALSE, ignore = NULL) {

  if (!is.character(old) || !is.character(new)) {
    stop("old and new must be characters")
  }

  old <- force(old)
  new <- force(new)

  old_name <- ifelse(is.null(names(old)), "old", names(old))
  new_name <- ifelse(is.null(names(new)), "new", names(new))

  old_in <- old
  new_in <- new
  old <- read_input(old)
  new <- read_input(new)

  if (is.null(names(old_in)) && !is.na(old_in) && isTRUE(tryCatch(suppressWarnings(file.exists(old_in)), error = function(e) FALSE))) {
    old_name <- old_in
  }

  if (is.null(names(new_in)) && !is.na(new_in) && isTRUE(tryCatch(suppressWarnings(file.exists(new_in)), error = function(e) FALSE))) {
    new_name <- new_in
  }

  if (is.raw(old) || is.raw(new)) {
    if (identical(old, new)) return("")
    if (is.na(old_in)) old_name <- "/dev/null"
    if (is.na(new_in)) new_name <- "/dev/null"
    return(sprintf("Binary files %s and %s differ", old_name, new_name))
  }

  if (is.na(old)) {
    old_name <- "/dev/null"
    old <- ""
  }

  if (is.na(new)) {
    new_name <- "/dev/null"
    new <- ""
  }

  head <- sprintf(
    "===================================================================\n--- %s\n+++ %s\n",
    old_name,
    new_name
  )

  iws <- vector("integer", length = 5)

  ignore_whitespace <- tolower(ignore_whitespace)
  if (!all(ignore_whitespace %in% c("all", "change", "at_eol", "cr_at_eol", "blank_lines"))) {
    stop("ignore_whitespace must be one or more of 'all', 'change', 'at_eol', 'cr_at_eol' and 'blank_lines'")
  }
  if ("all" %in% ignore_whitespace)         iws[1] <- 1L
  if ("change" %in% ignore_whitespace)      iws[2] <- 1L
  if ("at_eol" %in% ignore_whitespace)      iws[3] <- 1L
  if ("cr_at_eol" %in% ignore_whitespace)   iws[4] <- 1L
  if ("blank_lines" %in% ignore_whitespace) iws[5] <- 1L

  algorithm <- tolower(algorithm)
  if (length(algorithm) != 1L || !algorithm %in% c("minimal", "myers", "patience", "histogram")) {
    stop("algorithm must be one of 'minimal', 'myers', 'patience' and 'histogram'")
  }

  algorithm <- switch(
    algorithm,
    "minimal"   = 0L, # the default
    "myers"     = 0L, # same as minimal
    "patience"  = 1L,
    "histogram" = 2L
  )

  if (is.null(ignore)) {
    ignore <- ""
  }
  ignore <- enc2utf8(ignore)

  tmp <- tempfile()
  if (diff_file(old, new, tmp, with_context, as.integer(context_length), iws, algorithm, indent_heuristic, ignore))
    stop("unable to create diff")

  bytes <- readBin(tmp, what = "raw", n = file.size(tmp))
  if (length(bytes) && bytes[length(bytes)] == as.raw(10L)) bytes <- bytes[-length(bytes)]
  body <- rawToChar(bytes)
  Encoding(body) <- "UTF-8"

  if (create_head && nchar(body)) {
    body <- paste0(head, body)
  }

  body
}
