has_regex <- !(.Platform$OS.type == "windows" && getRversion() < "4.2.0")

apply_unidiff <- function(old, patch) {
  old_lines <- if (nzchar(old)) strsplit(old, "\n", fixed = TRUE)[[1]] else character()
  p <- if (nzchar(patch)) strsplit(patch, "\n", fixed = TRUE)[[1]] else character()
  first <- which(startsWith(p, "@@"))[1L]
  if (!is.na(first)) p <- p[first:length(p)]
  p <- p[!startsWith(p, "\\")]
  out <- character()
  pos <- 1L
  i <- 1L
  while (i <= length(p)) {
    if (startsWith(p[i], "@@")) {
      start <- as.integer(sub("^@@ -([0-9]+).*$", "\\1", p[i]))
      len <- sub("^@@ -[0-9]+(,([0-9]+))? .*$", "\\2", p[i])
      if (!nzchar(len)) len <- "1"
      if (as.integer(len) == 0L) start <- start + 1L
      if (start > pos) {
        out <- c(out, old_lines[pos:(start - 1L)])
        pos <- start
      }
      i <- i + 1L
      while (i <= length(p) && !startsWith(p[i], "@@")) {
        tag <- substr(p[i], 1L, 1L)
        txt <- substr(p[i], 2L, nchar(p[i]))
        if (tag == " ") {
          out <- c(out, txt)
          pos <- pos + 1L
        } else if (tag == "-") {
          pos <- pos + 1L
        } else if (tag == "+") {
          out <- c(out, txt)
        }
        i <- i + 1L
      }
    } else {
      i <- i + 1L
    }
  }
  if (pos <= length(old_lines)) out <- c(out, old_lines[pos:length(old_lines)])
  paste(out, collapse = "\n")
}
