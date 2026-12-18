has_regex <- !(.Platform$OS.type == "windows" && getRversion() < "4.2.0")

apply_unidiff <- function(old, patch) {
  old_lines <- if (nzchar(old)) strsplit(old, "\n", fixed = TRUE)[[1]] else character()
  p <- if (nzchar(patch)) strsplit(patch, "\n", fixed = TRUE)[[1]] else character()
  p <- p[!startsWith(p, "\\")]
  heads <- which(startsWith(p, "@@"))
  out <- list()
  pos <- 1L
  for (k in seq_along(heads)) {
    last <- if (k < length(heads)) heads[k + 1L] - 1L else length(p)
    start <- as.integer(sub("^@@ -([0-9]+).*$", "\\1", p[heads[k]]))
    len <- sub("^@@ -[0-9]+(,([0-9]+))? .*$", "\\2", p[heads[k]])
    if (!nzchar(len)) len <- "1"
    if (as.integer(len) == 0L) start <- start + 1L
    if (start > pos) {
      out[[length(out) + 1L]] <- old_lines[pos:(start - 1L)]
      pos <- start
    }
    body <- p[seq_len(last - heads[k]) + heads[k]]
    tags <- substr(body, 1L, 1L)
    out[[length(out) + 1L]] <- substr(body, 2L, nchar(body))[tags != "-"]
    pos <- pos + sum(tags != "+")
  }
  if (pos <= length(old_lines)) out[[length(out) + 1L]] <- old_lines[pos:length(old_lines)]
  paste(unlist(out), collapse = "\n")
}
