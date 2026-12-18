# Compare libxdiffR::unidiff() with the patches libgit2 produces through gert.
# usage: Rscript gert-corpus.R <git repo> [number of commits]
library(libxdiffR)
args <- commandArgs(TRUE)
repo <- args[1]
n <- if (length(args) > 1) as.integer(args[2]) else 100L

git <- function(...) system2("git", c("-C", repo, ...), stdout = TRUE, stderr = FALSE)
commits <- git("rev-list", "--no-merges", paste0("--max-count=", n), "HEAD")

# hunk headers may carry a function name that is derived differently, compare the rest
strip_func <- function(x) sub("^(@@ [^@]+ @@).*$", "\\1", x)
hunks <- function(x) {
  lines <- strsplit(x, "\n", fixed = TRUE)[[1]]
  start <- which(startsWith(lines, "@@"))[1]
  if (is.na(start)) return(character())
  lines <- lines[start:length(lines)]
  is_head <- startsWith(lines, "@@")
  lines[is_head] <- strip_func(lines[is_head])
  lines
}
blob <- function(rev, path) {
  f <- tempfile()
  system2("git", c("-C", repo, "cat-file", "blob", shQuote(paste0(rev, ":", path))), stdout = f, stderr = FALSE)
  f
}

res <- data.frame(commit = character(), file = character(), ok = logical(), apply_ok = logical(), stringsAsFactors = FALSE)
for (cm in commits) {
  d <- gert::git_diff(cm, repo = repo)
  d <- d[d$status == "M" & !grepl("^Binary files", sub("^.*\n(Binary)", "\\1", d$patch)) & !grepl("\nBinary files ", d$patch, fixed = TRUE), ]
  for (i in seq_len(nrow(d))) {
    old <- blob(paste0(cm, "^"), d$old[i])
    new <- blob(cm, d$new[i])
    ours <- tryCatch(unidiff(old, new, create_head = FALSE, algorithm = "minimal"), error = function(e) paste("ERROR", conditionMessage(e)))
    want <- hunks(d$patch[i])
    got <- if (nzchar(ours)) strsplit(ours, "\n", fixed = TRUE)[[1]] else character()
    got[startsWith(got, "@@")] <- strip_func(got[startsWith(got, "@@")])
    ok <- identical(got, want)

    # independent of libgit2: does the patch tool reproduce the new file from ours?
    work <- tempfile()
    dir.create(work)
    file.copy(old, file.path(work, "f"))
    writeLines(c("--- f", "+++ f", got), file.path(work, "p"), useBytes = TRUE)
    apply_ok <- if (length(got)) {
      st <- system2("patch", c("-s", "-d", work, "-i", "p", "f"), stdout = FALSE, stderr = FALSE)
      st == 0 && identical(unname(tools::md5sum(file.path(work, "f"))), unname(tools::md5sum(new)))
    } else {
      identical(unname(tools::md5sum(old)), unname(tools::md5sum(new)))
    }
    res[nrow(res) + 1, ] <- list(substr(cm, 1, 7), d$new[i], ok, apply_ok)
    if (!ok && sum(!res$ok) <= 5) {
      cat("\nMISMATCH", substr(cm, 1, 7), d$new[i], "\n")
      k <- which(got != c(want, rep(NA, max(0, length(got) - length(want))))[seq_along(got)])[1]
      cat("  first differing line", k, "\n  ours:", got[k], "\n  libgit2:", want[k], "\n")
    }
  }
}
cat(sprintf("\n%d files in %d commits: %d identical to libgit2, %d patch applies and reproduces the new file\n",
            nrow(res), length(unique(res$commit)), sum(res$ok), sum(res$apply_ok)))
invisible(res)
