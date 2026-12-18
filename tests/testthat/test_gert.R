test_that("unidiff agrees with libgit2 through gert", {
  skip_if_not_installed("gert")

  hunks <- function(x) {
    lines <- strsplit(x, "\n", fixed = TRUE)[[1]]
    start <- which(startsWith(lines, "@@"))[1]
    if (is.na(start)) return(character())
    lines <- lines[start:length(lines)]
    is_head <- startsWith(lines, "@@")
    lines[is_head] <- sub("^(@@ [^@]+ @@).*$", "\\1", lines[is_head])
    lines
  }

  cases <- list(
    c("a\nb\nc\n", "a\nB\nc\n"),
    c("a\nb\nc\n", "a\nb\nc"),
    c("a\nb\nc", "a\nb\nc\n"),
    c("a\nb\nc", "a\nb\nd"),
    c("a\n", "a\n\n\nb\n"),
    c("one\ntwo\n", "one\ntwo\nthree\nfour\n"),
    c("Gr\u00fc\u00dfe\nb\n", "Gr\u00fc\u00dfe\nB\n"),
    c(paste0("l", 1:60, "\n", collapse = ""), sub("l30\n", "x\n", paste0("l", 1:60, "\n", collapse = ""), fixed = TRUE)),
    c(paste0("l", 1:60, "\n", collapse = ""), paste0("l", c(1:10, 50:60, 11:49), "\n", collapse = "")),
    c("{\n  a\n}\n\n{\n  b\n}\n", "{\n  a\n}\n\n{\n  x\n}\n\n{\n  b\n}\n"),
    c("a\n\n\n\nb\n", "a\n\nb\n"),
    c("x y  z\n", "x y z\n"),
    c("a\n", "b\n")
  )

  repo <- tempfile("gertrepo")
  dir.create(repo)
  on.exit(unlink(repo, recursive = TRUE), add = TRUE)
  suppressMessages(gert::git_init(repo))
  who <- gert::git_signature("test", "test@example.invalid")

  for (i in seq_along(cases)) {
    case <- cases[[i]]
    name <- sprintf("file%02d.txt", i)
    path <- file.path(repo, name)
    writeBin(charToRaw(enc2utf8(case[1])), path)
    suppressMessages(gert::git_add(name, repo = repo))
    suppressMessages(gert::git_commit("old", author = who, committer = who, repo = repo))
    writeBin(charToRaw(enc2utf8(case[2])), path)
    suppressMessages(gert::git_add(name, repo = repo))
    id <- suppressMessages(gert::git_commit("new", author = who, committer = who, repo = repo))

    ref <- gert::git_diff(id, repo = repo)
    expect_equal(nrow(ref), 1L)
    got <- unidiff(case[1], case[2], create_head = FALSE, algorithm = "minimal")
    expect_equal(hunks(got), hunks(ref$patch))
  }
})
