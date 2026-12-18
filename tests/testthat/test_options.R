test_that("all algorithms produce applicable diffs", {
  set.seed(42)
  pool <- c("a", "b", "c", "d", "", "if (x) {", "}", "  y <- 1")
  for (i in 1:40) {
    old_l <- sample(pool, sample(0:30, 1), replace = TRUE)
    new_l <- old_l
    if (length(new_l) > 2) new_l <- new_l[-sample(length(new_l), sample(0:2, 1))]
    new_l <- append(new_l, sample(pool, sample(0:3, 1), replace = TRUE), after = sample(0:length(new_l), 1))
    if (length(old_l) && !nzchar(old_l[length(old_l)])) old_l[length(old_l)] <- "z"
    if (length(new_l) && !nzchar(new_l[length(new_l)])) new_l[length(new_l)] <- "z"
    old <- paste(old_l, collapse = "\n")
    new <- paste(new_l, collapse = "\n")
    for (alg in c("minimal", "myers", "patience", "histogram")) {
      for (ctx in c(0L, 1L, 3L, 100L)) {
        got <- unidiff(old, new, create_head = FALSE, algorithm = alg, context_length = ctx)
        expect_equal(apply_unidiff(old, got), new)
      }
    }
    expect_equal(
      unidiff(old, new, algorithm = "myers"),
      unidiff(old, new, algorithm = "minimal")
    )
  }
})

test_that("invalid arguments give clear errors", {
  expect_error(unidiff("a", "b", algorithm = "foo"), "algorithm must be one of")
  expect_error(unidiff("a", "b", algorithm = c("minimal", "patience")), "algorithm must be one of")
  expect_error(unidiff("a", "b", ignore_whitespace = "foo"), "ignore_whitespace must be")
  expect_error(merge3("a", "b", "c", level = "foo"), "level must be one of")
  expect_error(merge3("a", "b", "c", favor = "foo"), "favor must be")
  expect_error(merge3("a", "b", "c", style = "foo"), "style must be")
  expect_error(merge3(1, "b", "c"), "must be characters")
  expect_error(merge3("a", 1, "c"), "must be characters")
})

test_that("algorithms differ where expected", {
  old <- "{\n  a\n}\n\n{\n  b\n}\n"
  new <- "{\n  a\n}\n\n{\n  x\n}\n\n{\n  b\n}\n"
  for (alg in c("minimal", "patience", "histogram")) {
    got <- unidiff(old, new, create_head = FALSE, algorithm = alg)
    expect_equal(apply_unidiff(sub("\n$", "", old), got), sub("\n$", "", new))
  }
})

test_that("indent heuristic slides hunks", {
  old <- "a\n  b\n\nc\n  b\n\nd"
  new <- "a\n  b\n\nc\n  b\n\nc\n  b\n\nd"
  plain <- unidiff(old, new, create_head = FALSE)
  heur <- unidiff(old, new, create_head = FALSE, indent_heuristic = TRUE)
  expect_equal(apply_unidiff(old, plain), new)
  expect_equal(apply_unidiff(old, heur), new)
})

test_that("every ignore_whitespace option is accepted", {
  old <- "a  b\nc \n\nd\r\ne\n"
  new <- "a b\nc\nd\ne\n"
  for (opt in c("all", "change", "at_eol", "cr_at_eol", "blank_lines", "ALL")) {
    expect_type(unidiff(old, new, ignore_whitespace = opt), "character")
  }
  expect_equal(unidiff(old, new, ignore_whitespace = c("all", "blank_lines")), "")
  expect_equal(unidiff("a\n\nb\n", "a\nb\n", ignore_whitespace = "blank_lines"), "")
  expect_equal(unidiff("a  b\n", "a b\n", ignore_whitespace = "change"), "")
  expect_equal(unidiff("a \n", "a\n", ignore_whitespace = "at_eol"), "")
})

test_that("context length and function context", {
  old <- paste0("l", 1:40, collapse = "\n")
  new <- sub("l20", "X", old, fixed = TRUE)
  zero <- unidiff(old, new, create_head = FALSE, context_length = 0)
  expect_true(startsWith(zero, "@@ -20 +20 @@"))
  expect_false(grepl("\n l", zero, fixed = TRUE))
  one <- unidiff(old, new, create_head = FALSE, context_length = 1)
  expect_true(startsWith(one, "@@ -19,3 +19,3 @@"))
  big <- unidiff(old, new, create_head = FALSE, context_length = 1000)
  expect_true(startsWith(big, "@@ -1,40 +1,40 @@"))

  src_old <- "f <- function() {\n  a\n  b\n  c\n  d\n  e\n  g\n  h\n  i\n  j\n  k\n  l\n}\n"
  src_new <- sub("  g\n", "  G\n", src_old, fixed = TRUE)
  small <- unidiff(src_old, src_new, create_head = FALSE, context_length = 1)
  func <- unidiff(src_old, src_new, create_head = FALSE, context_length = 1, with_context = TRUE)
  expect_gt(nchar(func), nchar(small))
})

test_that("merge3 level, favor and style", {
  b <- "a\nb\nc\n"
  m1 <- "a\nX\nc\n"
  m2 <- "a\nY\nc\n"
  expect_equal(merge3(b, m1, m2), "a\n<<<<<<< Head\nX\n=======\nY\n>>>>>>> Incoming\nc")
  expect_equal(merge3(b, m1, m2, favor = "ours"), "a\nX\nc")
  expect_equal(merge3(b, m1, m2, favor = "theirs"), "a\nY\nc")
  expect_equal(merge3(b, m1, m2, favor = "union"), "a\nX\nY\nc")
  expect_equal(
    merge3(b, m1, m2, style = "diff3"),
    "a\n<<<<<<< Head\nX\n||||||| Base\nb\n=======\nY\n>>>>>>> Incoming\nc"
  )

  b2 <- "1\n2\n3\n4\n5\n6\n"
  n1 <- "1\nA\nC\n4\nD\n6\n"
  n2 <- "1\nA\nB\n4\nD\n6\n"
  expect_equal(
    merge3(b2, n1, n2, level = "minimal"),
    "1\n<<<<<<< Head\nA\nC\n=======\nA\nB\n>>>>>>> Incoming\n4\n<<<<<<< Head\nD\n=======\nD\n>>>>>>> Incoming\n6"
  )
  expect_equal(
    merge3(b2, n1, n2, level = "eager"),
    "1\n<<<<<<< Head\nA\nC\n=======\nA\nB\n>>>>>>> Incoming\n4\nD\n6"
  )
  for (lvl in c("zealous", "zealous_alnum")) {
    expect_equal(
      merge3(b2, n1, n2, level = lvl),
      "1\nA\n<<<<<<< Head\nC\n=======\nB\n>>>>>>> Incoming\n4\nD\n6"
    )
  }
  expect_equal(
    merge3("s\n1\n2\n3\ne\n", "s\nX\n2\nQ\ne\n", "s\nY\n2\nQ\ne\n", style = "zdiff3"),
    "s\n<<<<<<< Head\nX\n||||||| Base\n1\n=======\nY\n>>>>>>> Incoming\n2\nQ\n<<<<<<< Head\n||||||| Base\n3\n=======\n>>>>>>> Incoming\ne"
  )
  expect_equal(
    merge3("s\n1\n2\n3\ne\n", "s\nX\n2\nQ\ne\n", "s\nY\n2\nQ\ne\n", style = "diff3"),
    "s\n<<<<<<< Head\nX\n||||||| Base\n1\n=======\nY\n>>>>>>> Incoming\n2\n<<<<<<< Head\nQ\n||||||| Base\n3\n=======\nQ\n>>>>>>> Incoming\ne"
  )
})

test_that("merge3 without conflicts and with names", {
  expect_equal(merge3(c(B = "a\n"), c(M1 = "a\nb\n"), c(M2 = "c\na\n")), "c\na\nb")
  expect_equal(merge3("a\nb\n", "a\nb\n", "a\nb\n"), "a\nb")
})

test_that("unidiff handles NA, empty and identical input", {
  expect_equal(unidiff("a", "a"), "")
  expect_equal(unidiff("", ""), "")
  expect_equal(unidiff("", "a\nb\n", create_head = FALSE), "@@ -0,0 +1,2 @@\n+a\n+b")
  expect_equal(unidiff("a\nb\n", "", create_head = FALSE), "@@ -1,2 +0,0 @@\n-a\n-b")
  expect_match(unidiff(NA_character_, "a\n"), "--- /dev/null", fixed = TRUE)
  expect_match(unidiff("a\n", NA_character_), "+++ /dev/null", fixed = TRUE)
})

test_that("binary versus missing file is reported", {
  f <- tempfile()
  writeBin(as.raw(c(1, 0, 2)), f)
  on.exit(unlink(f))
  expect_equal(unidiff(NA_character_, c(b = f)), "Binary files /dev/null and b differ")
  expect_equal(unidiff(c(a = f), NA_character_), "Binary files a and /dev/null differ")
})

test_that("binary files in directories are listed", {
  d1 <- tempfile()
  d2 <- tempfile()
  dir.create(d1)
  dir.create(d2)
  on.exit(unlink(c(d1, d2), recursive = TRUE))
  writeBin(as.raw(c(1, 0, 2)), file.path(d1, "x.bin"))
  writeBin(as.raw(c(1, 0, 3)), file.path(d2, "x.bin"))
  writeLines("a", file.path(d1, "t.txt"))
  writeLines("b", file.path(d2, "t.txt"))
  got <- unidiff_dir(d1, d2)
  expect_match(got, "diff --git ", fixed = TRUE)
  expect_match(got, "Binary files ", fixed = TRUE)
  expect_match(got, "+b", fixed = TRUE)

  got <- unidiff_dir(d1, d2, create_head = FALSE)
  expect_false(grepl("diff --git", got, fixed = TRUE))
})

test_that("internal helpers fail cleanly", {
  f1 <- tempfile()
  f2 <- tempfile()
  writeLines("a", f1)
  writeLines("b", f2)
  out <- tempfile()
  on.exit(unlink(c(f1, f2, out)))

  expect_error(
    libxdiffR:::diff_file("a", "b", out, FALSE, 3L, integer(5), 0L, FALSE, c("x", "y")),
    "single string"
  )
  expect_error(
    libxdiffR:::diff_file("a", "b", out, FALSE, 3L, integer(5), 0L, FALSE, "["),
    if (has_regex) "Failed to compile" else "not supported"
  )
  nodir <- file.path(tempfile(), "x")
  expect_error(
    libxdiffR:::diff_file("a", "b", nodir, FALSE, 3L, integer(5), 0L, FALSE, ""),
    "Could not open"
  )
  expect_error(
    libxdiffR:::merge_file("a", "b", "c", nodir, 0L, 0L, 0L),
    "Could not open"
  )
})
