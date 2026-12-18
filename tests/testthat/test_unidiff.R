test_that("unidiff works", {
  old <- "This part of the document has stayed the same from version to version.  It shouldn't be shown if it doesn't change.  Otherwise, that would not be helping to compress the size of the changes.
This paragraph contains text that is outdated. It will be deleted in the near future.
It is important to spell check this dokument. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it."

  new <- "This is an important notice! It should therefore be located at the beginning of this document!
This part of the document has stayed the same from version to version.  It shouldn't be shown if it doesn't change.  Otherwise, that would not be helping to compress the size of the changes.
It is important to spell check this document. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.
This paragraph contains important new additions to this document."

  exp <- "@@ -1,3 +1,4 @@\n+This is an important notice! It should therefore be located at the beginning of this document!\n This part of the document has stayed the same from version to version.  It shouldn't be shown if it doesn't change.  Otherwise, that would not be helping to compress the size of the changes.\n-This paragraph contains text that is outdated. It will be deleted in the near future.\n-It is important to spell check this dokument. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.\n\\ No newline at end of file\n+It is important to spell check this document. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.\n+This paragraph contains important new additions to this document.\n\\ No newline at end of file"
  got <- unidiff(old, new, create_head = FALSE)
  expect_equal(got, exp)

  got <- unidiff(old, new, create_head = FALSE, algorithm = "patience")
  expect_equal(got, exp)

  got <- unidiff(old, new, create_head = FALSE, algorithm = "histogram")
  expect_equal(got, exp)

  got <- unidiff(old, new, create_head = TRUE)

  exp <- "===================================================================\n--- old\n+++ new\n@@ -1,3 +1,4 @@\n+This is an important notice! It should therefore be located at the beginning of this document!\n This part of the document has stayed the same from version to version.  It shouldn't be shown if it doesn't change.  Otherwise, that would not be helping to compress the size of the changes.\n-This paragraph contains text that is outdated. It will be deleted in the near future.\n-It is important to spell check this dokument. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.\n\\ No newline at end of file\n+It is important to spell check this document. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.\n+This paragraph contains important new additions to this document.\n\\ No newline at end of file"
  expect_equal(got, exp)

})

test_that("unidiff works", {
  set.seed(123)
  old <- "This part of the document has stayed the same from version to version.  It shouldn't be shown if it doesn't change.  Otherwise, that would not be helping to compress the size of the changes.
This paragraph contains text that is outdated. It will be deleted in the near future.
It is important to spell check this dokument. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it."

  new <- "This is an important notice! It should therefore be located at the beginning of this document!
This part of the document has stayed the same from version to version.  It shouldn't be shown if it doesn't change.  Otherwise, that would not be helping to compress the size of the changes.
It is important to spell check this document. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.
This paragraph contains important new additions to this document."

  temp1 <- "test_file1.txt"
  temp2 <- "test_file2.txt"

  writeLines(old, temp1)
  writeLines(new, temp2)

  got <- unidiff(temp1, temp2, create_head = FALSE)

  exp <- "@@ -1,3 +1,4 @@\n+This is an important notice! It should therefore be located at the beginning of this document!\n This part of the document has stayed the same from version to version.  It shouldn't be shown if it doesn't change.  Otherwise, that would not be helping to compress the size of the changes.\n-This paragraph contains text that is outdated. It will be deleted in the near future.\n-It is important to spell check this dokument. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.\n+It is important to spell check this document. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.\n+This paragraph contains important new additions to this document."
  expect_equal(got, exp)


  got <- unidiff(temp1, temp2, create_head = TRUE)

  exp <- exp <- "===================================================================\n--- test_file1.txt\n+++ test_file2.txt\n@@ -1,3 +1,4 @@\n+This is an important notice! It should therefore be located at the beginning of this document!\n This part of the document has stayed the same from version to version.  It shouldn't be shown if it doesn't change.  Otherwise, that would not be helping to compress the size of the changes.\n-This paragraph contains text that is outdated. It will be deleted in the near future.\n-It is important to spell check this dokument. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.\n+It is important to spell check this document. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.\n+This paragraph contains important new additions to this document."
  expect_equal(got, exp)

  unlink(temp1)
  unlink(temp2)
})

test_that("use names", {

  exp <- "===================================================================\n--- a\n+++ a\n@@ -1 +1 @@\n-a b\n\\ No newline at end of file\n+a  b\n\\ No newline at end of file"
  got <- unidiff(old = c(a = "a b"), new = c(a = "a  b"))
  expect_equal(exp, got)

  set.seed(123)
  old <- "This part of the document has stayed the same from version to version.  It shouldn't be shown if it doesn't change.  Otherwise, that would not be helping to compress the size of the changes.
This paragraph contains text that is outdated. It will be deleted in the near future.
It is important to spell check this dokument. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it."

  new <- "This is an important notice! It should therefore be located at the beginning of this document!
This part of the document has stayed the same from version to version.  It shouldn't be shown if it doesn't change.  Otherwise, that would not be helping to compress the size of the changes.
It is important to spell check this document. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.
This paragraph contains important new additions to this document."

  temp1 <- "test_file1.txt"
  temp2 <- "test_file2.txt"

  writeLines(old, temp1)
  writeLines(new, temp2)

  exp <- "===================================================================\n--- old\n+++ new\n@@ -1,3 +1,4 @@\n+This is an important notice! It should therefore be located at the beginning of this document!\n This part of the document has stayed the same from version to version.  It shouldn't be shown if it doesn't change.  Otherwise, that would not be helping to compress the size of the changes.\n-This paragraph contains text that is outdated. It will be deleted in the near future.\n-It is important to spell check this dokument. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.\n+It is important to spell check this document. On the other hand, a misspelled word isn't the end of the world. Nothing in the rest of this paragraph needs to be changed. Things can be added after it.\n+This paragraph contains important new additions to this document."
  got <- unidiff(c(old = temp1), c(new = temp2), create_head = TRUE)
  expect_equal(exp, got)

  unlink(temp1)
  unlink(temp2)

})

test_that("errors work", {

  expect_error(unidiff(old = 1, new = c(a = "a  b")), "old and new must be characters")
  expect_error(unidiff(new = 1, old = c(a = "a  b")), "old and new must be characters")

})

test_that("downloads work", {

  skip_if_offline()

  exp <- "===================================================================\n--- old\n+++ new\n@@ -972,7 +972,16 @@ wb_load <- function(\n   for (i in seq_len(nSheets)) {\n     if (sheets$typ[i] == \"worksheet\") {\n       if (length(wb$worksheets[[i]]$headerFooter)) {\n-        wb$worksheets[[i]]$headerFooter <- getHeaderFooterNode(wb$worksheets[[i]]$headerFooter)\n+        # get attributes\n+        hf_attrs <- rbindlist(xml_attr(wb$worksheets[[i]]$headerFooter, \"headerFooter\"))\n+\n+        if (!is.null(hf_attrs$alignWithMargins))\n+          wb$worksheets[[i]]$align_with_margins <- as.logical(as.integer(hf_attrs$alignWithMargins))\n+\n+        if (!is.null(hf_attrs$scaleWithDoc))\n+          wb$worksheets[[i]]$scale_with_doc     <- as.logical(as.integer(hf_attrs$scaleWithDoc))\n+\n+        wb$worksheets[[i]]$headerFooter       <- getHeaderFooterNode(wb$worksheets[[i]]$headerFooter)\n       }\n     }\n   }"
  got <- unidiff(
    old = "https://raw.githubusercontent.com/JanMarvin/openxlsx2/8b99b77ebf00a89da07d4b81542efaba51551cd9/R/wb_load.R",
    new = "https://raw.githubusercontent.com/JanMarvin/openxlsx2/228c51fbe2b0da74b434ca5f2a4aa2c833397bd6/R/wb_load.R"
  )
  expect_equal(exp, got)

  got <- unidiff(
    old = "https://raw.githubusercontent.com/JanMarvin/openxlsx2/8b99b77ebf00a89da07d4b81542efaba51551cd9/R/wb_load.R",
    new = "https://raw.githubusercontent.com/JanMarvin/openxlsx2/228c51fbe2b0da74b434ca5f2a4aa2c833397bd6/R/wb_load.R",
    with_context = TRUE
  )
  expect_equal(75494L, nchar(got))

})

test_that("whitespace changes are handled", {

  exp <- "===================================================================\n--- old\n+++ new\n@@ -1 +1 @@\n-a b\n\\ No newline at end of file\n+ a b\n\\ No newline at end of file"
  got <- unidiff(
    "a b",
    " a b"
  )
  expect_equal(exp, got)

  exp <- ""
  got <- unidiff(
    "a b\r\n",
    " a b",
    ignore_whitespace = "all"
  )
  expect_equal(exp, got)

  got <- unidiff(
    "\ta b\r\n",
    "    a b\n",
    ignore_whitespace = c("change")
  )
  expect_equal(exp, got)

  got <- unidiff(
    "\ta b\r\n",
    "    a b\n\n",
    ignore_whitespace = c("change", "blank_lines")
  )
  expect_equal(exp, got)

  got <- unidiff(
    "a b\r\n",
    "a b\n",
    ignore_whitespace = c("cr_at_eol")
  )
  expect_equal(exp, got)

  got <- unidiff(
    "a b \n",
    "a b\n",
    ignore_whitespace = c("at_eol")
  )
  expect_equal(exp, got)

})

test_that("ignore regex works", {
  old <- "Line 1\nIgnore This Line\nLine 3\n"
  new <- "Line 1\nIgnore this line\nLine 3\n"

  if (has_regex) {
    expect_equal(unidiff(old, new, ignore = "^[Ii]gnore.*$"), "")
  } else {
    expect_error(unidiff(old, new, ignore = "^[Ii]gnore.*$"), "not supported")
  }

  exp <- "===================================================================\n--- old\n+++ new\n@@ -1,3 +1,3 @@\n Line 1\n-Ignore This Line\n+Ignore this line\n Line 3"
  expect_equal(unidiff(old, new), exp)
})

test_that("ignore matches single lines", {
  old <- "# a 1\n1\n2\n3\n4\n5\nend\n"
  new <- "# a 2\n1\n2\n3\n4\n5\nend\n"
  old2 <- "x\n1\n2\n3\n4\n5\n# c\n"
  new2 <- "y\n1\n2\n3\n4\n5\n# c\n"

  if (has_regex) {
    expect_equal(unidiff(old, new, context_length = 0, ignore = "^# a [0-9]$"), "")
    got <- unidiff(old2, new2, create_head = FALSE, context_length = 0, ignore = "^#")
    expect_equal(got, "@@ -1 +1 @@\n-x\n+y")
  } else {
    expect_error(unidiff(old, new, context_length = 0, ignore = "^# a [0-9]$"), "not supported")
  }
})

test_that("encoding of the input does not matter", {
  utf8   <- "a\nGr\u00fc\u00dfe\nb\n"
  latin1 <- iconv(utf8, from = "UTF-8", to = "latin1")
  expect_equal(unidiff(utf8, latin1), "")

  f_utf8   <- tempfile()
  f_latin1 <- tempfile()
  writeBin(charToRaw(utf8), f_utf8)
  writeBin(iconv(utf8, from = "UTF-8", to = "latin1", toRaw = TRUE)[[1]], f_latin1)
  expect_equal(unidiff(f_utf8, f_latin1), "")

  got <- unidiff("\u00c1\n", "\u00cd\n", create_head = FALSE)
  expect_equal(got, "@@ -1 +1 @@\n-\u00c1\n+\u00cd")

  expect_equal(merge3(utf8, latin1, utf8), "a\nGr\u00fc\u00dfe\nb")
})

test_that("binary files are reported", {
  f1 <- tempfile(fileext = ".png")
  f2 <- tempfile(fileext = ".png")
  writeBin(as.raw(c(0x89, 0x00, 0x01)), f1)
  writeBin(as.raw(c(0x89, 0x00, 0x02)), f2)

  expect_equal(unidiff(f1, f1), "")
  expect_equal(unidiff(c(a = f1), c(b = f2)), "Binary files a and b differ")
  expect_equal(unidiff(c(a = f1), "text"), "Binary files a and new differ")
  expect_equal(unidiff(NA_character_, c(b = f2)), "Binary files /dev/null and b differ")
  expect_error(merge3(f1, f2, f1), "binary files cannot be merged")
})

test_that("text starting with http is text", {
  got <- unidiff("http is a protocol", "https is a protocol", create_head = FALSE)
  expect_match(got, "+https is a protocol", fixed = TRUE)
})

test_that("ignore pattern is converted to utf-8", {
  pattern <- iconv("^Gr\u00fcn", from = "UTF-8", to = "latin1")
  if (has_regex) {
    got <- unidiff("Gr\u00fcn 1\n", "Gr\u00fcn 2\n", ignore = pattern)
    expect_equal(got, "")
  } else {
    expect_error(unidiff("Gr\u00fcn 1\n", "Gr\u00fcn 2\n", ignore = pattern), "not supported")
  }
})

test_that("a carriage return does not split lines", {
  got <- unidiff("a\rb\n", "a\rc\n", create_head = FALSE)
  expect_equal(got, "@@ -1 +1 @@\n-a\rb\n+a\rc")
  expect_equal(merge3("a\rb\n", "a\rb\n", "a\rc\n"), "a\rc")
})

test_that("final newline of files is kept", {
  old <- tempfile()
  new <- tempfile()
  writeBin(charToRaw("a\nb\n"), old)
  writeBin(charToRaw("a\nb\nc\n"), new)
  got <- unidiff(old, new, create_head = FALSE)
  expect_equal(got, "@@ -1,2 +1,3 @@\n a\n b\n+c")

  writeBin(charToRaw("a\nb"), new)
  got <- unidiff(old, new, create_head = FALSE)
  expect_equal(got, "@@ -1,2 +1,2 @@\n a\n-b\n+b\n\\ No newline at end of file")
})
