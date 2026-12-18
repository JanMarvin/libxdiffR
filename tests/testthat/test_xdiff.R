random_lines <- function(n, vocab) {
  sample(vocab, n, replace = TRUE)
}

text <- function(x) paste(x, collapse = "\n")

test_that("large dissimilar inputs exercise the heuristics", {
  set.seed(1)
  old_l <- paste0("o", sample(20000, 4000))
  new_l <- paste0("n", sample(20000, 4000))
  mixed <- c(old_l[1:500], new_l[1:3000], old_l[501:1000])
  for (alg in c("minimal", "patience", "histogram")) {
    got <- unidiff(text(old_l), text(mixed), create_head = FALSE, algorithm = alg)
    expect_equal(apply_unidiff(text(old_l), got), text(mixed))
  }

  shuffled <- sample(old_l)
  for (alg in c("minimal", "patience", "histogram")) {
    got <- unidiff(text(old_l), text(shuffled), create_head = FALSE, algorithm = alg)
    expect_equal(apply_unidiff(text(old_l), got), text(shuffled))
  }
})

test_that("many repeated lines are handled", {
  set.seed(2)
  vocab <- c("x", "y", "z", "")
  old_l <- random_lines(3000, vocab)
  new_l <- old_l
  idx <- sample(length(new_l), 300)
  new_l[idx] <- random_lines(300, c(vocab, "w"))
  new_l <- c(new_l[1:1000], rep("x", 150), new_l[1001:3000])
  old_l[1] <- "start"
  new_l[1] <- "start"
  old_l[length(old_l)] <- "end"
  new_l[length(new_l)] <- "end"
  for (alg in c("minimal", "patience", "histogram")) {
    for (ctx in c(0L, 3L)) {
      got <- unidiff(text(old_l), text(new_l), create_head = FALSE, algorithm = alg, context_length = ctx)
      expect_equal(apply_unidiff(text(old_l), got), text(new_l))
    }
  }
})

test_that("random edits of structured text round trip", {
  set.seed(3)
  vocab <- c(
    "f <- function(x) {", "  x + 1", "}", "", "g <- function() {", "  NULL",
    "# comment", "int main(void) {", "  return 0;", "}", "  if (a) {", "  }"
  )
  for (i in 1:60) {
    n <- sample(5:150, 1)
    old_l <- c("start", random_lines(n, vocab), "end")
    new_l <- old_l
    for (k in seq_len(sample(1:8, 1))) {
      pos <- sample(2:(length(new_l) - 1), 1)
      op <- sample(3, 1)
      if (op == 1) new_l <- new_l[-pos]
      if (op == 2) new_l <- append(new_l, random_lines(sample(1:4, 1), vocab), pos)
      if (op == 3) new_l[pos] <- paste0(new_l[pos], " ")
    }
    for (alg in c("minimal", "patience", "histogram")) {
      for (heur in c(FALSE, TRUE)) {
        got <- unidiff(text(old_l), text(new_l), create_head = FALSE, algorithm = alg, indent_heuristic = heur)
        expect_equal(apply_unidiff(text(old_l), got), text(new_l))
      }
    }
    plain <- unidiff(text(old_l), text(new_l), create_head = FALSE)
    got <- unidiff(text(old_l), text(new_l), create_head = FALSE, with_context = TRUE)
    changes <- function(x) grep("^[-+]", strsplit(x, "\n", fixed = TRUE)[[1]], value = TRUE)
    expect_equal(changes(got), changes(plain))
  }
})

test_that("whitespace options ignore whitespace changes", {
  set.seed(4)
  vocab <- c("a b c", "if (x) {", "  y <- 1", "}", "foo\tbar", "z")
  for (i in 1:20) {
    old_l <- c("start", random_lines(sample(5:40, 1), vocab), "end")
    old <- text(old_l)

    all_ws <- text(gsub("[ \t]", "", old_l))
    expect_equal(unidiff(old, all_ws, ignore_whitespace = "all"), "")

    change <- text(gsub(" ", "   ", old_l, fixed = TRUE))
    expect_equal(unidiff(old, change, ignore_whitespace = "change"), "")

    eol <- text(paste0(old_l, "  \t"))
    expect_equal(unidiff(old, eol, ignore_whitespace = "at_eol"), "")
    expect_equal(unidiff(old, eol, ignore_whitespace = "all"), "")

    cr <- text(paste0(old_l, "\r"))
    expect_equal(unidiff(paste0(old, "\n"), paste0(cr, "\n"), ignore_whitespace = "cr_at_eol"), "")

    blank <- text(as.vector(rbind(old_l, "")))
    expect_equal(unidiff(paste0(old, "\n"), blank, ignore_whitespace = "blank_lines"), "")

    for (opt in list("all", "change", "at_eol", "cr_at_eol", "blank_lines", c("change", "blank_lines"))) {
      got <- unidiff(old, text(c(old_l, "extra")), ignore_whitespace = opt, create_head = FALSE)
      expect_true(grepl("+extra", got, fixed = TRUE))
    }
  }
})

test_that("function context follows function headers", {
  body <- paste0("  line", 1:30)
  old_l <- c("first <- function() {", body, "}", "", "second <- function() {", body, "}")
  new_l <- old_l
  new_l[20] <- "  changed"
  new_l[60] <- "  changed too"
  for (alg in c("minimal", "patience", "histogram")) {
    got <- unidiff(text(old_l), text(new_l), create_head = FALSE, with_context = TRUE, algorithm = alg)
    expect_match(got, "@@ -1,", fixed = TRUE)
    expect_match(got, "second <- function() {", fixed = TRUE)
  }
  got <- unidiff(text(old_l), text(new_l), create_head = FALSE, context_length = 0)
  expect_match(got, "@@ -20 +20 @@ first <- function() {", fixed = TRUE)
})

count_markers <- function(x, marker) {
  sum(startsWith(strsplit(x, "\n", fixed = TRUE)[[1]], marker))
}

test_that("merge3 of unchanged sides returns the changed side", {
  set.seed(5)
  vocab <- c("a", "b", "c", "d", "", "x y", "  z")
  for (i in 1:30) {
    base_l <- random_lines(sample(1:40, 1), vocab)
    new_l <- base_l
    pos <- sample(length(new_l), 1)
    new_l[pos] <- "changed"
    new_l <- append(new_l, "added", sample(0:length(new_l), 1))
    base <- paste0(text(base_l), "\nend")
    new <- paste0(text(new_l), "\nend")
    for (lvl in c("minimal", "eager", "zealous", "zealous_alnum")) {
      expect_equal(merge3(base, base, new, level = lvl), new)
      expect_equal(merge3(base, new, base, level = lvl), new)
    }
    # the minimal level does not refine conflicts and so does not see identical changes
    for (lvl in c("eager", "zealous", "zealous_alnum")) {
      expect_equal(merge3(base, new, new, level = lvl), new)
    }
  }
})

test_that("merge3 combines disjoint edits", {
  set.seed(6)
  for (i in 1:30) {
    base_l <- paste0("line", 1:60)
    one <- base_l
    two <- base_l
    exp <- base_l
    p1 <- sample(2:20, 1)
    p2 <- sample(40:58, 1)
    one[p1] <- "one"
    two[p2] <- "two"
    exp[p1] <- "one"
    exp[p2] <- "two"
    if (i %% 2 == 0) {
      one <- append(one, c("more", "lines"), 25)
      exp <- append(exp, c("more", "lines"), 25)
    }
    if (i %% 3 == 0) {
      two <- two[two != "line30"]
      exp <- exp[exp != "line30"]
    }
    for (lvl in c("minimal", "eager", "zealous", "zealous_alnum")) {
      for (sty in list(NULL, "diff3", "zdiff3")) {
        got <- merge3(text(base_l), text(one), text(two), level = lvl, style = sty)
        expect_equal(got, text(exp))
      }
    }
  }
})

test_that("merge3 conflicts are marked and resolved by favor", {
  set.seed(7)
  vocab <- c("alpha", "beta", "gamma", "delta", "", "eps eps", "  zeta")
  for (i in 1:25) {
    base_l <- random_lines(sample(10:60, 1), vocab)
    one <- base_l
    two <- base_l
    for (k in seq_len(sample(1:5, 1))) {
      pos <- sample(length(base_l), 1)
      one[pos] <- paste0("one", k)
      two[pos] <- paste0("two", k)
    }
    if (i %% 2 == 0) one <- append(one, "tail one", sample(0:length(one), 1))
    if (i %% 3 == 0) two <- two[-sample(length(two), 1)]
    base <- text(base_l)
    for (lvl in c("minimal", "eager", "zealous", "zealous_alnum")) {
      for (sty in list(NULL, "diff3", "zdiff3")) {
        got <- merge3(base, text(one), text(two), level = lvl, style = sty)
        expect_equal(count_markers(got, "<<<<<<< Head"), count_markers(got, ">>>>>>> Incoming"))
        expect_equal(count_markers(got, "<<<<<<< Head"), count_markers(got, "======="))
      }
    }
    for (fav in c("ours", "theirs", "union")) {
      got <- merge3(base, text(one), text(two), favor = fav)
      expect_equal(count_markers(got, "<<<<<<< Head"), 0L)
    }
  }
})

test_that("merge3 simplifies near by conflicts", {
  # (base, merge1, merge2) with conflicts less than 3 lines apart, and the number of conflicts per level
  cases <- list(
    list("1\n2\n3\n4\n5\n6\n7\n8\n9\n", "1\nA\n3\n4\nB\n6\n7\n8\n9\n", "1\nX\n3\n4\nY\n6\n7\n8\n9\n"),
    list("a\n.\n.\nb\n", "A\n.\n.\nB\n", "X\n.\n.\nY\n"),
    list("a\n.\nb\n", "A\n.\nB\n", "X\n.\nY\n"),
    list("a\nb\nc\nd\n", "a\nB\nc\nD\n", "a\nBB\nc\nDD\n")
  )
  for (case in cases) {
    for (lvl in c("minimal", "eager")) {
      got <- merge3(case[[1]], case[[2]], case[[3]], level = lvl)
      expect_equal(count_markers(got, "<<<<<<< Head"), 2L)
    }
    for (lvl in c("zealous", "zealous_alnum")) {
      got <- merge3(case[[1]], case[[2]], case[[3]], level = lvl)
      expect_equal(count_markers(got, "<<<<<<< Head"), 1L)
    }
  }
  expect_equal(
    merge3("a\nb\nc\nd\n", "a\nB\nc\nD\n", "a\nBB\nc\nDD\n", level = "zealous_alnum"),
    "a\n<<<<<<< Head\nB\nc\nD\n=======\nBB\nc\nDD\n>>>>>>> Incoming"
  )
})

test_that("merge3 keeps the line ending style", {
  base <- "a\r\nb\r\nc\r\n"
  one <- "a\r\nX\r\nc\r\n"
  two <- "a\r\nY\r\nc\r\n"
  got <- merge3(base, one, two)
  expect_match(got, "<<<<<<< Head\r\nX\r\n=======\r\nY\r\n>>>>>>> Incoming\r\n", fixed = TRUE)

  one <- "a\r\nX\r\nc"
  two <- "a\r\nY\r\nc"
  got <- merge3("a\r\nb\r\nc", one, two)
  expect_match(got, "\r\n=======\r\n", fixed = TRUE)

  got <- merge3("a\nb\nc", "a\nX\nc", "a\nY\nc")
  expect_false(grepl("\r", got, fixed = TRUE))
})

test_that("merge3 handles edge cases of line endings and empty input", {
  expect_equal(merge3("", "", ""), "")
  expect_equal(merge3("", "a", "a", level = "zealous_alnum"), "a")
  expect_equal(merge3("", "a", ""), "a")
  expect_equal(merge3("a", "a", "b"), "b")
  expect_equal(merge3("a", "b", "c"), "<<<<<<< Head\nb\n=======\nc\n>>>>>>> Incoming")
  expect_equal(merge3("a\nb", "a\nB", "a\nb"), "a\nB")
  expect_equal(merge3("a\nb", "a\nb", "a\nB"), "a\nB")
  expect_equal(merge3("a\r\nb", "a\r\nB", "a\r\nb"), "a\r\nB")
  expect_equal(merge3("a\r\nb\r\n", "a\r\nB\r\n", "a\r\nb\r\n"), "a\r\nB")
  expect_equal(
    merge3("x\r\ny", "x\r\nY", "X\r\ny"),
    "<<<<<<< Head\r\nx\r\nY\r\n=======\r\nX\r\ny\r\n>>>>>>> Incoming"
  )
  expect_equal(
    merge3("x\ny\n", "x\nY\n", "X\ny\n"),
    "<<<<<<< Head\nx\nY\n=======\nX\ny\n>>>>>>> Incoming"
  )
  expect_equal(merge3("a\n", "", "a\nb\n"), "<<<<<<< Head\n=======\na\nb\n>>>>>>> Incoming")
})

test_that("merge3 with identical changes on both sides", {
  got <- merge3("a\nb\nc\n", "a\nX\nc\nd\n", "a\nX\nc\ne\n", level = "zealous_alnum")
  expect_equal(got, "a\nX\nc\n<<<<<<< Head\nd\n=======\ne\n>>>>>>> Incoming")
  got <- merge3("a\nb\nc\n", "a\nX\nc\nd\n", "a\nX\nc\ne\n", level = "minimal")
  expect_equal(count_markers(got, "<<<<<<< Head"), 2L)
})

test_that("long common runs inside large changes are used by the heuristics", {
  set.seed(8)
  # shuffled blocks of unique lines: large edit cost with long common runs
  for (run in c(100, 40, 25)) {
    old_l <- paste0("l", 1:6000)
    blocks <- split(old_l, ceiling(seq_along(old_l) / run))
    new_l <- unlist(blocks[sample(length(blocks))], use.names = FALSE)
    for (alg in c("minimal", "myers", "patience", "histogram")) {
      got <- unidiff(text(old_l), text(new_l), create_head = FALSE, algorithm = alg)
      expect_equal(apply_unidiff(text(old_l), got), text(new_l))
      got <- unidiff(text(new_l), text(old_l), create_head = FALSE, algorithm = alg)
      expect_equal(apply_unidiff(text(new_l), got), text(old_l))
    }
  }

  # many swapped neighbours between long common runs, the heuristics need more than 65536 diagonals
  old_l <- character()
  new_l <- character()
  for (i in 1:1500) {
    common <- paste0("c", i, "_", 1:30)
    old_l <- c(old_l, paste0("a", i), paste0("b", i), common)
    new_l <- c(new_l, paste0("b", i), paste0("a", i), common)
  }
  got <- unidiff(text(old_l), text(new_l), create_head = FALSE)
  expect_equal(apply_unidiff(text(old_l), got), text(new_l))
  got <- unidiff(text(new_l), text(old_l), create_head = FALSE)
  expect_equal(apply_unidiff(text(new_l), got), text(old_l))

  # runs at the start and at the end of the changes
  old_l <- c(paste0("s", 1:50), paste0("o", sample(1e6, 3000)), paste0("e", 1:50))
  new_l <- c(paste0("s", 1:50), paste0("n", sample(1e6, 3000)), paste0("e", 1:50))
  got <- unidiff(text(old_l), text(new_l), create_head = FALSE)
  expect_equal(apply_unidiff(text(old_l), got), text(new_l))

  # a diagonal of matches between two otherwise different files
  x <- paste0("x", sample(1e6, 3000))
  old_l <- c(x, paste0("o", sample(1e6, 800)))
  new_l <- c(paste0("n", sample(1e6, 800)), x)
  got <- unidiff(text(old_l), text(new_l), create_head = FALSE)
  expect_equal(apply_unidiff(text(old_l), got), text(new_l))
  got <- unidiff(text(new_l), text(old_l), create_head = FALSE)
  expect_equal(apply_unidiff(text(new_l), got), text(old_l))
})

test_that("function context at the end of a file", {
  old_l <- c("first <- function() {", paste0("  a", 1:20), "}")
  # a function is appended
  new_l <- c(old_l, "", "second <- function() {", "  b", "}")
  got <- unidiff(text(old_l), text(new_l), create_head = FALSE, with_context = TRUE)
  expect_match(got, "+second <- function() {", fixed = TRUE)
  # lines are appended to a function
  new_l <- c(old_l[-length(old_l)], "  more", "  lines", "}")
  got <- unidiff(text(old_l), text(new_l), create_head = FALSE, with_context = TRUE)
  expect_match(got, "+  more", fixed = TRUE)
  expect_match(got, "first <- function() {", fixed = TRUE)
  # lines are appended after the function
  new_l <- c(old_l, "  # trailing", "  # lines")
  got <- unidiff(text(old_l), text(new_l), create_head = FALSE, with_context = TRUE)
  expect_match(got, "+  # trailing", fixed = TRUE)
  # a function is removed
  got <- unidiff(text(new_l), text(old_l), create_head = FALSE, with_context = TRUE)
  expect_match(got, "-  # trailing", fixed = TRUE)
  # whole file added and removed
  got <- unidiff("", text(old_l), create_head = FALSE, with_context = TRUE)
  expect_match(got, "+first <- function() {", fixed = TRUE)
  got <- unidiff(text(old_l), "", create_head = FALSE, with_context = TRUE)
  expect_match(got, "-first <- function() {", fixed = TRUE)
})

test_that("function context and ignored changes", {
  old_l <- c("f <- function() {", "  # one", paste0("  l", 1:10), "  x", paste0("  m", 1:10), "}")
  new_l <- old_l
  new_l[2] <- "  # two"
  new_l[13] <- "  y"
  if (has_regex) {
    got <- unidiff(text(old_l), text(new_l), create_head = FALSE, with_context = TRUE, ignore = "^  # ")
    expect_match(got, "+  y", fixed = TRUE)
    # the ignored change is shown, once the function context reaches it
    expect_match(got, "+  # two", fixed = TRUE)
    got <- unidiff(text(old_l), text(new_l), create_head = FALSE, context_length = 0, ignore = "^  # ")
    expect_equal(got, "@@ -13 +13 @@ f <- function() {\n-  x\n+  y")
    expect_equal(unidiff(text(old_l), text(old_l), ignore = "^  # "), "")
  } else {
    expect_error(unidiff(text(old_l), text(new_l), with_context = TRUE, ignore = "^  # "), "not supported")
  }
})

test_that("indent heuristic on repeated indented blocks", {
  set.seed(9)
  block <- c("  if (a) {", "    b()", "  }", "")
  vocab <- c(block, "\t\tx", "        y", "z", "  ", "   \t ", "# c", "}")
  for (i in 1:40) {
    old_l <- c("start", rep(block, sample(2:10, 1)), random_lines(sample(0:20, 1), vocab), "end")
    new_l <- old_l
    for (k in seq_len(sample(1:4, 1))) {
      pos <- sample(2:(length(new_l) - 1), 1)
      new_l <- if (k %% 2) append(new_l, block, pos) else new_l[-(pos:min(pos + 2, length(new_l) - 1))]
    }
    for (alg in c("minimal", "patience", "histogram")) {
      got <- unidiff(text(old_l), text(new_l), create_head = FALSE, algorithm = alg, indent_heuristic = TRUE)
      expect_equal(apply_unidiff(text(old_l), got), text(new_l))
    }
  }
})
