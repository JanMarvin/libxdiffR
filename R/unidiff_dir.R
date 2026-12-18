#' Function to generate MD5 hashes for all files in a directory
#' @param directory the file directory to create md5 hashes for
#' @importFrom digest digest
#' @inheritParams base::list.files
#' @noRd
generate_md5_df <- function(directory, pattern = NULL) {
  # Get a list of all files in the directory and its subdirectories
  rel <- dir(directory, recursive = TRUE)
  if (!is.null(pattern)) rel <- rel[grepl(pattern, rel)]
  files <- file.path(directory, rel)

  # Create a data frame with file names and their MD5 hashes
  md5_df <- data.frame(
    file_path = files,
    file_name = basename(files),
    md5_hash = vapply(files, digest::digest, NA_character_, algo = "md5", file = TRUE, USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )

  md5_df$origin <- file.path(".", rel)

  md5_df
}


#' Function to compare files between two directories
#' @param old,new directories to check
#' @inheritParams base::list.files
#' @noRd
compare_directories <- function(old, new, pattern = NULL) {
  # Generate MD5 dataframes for both directories
  df1 <- generate_md5_df(old, pattern = pattern)
  df2 <- generate_md5_df(new, pattern = pattern)

  # Full join to compare files based on file name
  all_files <- merge(df1, df2, by = "origin", all = TRUE, suffixes = c("_dir1", "_dir2"))

  # Identify status of each file
  all_files$status <- ifelse(
    is.na(all_files$file_path_dir2),
    "Deleted",
    ifelse(
      is.na(all_files$file_path_dir1),
      "Newly Created",
      ifelse(
        all_files$md5_hash_dir1 != all_files$md5_hash_dir2,
        "Modified",
        "Unchanged"
      )
    )
  )

  deleted <- which(all_files$status == "Deleted" & all_files$md5_hash_dir1 != "d41d8cd98f00b204e9800998ecf8427e")
  added   <- which(all_files$status == "Newly Created")

  # pair identical, non-empty files one to one, files keeping their name first
  for (same_name in c(TRUE, FALSE)) {
    for (i in deleted[all_files$status[deleted] == "Deleted"]) {
      match_i <- all_files$md5_hash_dir2[added] == all_files$md5_hash_dir1[i]
      if (same_name) match_i <- match_i & all_files$file_name_dir2[added] == all_files$file_name_dir1[i]
      j <- added[which(match_i)[1]]
      if (is.na(j)) next

      all_files$file_path_dir2[i] <- all_files$file_path_dir2[j]
      all_files$status[i] <- "Renamed"
      all_files$status[j] <- "Unchanged"
      added <- added[added != j]
    }
  }

  # Filter out unchanged files and select relevant columns
  final_comparison <- all_files[all_files$status != "Unchanged", c("file_path_dir1", "file_path_dir2", "status")]

  final_comparison
}


#' Compare Files Between Two Directories Using Unified Diffs
#'
#' The `unidiff_dir()` function compares files between two directories and generates unified diffs for each differing file. This function is useful for identifying and displaying differences between two directory structures, such as when comparing different versions of a codebase.
#'
#' @param old The directory path of the first directory to compare.
#' @param new The directory path of the second directory to compare.
#' @param pattern An optional regular expression. Only files whose path relative to `old` and `new` (e.g. `"R/a.R"`) matches the pattern are included in the comparison. Default is `NULL`, meaning all files are compared. Note that this is a regular expression, not a glob: use `"\\.R$"` for files ending in `.R`, not `"*.R"`, and `"^R/.*\\.R$"` for such files in the `R/` folder only.
#' @inheritParams base::list.files
#' @inheritParams unidiff
#'
#' @return A character string containing the unified diffs for all differing files between the two directories.
#' @examples
#' old <- file.path(tempdir(), "old")
#' new <- file.path(tempdir(), "new")
#' for (dir in c(old, new)) dir.create(file.path(dir, "R"), recursive = TRUE)
#' writeLines("a <- 1", file.path(old, "R", "a.R"))
#' writeLines("a <- 2", file.path(new, "R", "a.R"))
#' writeLines("old text", file.path(old, "R", "notes.txt"))
#' writeLines("new text", file.path(new, "R", "notes.txt"))
#'
#' # only files ending in .R in the R/ folder, compared from the top folder
#' cat(unidiff_dir(old, new, pattern = "^R/.*\\.R$"))
#'
#' # the same, by comparing the R/ folders directly
#' cat(unidiff_dir(file.path(old, "R"), file.path(new, "R"), pattern = "\\.R$"))
#'
#' unlink(c(old, new), recursive = TRUE)
#' @export
unidiff_dir <- function(old, new, pattern = NULL, create_head = TRUE, with_context = FALSE, context_length = 3, ignore_whitespace = NULL, algorithm = "minimal", indent_heuristic = FALSE, ignore = NULL) {

  if (!dir.exists(old)) stop("directory does not exist: ", old)
  if (!dir.exists(new)) stop("directory does not exist: ", new)

  comparison_result <- compare_directories(old, new, pattern = pattern)

  diffs <- vapply(seq_len(nrow(comparison_result)), function(x) {
    old_file <- comparison_result[x, "file_path_dir1"]
    new_file <- comparison_result[x, "file_path_dir2"]
    if (comparison_result[x, "status"] == "Renamed") {
      res <- sprintf("rename from %s\nrename to %s", old_file, new_file)
      if (create_head) {
        res <- paste0(sprintf("diff --git %s %s\n", old_file, new_file), res)
      }
      return(res)
    }

    res <- unidiff(
      old = old_file,
      new = new_file,
      create_head = create_head,
      with_context = with_context,
      context_length = context_length,
      ignore_whitespace = ignore_whitespace,
      algorithm = algorithm,
      indent_heuristic = indent_heuristic,
      ignore = ignore
    )

    # empty files have no hunks, but their creation or deletion is a change
    if (create_head && !nzchar(res) && is.na(old_file) && !is.na(new_file)) {
      res <- sprintf("diff --git %s %s\nnew file mode 100644\n--- /dev/null\n+++ %s", new_file, new_file, new_file)
    }
    if (create_head && !nzchar(res) && !is.na(old_file) && is.na(new_file)) {
      res <- sprintf("diff --git %s %s\ndeleted file mode 100644\n--- %s\n+++ /dev/null", old_file, old_file, old_file)
    }
    if (create_head && startsWith(res, "Binary files ")) {
      paths <- c(old_file, new_file)
      paths[is.na(paths)] <- paths[!is.na(paths)]
      res <- paste0(sprintf("diff --git %s %s\n", paths[1], paths[2]), res)
    }

    res
  }, NA_character_)

  diffs <- diffs[nzchar(diffs)]
  # parsers such as diff2html attach a following "---" header to an entry without hunks
  no_hunks <- startsWith(diffs, "diff --git ")
  diff_dir <- paste0(c(diffs[!no_hunks], diffs[no_hunks]), collapse = "\n")

  diff_dir
}
