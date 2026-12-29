if(FALSE){
# List files changed since a given date, in a given folder, whether the
# change is committed, still local/uncommitted, or already pushed.
#
# Use case: after improving exercises under various aspects (kept as
# separate git commits), get a checklist of files to manually re-upload to
# CodeOcean by point-and-click. Delete lines from the resulting text file
# in tempdir() as you upload each one, so you can pick up where you left
# off across several sessions.
#
# How it finds changes:
# - `git log --since <date> --name-only` catches anything touched in a
#   commit since that date, whether or not it has been pushed yet (pushing
#   doesn't change commit dates).
# - `find -newermt <date>` catches files with a modification time after
#   that date, which is the only way to see uncommitted/staged local edits
#   (they have no commit date to check).
# The two lists are unioned and de-duplicated. `__pycache__` (compiled
# Python bytecode) is excluded since it's never something to re-upload.

# --- settings: adjust these two, then source the script -------------------
folder <- "py_exercises"
folder <- "R_exercises"
since_date <- "2026-09-23 00:00:00" # CO batch updates: <2026-09-23
# ---------------------------------------------------------------------------

repo_root <- normalizePath(rprojroot::find_root(rprojroot::is_git_root))
folder_path <- file.path(repo_root, folder)
stopifnot(dir.exists(folder_path))

git_changed <- system2(
  "git",
  args = c(
    "-C", shQuote(repo_root),
    "log", paste0("--since=", shQuote(since_date)),
    "--name-only", "--pretty=format:",
    "--", shQuote(folder)
  ),
  stdout = TRUE, stderr = FALSE
)

mtime_changed <- system2(
  "find",
  args = c(
    shQuote(folder_path),
    "-type", "f",
    "-newermt", shQuote(since_date),
    "-print"
  ),
  stdout = TRUE, stderr = FALSE
)
# `find` returns absolute paths; make them relative to repo_root like the
# git output, so the two lists merge cleanly.
mtime_changed <- sub(paste0("^", repo_root, "/"), "", mtime_changed)

changed_files <- c(git_changed, mtime_changed)
changed_files <- changed_files[nzchar(changed_files)]
changed_files <- changed_files[!grepl("__pycache__", changed_files)]
changed_files <- sort(unique(changed_files))

# Insert a "----" separator line whenever the exercise prefix changes (e.g.
# between p11* and p12*), to make the checklist easier to scan.
exercise_prefix <- function(x) {
  sub("^([A-Za-z]+[0-9]+).*$", "\\1", basename(x))
}
prefixes <- exercise_prefix(changed_files)
out_lines <- changed_files
if (length(prefixes) > 1) {
  new_group <- c(FALSE, prefixes[-1] != prefixes[-length(prefixes)])
  out_lines <- character(0)
  for (i in seq_along(changed_files)) {
    if (new_group[i]) out_lines <- c(out_lines, "----")
    out_lines <- c(out_lines, changed_files[i])
  }
}

# --- write result to a text file in tempdir() and open it in RStudio ------
out_file <- file.path(
  tempdir(),
  paste0("filechanges_", format(Sys.Date(), "%Y%m%d"), "_", gsub("[^A-Za-z0-9]", "", folder), ".txt")
)
writeLines(out_lines, out_file)

message(
  length(changed_files), " changed file(s) in '", folder,
  "' since ", since_date, ". Written to: ", out_file
)

if (rstudioapi::isAvailable()) {
  rstudioapi::navigateToFile(out_file)
} else {
  file.edit(out_file)
}
}
