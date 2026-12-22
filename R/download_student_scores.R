#' Download student exercise scores via clipboard
#'
#' Interactively collect per-student exercise scores pasted from the browser
#' (via `clipr::read_clip()`) and save them to a resumable temp file.
#'
#' @return Invisibly `NULL`. Scores are written to
#'   `wd("HPI/grading/StudentExes/tempstats.txt")` as a side effect.
#' @seealso [upload_student_scores()])
#' @export
#' @importFrom stats setNames
#' @importFrom utils read.table write.table
#' @param current_week Character string, the week prefix (e.g. `"FP_w01"`)
#'   used to select relevant score columns.
#' @param exes data.frame with column `ex` listing possible exercise names.
#'
download_student_scores <- function(current_week, exes)
{
# Step 3 in 0_analysis.R
confirm <- function(...) readline(paste0(..., ". ENTER for next: "))
tempfile <- wd("HPI/grading/StudentExes/tempstats.txt", FALSE)
# resume from a previous (possibly crashed) run, if present:
results <- if(file.exists(tempfile)) read.table(tempfile, header=TRUE) else NULL
# download scores for each student (can be out of order / silently missing):
for(i in 1:50){
vals <- clipr::read_clip()
if(!grepl("Exercise Statistics for",vals[14]))
  {confirm("Copy stats content from browser"); next}
n <- sub("Exercise Statistics for (.*)", "\\1", vals[14])
vals_cur <- vals[startsWith(vals, paste0("FP_",current_week))]
if(length(vals_cur)==0)
  {confirm("Nothing for ",n); next}
vals_sep <- as.numeric(sub(".*?\t([0-9.]+).*", "\\1", vals_cur))
names(vals_sep) <- sub("^FP_(.{3}).*", "\\1", vals_cur)
vals_possible <- exes$ex[startsWith(exes$ex, current_week)]
vals_final <- setNames(vals_sep[vals_possible], vals_possible)
vals_final[is.na(vals_final)] <- 0
final <- data.frame(name=n, t(vals_final))
# upsert: drop any previous row for this student, then add the current one
if(!is.null(results)) results <- results[results$name != n, , drop=FALSE]
results <- rbind(results, final)
write.table(results, tempfile, row.names=FALSE) # overwrites file
confirm("Done with ",length(vals_sep)," for ",n)
} # end of copy-paste-save loop
return(invisible(NULL)) # loop normally ended with ESC
}
