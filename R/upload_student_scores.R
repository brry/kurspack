#' Upload student exercise scores to a google sheet
#'
#' Read the scores collected by [download_student_scores()] and write them
#' into the matching student rows/exercise columns of a google sheet.
#'
#' @return Invisibly, the data.frame of scores read from the temp file.
#' @export
#' @importFrom utils read.table
#' @param partlink Google sheet identifier/URL passed to
#'   `googlesheets4::read_sheet()` and `googlesheets4::range_write()`.
#' @param current_week Character string, the week prefix used to check that
#'   all score columns belong to the current week.
#'
upload_student_scores <- function(partlink, current_week)
{
googlesheets4::local_gs4_quiet()
tempfile <- wd("HPI/grading/StudentExes/tempstats.txt")
results <- read.table(tempfile, header=TRUE)
current_sheet <- googlesheets4::read_sheet(partlink)

# the exercise columns for current_week, found by name match; keep sheet's own order
exe_cols <- colnames(results)[-1]
col_idx <- match(exe_cols, colnames(current_sheet))
if(anyNA(col_idx)) stop("columns not found in sheet: ", exe_cols[is.na(col_idx)])
current <- startsWith(exe_cols, current_week)
if(!all(current)) stop("not in current_week: ",exe_cols[!current])
if(!all(diff(col_idx) == 1)) stop("exercise columns are not contiguous in the sheet.")
col_start <- min(col_idx)
col_end <- max(col_idx)

# the sheet row for each student, by matching name against coname;
# +1 to offset the sheet's extra label row
row_idx <- match(results$name, current_sheet$coname) + 1
if(anyNA(row_idx)) stop("students not found in sheet: ", results$name[is.na(row_idx)])

# one range_write() per student (rows may not be contiguous)
pbapply::pblapply(seq_len(nrow(results)), function(i)
  {
  rng <- googlesheets4::cell_limits(ul=c(row_idx[i], col_start),
                                    lr=c(row_idx[i], col_end))
  googlesheets4::range_write(partlink, sheet="final", range=rng, col_names=FALSE,
                             data=results[i, exe_cols], reformat=FALSE)
  })

msg <- "Check google sheet. Scores written correctly? Delete tempstats.txt? y/n: "
if(readline(msg) == "y") file.remove(tempfile)

return(invisible(results))
}
