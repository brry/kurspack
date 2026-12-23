#' Update student exercise scores in a google sheet
#'
#' Read the dates collected by [download_student_scripts()]
#' For students with old submission dates, set the score to 0 in the
#' matching student rows/exercise columns of a google sheet.
#'
#' @return Invisibly, the data.frame of dates read from the temp file.
#' @export
#' @importFrom utils read.table
#' @param partlink Google sheet identifier/URL passed to
#'   `googlesheets4::read_sheet()` and `googlesheets4::range_write()`.
#' @param current_week Character string, the week prefix used to check that
#'   all score columns belong to the current week.
#' @param maxdiff Maximum acceptable age of submission (days). DEFAULT: 60
#'
update_student_scores <- function(partlink, current_week, maxdiff=60)
{
googlesheets4::local_gs4_quiet()
tempfile <- wd("HPI/grading/StudentExes/tempdates.txt")
results <- read.table(tempfile, header=TRUE)
current_sheet <- googlesheets4::read_sheet(partlink)
# to the short sheet column code ("P43", "R49") and keep only current_week columns
results$ex <- toupper(substr(sub("^FP", "R", results$exercise), 1, 3)) # ToDo 2027: check this in Python exes <= 2025
results <- results[startsWith(results$ex, current_week), , drop=FALSE]

# submissions older than maxdiff days are from a previous year (sheet not updated this year)
results$age <- as.numeric(Sys.Date() - as.Date(results$date))
results$update <- results$age > maxdiff
stale <- results[results$update, , drop=FALSE]

if(nrow(stale) == 0)
  {
  message("no score submissions outdated")
  return(invisible(results))
  }

row_idx <- match(stale$name, gsub("\\s+", "", current_sheet$coname)) + 1 # +1: label row
col_idx <- match(stale$ex, colnames(current_sheet))
found <- !is.na(row_idx) & !is.na(col_idx)
if(any(!found)) message("Skipping (not found in sheet): ",unique(stale$name[!found]))
row_idx <- row_idx[found]
col_idx <- col_idx[found]
stale <- stale[found, ]
pbapply::pblapply(seq_along(row_idx), function(i)
  {
  rng <- googlesheets4::cell_limits(ul=c(row_idx[i], col_idx[i]),
                                    lr=c(row_idx[i], col_idx[i]))
  googlesheets4::range_write(partlink, sheet="final", range=rng, col_names=FALSE,
                             data=data.frame(0), reformat=FALSE)
  })
message("Reset ", length(row_idx), " stale scores to 0.")

msg <- "Check google sheet. Scores set to 0 correctly? Delete tempdates.txt? y/n: "
if(readline(msg) == "y") file.remove(tempfile)

return(invisible(results))
}
