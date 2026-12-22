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
#' @param maxdiff Maximum acceptable age of submission (days). DEFAULT: 30
#'
update_student_scores <- function(partlink, current_week, maxdiff=30)
{
googlesheets4::local_gs4_quiet()
tempfile <- wd("HPI/grading/StudentExes/tempdates.txt")
results <- read.table(tempfile, header=TRUE)
current_sheet <- googlesheets4::read_sheet(partlink)

# ToDo: identify students who did not submit this year
# but have scores from last year noted via upload_student_scores.R
# and set their row/column combinations to 0

return(invisible(results))
}
