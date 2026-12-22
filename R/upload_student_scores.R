upload_student_scores <- function(partlink, current_week)
{
tempfile <- wd("HPI/grading/StudentExes/tempstats.txt")
results <- read.table(tempfile, header=TRUE)

# row <- which(p$coname==n)+2
# col <- which(startsWith(colnames(p),current_week))[1]
# rng <- googlesheets4::cell_limits(ul=c(row, col), lr=c(row, col))
# googlesheets4::range_write(partlink, sheet="final", data=vals, range=rng,
#                            col_names=FALSE, reformat=FALSE)

# ToDo: let user check sheet + confirm it's OK, then delete tempfile
results
}
