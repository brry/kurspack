download_student_scores <- function(partlink, current_week, exes, students)
{
# Step 3 in 0_analysis.R
confirm <- function(...) readline(paste0(..., ". ENTER for next: "))
tempfile <- wd("HPI/grading/StudentExes/tempstats.txt", FALSE)
# resume from a previous (possibly crashed) run, if present:
results <- if(file.exists(tempfile)) read.table(tempfile, header=TRUE) else NULL
# download scores for each student (can be out of order / silently missing):
for(i in 1:50){
vals <- clipr::read_clip()
if(!grepl("Exercise Statistics for",vals[14])) {confirm("Copy stats content from browser"); next}
n <- sub("Exercise Statistics for (.*)", "\\1", vals[14])
vals_cur <- vals[startsWith(vals, paste0("FP_",current_week))]
if(length(vals_cur)==0) {confirm("Nothing for ",n); next}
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
if(confirm("Done with ",length(vals_sep)," for ",n)=="done") break else next
} # end of copy-paste-save loop

# ToDo: write to google sheet:

# row <- which(p$coname==n)+2
# col <- which(startsWith(colnames(p),current_week))[1]
# rng <- googlesheets4::cell_limits(ul=c(row, col), lr=c(row, col))
# googlesheets4::range_write(partlink, sheet="final", data=vals, range=rng,
#                            col_names=FALSE, reformat=FALSE)

# ToDo: let user check sheet + confirm it's OK, then delete tempfile
results
}
