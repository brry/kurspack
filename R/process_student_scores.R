process_student_scores <- function(partlink, current_week, exes, students)
{
# Step 3 in 0_analysis.R
confirm <- function(...) readline(paste0(..., ". 'done' to write to sheet, ENTER for next: "))
tempfile <- wd("HPI/grading/StudentExes/tempstats.txt", FALSE)
# download scores for each student:
for(i in 1:50){
vals <- clipr::read_clip()
if(!grepl("Exercise Statistics for",vals[14])) {confirm("Copy stats content from browser"); next}
n <- sub("Exercise Statistics for (.*)", "\\1", vals[14])
vals_cur <- vals[startsWith(vals, paste0("FP_",current_week))]
if(length(vals_cur)==0) {confirm("Nothing for ",n); next}

vals_cur <- vals_cur[c(6,1:4)] # ToDo: remove this temporary simulation once all works

vals_parts <- strsplit(vals_cur, "\t")
vals_sep <- as.numeric(sapply(vals_parts, `[`, 2))
names(vals_sep) <- sub("^FP_(.{3}).*", "\\1", sapply(vals_parts, `[`, 1))
vals_possible <- exes$ex[startsWith(exes$ex, current_week)]
vals_final <- rep(0, length(vals_possible))
names(vals_final) <- vals_possible
vals_final[names(vals_sep)] <- vals_sep
final <- data.frame(name=n,t(vals_final))
write.table(final, tempfile, append=TRUE, row.names=FALSE)

if(confirm("Done with ",length(vals_sep)," for ",n)=="done") break else next
} # end of copy-paste-save loop

# write to google sheet:

# row <- which(p$coname==n)+2
# col <- which(startsWith(colnames(p),current_week))[1]
# rng <- googlesheets4::cell_limits(ul=c(row, col), lr=c(row, col))
# googlesheets4::range_write(partlink, sheet="final", data=vals, range=rng,
#                            col_names=FALSE, reformat=FALSE)

# ToDo: let user check sheet + confirm it's OK, then delete tempfile
}
