#' Open git diff for a slide file since a given week
#'
#' Look up the slide file matching `current_week`, open a GitHub compare URL
#' showing changes since that slide's date, and copy the file path to the clipboard.
#'
#' @return Invisibly, the compare URL (also opened in the browser).
#' @export
#' @importFrom utils browseURL read.table
#'
#' @param current_week Character string identifying the slide, e.g. "R12" or "P13".
#'
slidechanges <- function(
    current_week
    ){

git_compare_since <- function(date, file) {
  cm   <- git2r::commits()
  when <- do.call(c, lapply(cm, function(x) as.Date(as.POSIXct(x$author$when))))
  sha  <- cm[[which(when <= date)[1]]]$sha
  dig <- digest::digest(file, algo="sha256", serialize=FALSE)
  sha <- substr(sha,1,7)
  dig <- substr(dig,1,7)
  url <- paste0("https://github.com/brry/kurs/compare/", sha, "...main#diff-",dig)
  utils::browseURL(url)
  return(invisible(url))
}
# git_compare_since(as.Date("2026-04-03"), "R_slides/13_Help_pres.Rnw")

vids <- read.table(text="
2026-10-01 i_slides/11_CourseInfo_pres.Rnw
2026-10-01 i_slides/12_git_quarto_pres.Rnw
2026-10-01 i_slides/13_Exercises_pres.Rnw
2026-10-01 i_slides/14_AI_coding_pres.Rnw

2026-10-02 py_slides/11_Intro_pres.Rnw
2025-10-17 py_slides/12_DataTypes_pres.Rnw
2025-10-17 py_slides/13_Functions_pres.Rnw
2025-10-17 py_slides/14_Import_pres.Rnw
2025-10-17 py_slides/15_Linter_pres.Rnw
2025-10-22 py_slides/21_Char_pres.Rnw
2025-10-22 py_slides/22_Objecttypes_pres.Rnw
2025-10-22 py_slides/23_List_pres.Rnw
2025-10-22 py_slides/24_Dict_pres.Rnw
2025-10-30 py_slides/31_Conditionals_pres.Rnw
2025-10-30 py_slides/32_Loops_pres.Rnw
2025-10-30 py_slides/33_ListComprehension_pres.Rnw
2025-11-06 py_slides/41_Errors_pres.Rnw
2025-11-06 py_slides/42_Classes_pres.Rnw
2025-11-06 py_slides/43_Unittests_pres.Rnw
2025-11-14 py_slides/51_Numpy_pres.Rnw
2025-11-14 py_slides/52_Pandas_pres.Rnw
2025-11-14 py_slides/53_Misc_pres.Rnw

2025-11-20 R_slides/11_Welcome_pres.Rnw
2025-11-20 R_slides/12_Syntax_pres.Rnw
2025-11-20 R_slides/13_Help_pres.Rnw
2025-11-20 R_slides/14_Vectors_pres.Rnw
2025-11-26 R_slides/21_Statistics_pres.Rnw
2025-11-26 R_slides/22_Functions_pres.Rnw
2025-11-26 R_slides/23_Conditions_pres.Rnw
2025-11-26 R_slides/24_Packages_pres.Rnw
2025-12-03 R_slides/31_Logic_pres.Rnw
2025-12-03 R_slides/32_Charstrings_pres.Rnw
2025-12-03 R_slides/33_Categories_pres.Rnw
2025-12-03 R_slides/34_DatesTimes_pres.Rnw
2025-12-03 R_slides/35_TypesOverview_pres.Rnw
2025-12-11 R_slides/41_DataFrames_pres.Rnw
2025-12-11 R_slides/42_Matrices_pres.Rnw
2025-12-11 R_slides/43_Lists_pres.Rnw
2025-12-11 R_slides/44_Arrays_pres.Rnw
2025-12-11 R_slides/45_ObjectTypes_pres.Rnw
2026-01-01 R_slides/51_Read_pres.Rnw
2026-01-01 R_slides/52_Merge_pres.Rnw
2026-01-01 R_slides/53_MissingData_pres.Rnw
2026-01-01 R_slides/54_DataSources_pres.Rnw
2026-01-08 R_slides/61_Scatterplots_pres.Rnw
2026-01-08 R_slides/62_Lineplots_pres.Rnw
2026-01-08 R_slides/63_Barplots_pres.Rnw
2026-01-08 R_slides/64_LowLevel_pres.Rnw
2026-01-14 R_slides/71_Composition_pres.Rnw
2026-01-14 R_slides/72_DistributionPlots_pres.Rnw
2026-01-14 R_slides/73_Export_pres.Rnw
2026-01-14 R_slides/74_Outlook_pres.Rnw
2026-01-22 R_slides/81_FunctionDetails_pres.Rnw
2026-01-22 R_slides/82_Debugging_pres.Rnw
2026-01-22 R_slides/83_Loops_pres.Rnw
")
colnames(vids) <- c("date", "file")
vids$date <- as.Date(vids$date)

sel <- grepl(paste0("^", substr(current_week,1,1), ".*/", substr(current_week,2,3)),
             vids$file, ignore.case=TRUE)
sel <- vids[which(sel)[1],]
git_compare_since(sel$date, sel$file)
clipr::write_clip(sel$file)
}
