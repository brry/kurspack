# Compile all files at once
# Berry Boessenkool, 2021

Sys.setenv(OBJC_DISABLE_INITIALIZE_FORK_SAFETY = "YES")
# https://claude.ai/share/899142f7-2639-40b6-aa74-c16586b74be0

#' List the source files referenced in a course's masterfile
#'
#' Determine the masterfile for the course (language/type) of a given
#' directory, then parse it for the `\\input{...}` lines to list the `.Rnw`
#' files that make up the slides, in presentation order.
#'
#' @param dir Directory identifying the course masterfile to use; must be a
#'   subfolder of (or be) a folder containing `/kurs` in its path. The
#'   language/type is inferred from `dir`'s path: `"en"` if it contains
#'   `"/R_"`, `"py"` if it contains `"/py_"`, `"i"` if it contains `"/i_"`,
#'   else `"de"`. Default: `"."`.
#'
#' @return A list with elements `i` (integer index per file), `name` (slide
#'   names derived from the filenames), `file` (`.Rnw` file paths), `master`
#'   (masterfile base name), `masterfile` (masterfile name with extension),
#'   `lang` (inferred language/type).
#'
# All the files sourced in masterfile:
slides_files <- function(dir="."){ # dir: different masterfile, depending on de/en
dir <- normalizePath(dir, winslash="/")
if(!grepl("/kurs", dir) || basename(dir)=="kurs")
 stop("getwd is ", getwd(), "\nNeeds to be subfolder in 'kurs'")
lang <- if(grepl("/R_", dir)) "en" else "de"
if(grepl("/py_", dir)) lang <- "py"
if(grepl("/i_", dir)) lang <- "i"
master <- c(en="Rcourse", de="RMOOC", py="PyCourse", i="FP_infrastructure")[lang]
masterfile <- paste0(master,".Rnw")
berryFunctions::checkFile(masterfile)
f <- readLines(masterfile, encoding="UTF-8")
f <- f[substr(f,1,1)!="%"]
f <- f[1:grep("\\end{document}", f, fixed=TRUE)[1]]
f <- grep("\\input{", f, value=TRUE, fixed=TRUE)
f <- gsub("\\input{", "", f, fixed=TRUE)
f <- gsub("}", "", f, fixed=TRUE)
f <- f[f!="z_titelfolie"]
f2 <- paste0(f,".Rnw")
nexi <- !file.exists(f2)
if(any(nexi)) stop("File names determined from ", masterfile, " do not exist: ", f2[nexi])
s <- sub("_pres$", "", sub("^0", "", sub("_"," ", sub("_", ".", f))))
if(lang=="py") s <- sub("_pres$", "", paste0(substr(f,1,1),".",substr(f,2,2)," ", substr(f,4,1e3)))
return(list(i=seq_along(f), name=s, file=f2, master=master, masterfile=masterfile, lang=lang))
}


#' Remove intermediate compilation files for the course slides
#'
#' Delete LaTeX/knitr intermediate files (e.g. `.aux`, `.log`, `.toc`) left
#' over from compiling the course slides, based on the files listed by
#' [slides_files()].
#'
#' @param pdf Logical: also remove `.pdf` files? Default: `TRUE`.
#' @param tex Logical: also remove `.tex` files? Default: `TRUE`.
#' @param f Character vector of file names (without extension handling
#'   applied yet) to clean up; if `NULL` (default), uses the slide and master
#'   files from [slides_files()].
#'
#' @return Character vector of the files that were removed, or a message
#'   string if none were found.
#'
# remove intermediate files:
slides_clean <- function(pdf=TRUE, tex=TRUE, f=NULL){
sf <- slides_files()
if(is.null(f)) f <- c(sf$file, sf$master)
f <- gsub("_pres", "", f, fixed=TRUE)
f <- tools::file_path_sans_ext(f)
# extensions to remove:
e2r <- c(".aux", "-concordance.tex", ".nav", ".out", ".snm", ".synctex.gz",
         ".toc", ".vrb", if(tex) ".tex", ".log", if(pdf) ".pdf")
e2r <- c(e2r, paste0("_pres",e2r))
f2r <- paste0(rep(f, each=length(e2r)), e2r)
masterfiles <- paste0(sf$master, c(if(!tex)c(".tex",".log"),".pdf","_pres.pdf"))
f2r <- f2r[! f2r %in% masterfiles]
f2r <- f2r[file.exists(f2r)]
if(length(f2r)<1) return("Found no files to be removed.")
unlink(f2r)
return(f2r)
}


#' Compile all course slides to PDF
#'
#' Save all open documents, then knit the child `.Rnw` files (and optionally
#' the master file) to `.tex` and compile to PDF with `tools::texi2pdf()`,
#' producing both handout and presentation ("_pres") versions. The compiled
#' master handout PDF is copied into the shared slides folder, tex log
#' warnings are reported, and intermediate files can be cleaned up afterwards.
#'
#' @param children Logical: also knit/compile the individual child files (not
#'   just the master file) to PDF? Default: `FALSE`.
#' @param master Logical: knit/compile the master file (combining all
#'   children) to PDF? Default: `TRUE`.
#' @param cleanup Logical: remove intermediate files via [slides_clean()]
#'   after compiling? Default: `TRUE`.
#'
#' @return Invisibly, the output of [slides_clean()] if `cleanup=TRUE`, else
#'   `NULL`.
#'
#' @export
#' @importFrom tools file_ext file_path_sans_ext texi2pdf
#'
# Compile all slides:
slides_knit <- function(children=FALSE, master=TRUE, cleanup=TRUE){
sf <- slides_files()
rstudioapi::documentSaveAll()
starttime <- Sys.time()

# traceback helper functions:
knit_mes <- function(file)
{
  out <- try(knitr::knit(file, quiet=TRUE), silent=TRUE)
  if(inherits(out, "try-error")) stop("Fails for ", file, " with: ", out)
  out
}
pdf_mes <- function(file)
{
  out <- try(tools::texi2pdf(file), silent=TRUE)
  if(inherits(out, "try-error")) stop("Fails for ", file, " with: ", out)
  out
}

# Children to .tex:
presrnw <- sf$file
berryFunctions::checkFile(presrnw)
if(!all(grepl("_pres", presrnw))) stop("'_pres' must be in filename for:",
                                       presrnw[!grepl("_pres", presrnw)])

message("Creating ",length(presrnw)," .tex-files with knitr::knit, starting ", format(starttime,"%T"))
nc <- if(grepl("Air",Sys.info()["nodename"])) 1 else NULL
prestex <- 	berryFunctions::par_sapply(presrnw, knit_mes, pb=FALSE, nc=nc)
if(children){
handtex <- sapply(prestex, function(f){
  r <- readLines(f)
  h <- sub("]{beamer}", ", handout]{beamer}", r, fixed=TRUE)
  hf <- sub("_pres", "", f)
  writeLines(h, hf) # handout version per child file
  return(hf)
}, USE.NAMES=FALSE)

# Children to .pdf:
message("Running tools::texi2pdf on ",length(presrnw)*2," child .tex-files in parallel.  ", format(Sys.time(),"%T"))
berryFunctions::par_sapply(c(prestex, handtex), pdf_mes)
}


# Master to .tex:
if(master){
# browser()
sapply(prestex, function(f){
  berryFunctions::checkFile(f)
  out <- try({
  r <- readLines(f)
  r <- r[!grepl("^\\\\section\\{", r)] # Remove section{} line from each subsection
  r <- sub("\\input{z_titelfolie}", "", r, fixed=TRUE) # remove titleslide from each subsection
  writeLines(r, f)
  }, silent=TRUE)
  if(inherits(out, "try-error")) stop("Removing TitleSlide fails for ", f, " with: ", out, ". Just try again.")
  out
  }, USE.NAMES=FALSE)

ms_htex <- knitr::knit(sf$masterfile, quiet=TRUE)
ms_ptex <- sub(".tex", "_pres.tex", ms_htex, fixed=TRUE)
r <- readLines(ms_htex)
if(!any(grepl("handout]{beamer}", r, fixed=TRUE))) stop(sf$masterfile, " must contain 'handout]{beamer}'.")
r <- sub("handout]{beamer}", "]{beamer}", r, fixed=TRUE)
writeLines(r, ms_ptex)
# Master to .pdf:
message("Running tools::texi2pdf on 2 master .tex-files in parallel.  ", format(Sys.time(),"%T"))
berryFunctions::par_sapply(c(ms_htex, ms_ptex), pdf_mes)
# Tex log warnings, if any:
knitPres::texlog_warnings(ms_htex)
# Copy handout master pdf (not the _pres one) into the dropbox folder with permanent sharing link
master_pdf <- sub(".Rnw", ".pdf", sf$masterfile)
pdf_dir <- file.path(dirname(getwd()), "fp_slides_pdf")
# Overwrite contents (not rename), so it works while the pdf is open in a viewer:
if(file.copy(master_pdf, file.path(pdf_dir, master_pdf), overwrite=TRUE)) unlink(master_pdf) else
  warning("Could not copy ", master_pdf, " to ", pdf_dir)
# Open PDF file (the shared copy):
berryFunctions::openFile(file.path(pdf_dir, master_pdf))
}

# Finishing up:
if(cleanup) output <- slides_clean() else output <- NULL

messtime <- function(diff) paste0(format(unclass(diff), digits=2), " ", attr(diff, "units"))
message("Total time: ", messtime(Sys.time()-starttime))
return(invisible(output))
}


#' Compile each lesson slide file individually to find compilation failures
#'
#' Knit and compile each individual lesson `.Rnw` file (as listed by
#' [slides_files()]) to PDF in parallel, in order to diagnose which files
#' fail to compile, without needing to compile the full master file.
#'
#' @param cleanup Logical: remove intermediate files via [slides_clean()]
#'   after compiling? Default: `TRUE`.
#'
#' @return Invisibly, a character vector (named by source file) with the
#'   error message for each file that failed, or `""` for files that compiled
#'   successfully. A warning lists the files that failed.
#'
# compile all individual lessons to find which files fail:
slides_diagnostic_knit <- function(cleanup=TRUE){
sf <- slides_files()$file
berryFunctions::checkFile(sf)
rstudioapi::documentSaveAll()
starttime <- Sys.time()
compile_slides <- function(file)
{
  out <- try(knitr::knit(file, quiet=TRUE), silent=TRUE)
  if(inherits(out, "try-error")) return(out)
  out <- try(tools::texi2pdf(out), silent=TRUE)
  if(inherits(out, "try-error")) return(attr(out,"condition")$message)
  return("")
}
message("Compiling ",length(sf)," .tex-files in parallel with knitr::knit and tools::texi2pdf, starting ", format(starttime,"%T"))
outcome <-	berryFunctions::par_sapply(sf, compile_slides)
nfailed <- sum(nchar(outcome)>0)

warning("Fails for ", nfailed, " file(s):\n",
        paste(sf[nchar(outcome)>0], collapse="\n"),
        "\nwith:\n", paste(outcome[nchar(outcome)>0], collapse="\n------\n"))
if(cleanup) slides_clean()
messtime <- function(diff) paste0(format(unclass(diff), digits=2), " ", attr(diff, "units"))
message("Total time: ", messtime(Sys.time()-starttime))
return(invisible(outcome))
}


#' Remove (python) knitr cache files for the current chapter
#'
#' Remove cached chunk files in the `cache/` folder belonging to the current
#' chapter. If `prefix` is not given, it is inferred from the chunk label
#' prefix of the second chunk (after the setup chunk) in the currently open
#' `.Rnw` document in RStudio.
#'
#' @param prefix Character string: chunk label prefix identifying which cache
#'   files to remove. If `NULL` (default), inferred from the currently open
#'   `.Rnw` document via `rstudioapi::documentPath()`.
#'
#' @return Invisibly `NULL` (called for its side effect of deleting files); or
#'   a message string if no matching cache files are found.
#'
#' @export
# remove (python) cache files for current chapter:
remcache <- function(prefix=NULL)
{
if(is.null(prefix))
  {
  f <- rstudioapi::documentPath()
  ext <- tools::file_ext(f)
  if(ext!="Rnw") stop("Must be .Rnw file, not '.", ext, "': ", f)
  # f <- basename(f) ;  sub("^\\d*", "", f)
  r <- readLines(f)
  r <- grep("^<<", r, value=TRUE)[2] # exclude setup chunk
  prefix <- strsplit(sub("<<", "", r), "_")[[1]][1]
  }
berryFunctions::checkFile("cache")
f <- dir("cache", pattern=prefix)
f <- f[startsWith(f, prefix)]
if(length(f)<1) return(paste0("No cache files starting with ", prefix))
f2 <- sub(paste0(prefix,"_"), "", f)
f2 <- strsplit(f2, "_")
f2 <- sapply(f2, function(x) paste(x[-length(x)], collapse="_"))
f2 <- unique(f2)
message("removing cache for ",length(f2)," chunks starting with '", prefix, "':\n", toString(f2))
unlink(paste0("cache/",f))
}
