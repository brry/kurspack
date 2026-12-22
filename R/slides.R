# Compile all files at once
# Berry Boessenkool, 2021

Sys.setenv(OBJC_DISABLE_INITIALIZE_FORK_SAFETY = "YES")
# https://claude.ai/share/899142f7-2639-40b6-aa74-c16586b74be0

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
