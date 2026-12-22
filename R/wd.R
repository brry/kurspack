wd <- function(path){
if(path=="k") path <- "R/kurs"
if(path=="c") path <- "Rpack/codeoceanR"
db <- "C:/Dropbox/"
if(!file.exists(db)) db <- gsub("C:", "~", db) # work Macbook path change
out <- paste0(db, path)
berryFunctions::checkFile(out)
return(out)
}
