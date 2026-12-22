#' Resolve a working-directory path relative to the user's Dropbox
#'
#' Construct a path under the local Dropbox folder, trying `C:/Dropbox/`
#' first and falling back to `~/Dropbox/` (e.g. on a work Macbook). `"k"` and
#' `"c"` are shorthand for two commonly used subfolders.
#'
#' @param path Character string: path relative to the Dropbox folder, or one
#'   of the shorthands `"k"` (-> `"R/kurs"`) or `"c"` (-> `"Rpack/codeoceanR"`).
#'
#' @return The resolved path as a character string. Errors (via
#'   `berryFunctions::checkFile()`) if the path does not exist.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' wd("k")
#' }
wd <- function(path){
if(path=="k") path <- "R/kurs"
if(path=="c") path <- "Rpack/codeoceanR"
db <- "C:/Dropbox/"
if(!file.exists(db)) db <- gsub("C:", "~", db) # work Macbook path change
out <- paste0(db, path)
berryFunctions::checkFile(out)
return(out)
}
