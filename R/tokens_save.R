#' Save or load tokens_xptr objects directly
#' @param x a [tokens_xptr] object.
#' @param compress passed to [base::saveRDS].
#' @export
tokens_save <- function(x, file, compress = TRUE) {
    v <- cpp_to_raw(x)
    attributes(v) <- attributes(x)
    saveRDS(v, file = file, compress = compress)
}

#' @export
tokens_load <- function(file) {
    v <- readRDS(file)
    x <- cpp_from_raw(v)
    attributes(x) <- attributes(v)
    return(x)
}

#' @export
tokens_save2 <- function(x, file, compress = TRUE) {
    dir <- tempdir()
    a <- file.path(dir, "attributes")
    b <- file.path(dir, "data")
    
    saveRDS(attributes(x), a, compress = FALSE)
    cpp_to_disk(x, b)
    utils::tar(tarfile = file, files = c(a, b), compression = "gzip")
}

#' @export
tokens_load2 <- function(file) {
    dir <- tempdir()
    a <- file.path(dir, "attributes")
    b <- file.path(dir, "data")
    
    utils::untar(file, exdir = dir)
    x <- cpp_from_disk(b)
    attributes(x) <- readRDS(a)
    return(x)
}

