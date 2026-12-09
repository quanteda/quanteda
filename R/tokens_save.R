#' Save or load tokens_xptr objects directly
#' @param x a [tokens_xptr] object.
#' @param compress passed to [base::saveRDS].
#' @export
tokens_save <- function(x, file, compress = TRUE) {
    y <- list(attr = attributes(x), 
              data = cpp_to_raw(x))
    saveRDS(y, file = file, compress = compress)
}

#' @export
tokens_load <- function(file) {
    y <- readRDS(file)
    x <- cpp_from_raw(y$data)
    attributes(x) <- y$attributes
    return(x)
}

