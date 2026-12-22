#' @rdname dfm_select
#' @export
#' @examples 
#' toks <- tokens(c("this contains lots of stopwords",
#'                  "no if, and, or but about it: lots"),
#'                remove_punct = TRUE)
#' fcmat <- fcm(toks)
#' fcmat
#' fcm_remove(fcmat, stopwords("english"))
fcm_select <- function(x, pattern = NULL, selection = c("keep", "remove"), 
                       valuetype = c("glob", "regex", "fixed"),
                       case_insensitive = TRUE,
                       verbose = quanteda_options("verbose"), ...) {
    UseMethod("fcm_select")
}

#' @export
fcm_select.default <- function(x, pattern = NULL, 
                               selection = c("keep", "remove"), 
                               valuetype = c("glob", "regex", "fixed"),
                               case_insensitive = TRUE,
                               verbose = quanteda_options("verbose"), ...) {
    check_class(class(x), "fcm_select")
}

#' @export
fcm_select.fcm <- function(x, pattern = NULL, 
                           selection = c("keep", "remove"), 
                           valuetype = c("glob", "regex", "fixed"),
                           case_insensitive = TRUE,
                           verbose = quanteda_options("verbose"), ...) {
    
    x <- as.fcm(x)
    selection <- match.arg(selection)
    valuetype <- match.arg(valuetype)
    verbose <- check_logical(verbose)
    
    attrs <- attributes(x)
    concat <- concat(x)
    id_row <- select_id(selection, pattern, rownames(x), valuetype, case_insensitive,
                        concat, ...)
    id_col <- select_id(selection, pattern, colnames(x), valuetype, case_insensitive,
                        concat, ...)
    result <- rebuild_fcm(x[id_row, id_col], attrs)
    if (verbose)
        message_fcm(ifelse(selection == "keep", "fcm_keep()", "fcm_remove()"),
                    stats_fcm(result))
    return(result)
}

#' @rdname dfm_select
#' @export
fcm_remove <- function(x, ...) {
    if ("selection" %in% names(list(...)))
        stop("fcm_keep cannot include selection argument")
    fcm_select(x, selection = "remove", ...)
}

#' @rdname dfm_select
#' @export
fcm_keep <- function(x, ...) {
    if ("selection" %in% names(list(...)))
        stop("fcm_keep cannot include selection argument")
    fcm_select(x, ..., selection = "keep")
}
