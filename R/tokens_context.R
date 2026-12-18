#' Extract tokens around matched patters as documents
#' 
#' Match patterns in the same way as [kwic] and extract their contexts as text 
#' segments. Matched tokens are saved in the `match` document variable.
#' @inheritParams kwic
#' @inheritParams messages
#' @return a [tokens] object with contexts of matched patterns as documents.
#' @keywords tokens
#' @export
#' @examples
#' toks <- tokens(data_corpus_inaugural[1:8])
#' cont <- tokens_context(toks, pattern = "secure*", valuetype = "glob", window = 3)
#' docvars(cont, "match")
tokens_context <- function(x, pattern = NULL, window = 5,
                           valuetype = c("glob", "regex", "fixed"),
                           case_insensitive = TRUE,
                           index = NULL,
                           verbose = quanteda_options("verbose"),
                           ...) {
    UseMethod("tokens_context")
}

#' @export
tokens_context.default <- function(x, ...) {
    check_class(class(x), "tokens_context")
}

#' @export
tokens_context.tokens_xptr <- function(x, pattern = NULL, window = 5,
                                       valuetype = c("glob", "regex", "fixed"),
                                       case_insensitive = TRUE,
                                       index = NULL,
                                       verbose = quanteda_options("verbose"),
                                       ...) {
    
    window <- check_integer(window, 1, 1, 0)
    valuetype <- match.arg(valuetype)
    case_insensitive <- check_logical(case_insensitive)
    
    if (is.null(pattern) && is.null(index))
        stop("Either pattten or index must be provided\n", call. = FALSE)
    if (!is.null(pattern)) {
        index <- index(x, pattern = pattern, valuetype = valuetype,
                       case_insensitive = case_insensitive)
    } else if (!is.null(index)) {
        if (!is.index(index))
            stop("Invalid index object\n", call. = FALSE)
    }
    
    attrs <- attributes(x)
    index$document <- match(index$docname, docnames(x))
    index <- subset(index, !is.na(index$document))
    result <- cpp_tokens_context(x, index$document, index$from, index$to, window, get_threads())
    field_object(attrs, "unit") <- "segments"
    attrs[["docvars"]] <- reshape_docvars(attrs[["docvars"]], 
                                          attr(result, "index"),
                                          drop_docid = FALSE)
    attrs[["docvars"]]$pattern <- index$pattern
    m <- attr(result, "matches")
    attrs[["docvars"]]$match <- replace(m, !nzchar(m), NA_character_)
    
    result <- rebuild_tokens(result, attrs)
    if (verbose)
        message_tokens("tokens_context()", stats_tokens(result))
    return(result)
}

#' @export
tokens_context.tokens <- function(x, ...) {
    as.tokens(tokens_context(as.tokens_xptr(x), ...))
}
