#' Extract tokens around matched patterns as documents
#' 
#' Match patterns in the same way as [kwic()] and extract their contexts as text
#' segments, with one document for each match.
#' @param x a [tokens] or [tokens_xptr] object
#' @param window the number of tokens to extract on each side of the matched
#'   tokens
#' @param index an [index] object to specify the matches; ignored with a warning
#'   if `pattern` is also provided
#' @inheritParams kwic
#' @inheritParams messages
#' @return An object of the same type as `x`, with the contexts of matched
#'   patterns as documents. The document variables of the original documents are
#'   copied to each context, and two document variables are added: `pattern`,
#'   the pattern that was matched, and `match`, the matched tokens. Existing
#'   document variables with these names are overwritten.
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
    
    check_dots(...)
    
    window <- check_integer(window, 1, 1, 0)
    valuetype <- match.arg(valuetype)
    case_insensitive <- check_logical(case_insensitive)
    
    if (is.null(pattern) && is.null(index))
        stop("Either pattern or index must be provided\n", call. = FALSE)
    if (!is.null(pattern)) {
        if (!is.null(index))
            warning("index is ignored when pattern is provided", call. = FALSE)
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
