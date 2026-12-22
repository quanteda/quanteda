#' Base method extensions for tokens objects
#'
#' Extensions of base R functions for tokens objects.
#' @name tokens-class
#' @param x a tokens object
#' @keywords internal tokens
NULL

#' @rdname as.tokens
#' @return `as.list` converts a [tokens] object to a list of tokens as characters.
#'   [tokens] object.
#' @method as.list tokens
#' @export
as.list.tokens <- function(x, ...) {
    types <- c("", get_types(x))
    result <- lapply(unclass(x), function(y) types[y + 1]) # shift index to show padding
    attributes(result) <- NULL
    names(result) <- names(x)
    return(result)
}

#' @rdname as.tokens
#' @param use.names logical; if `TRUE`, name the elements of the result using
#'   the [docnames] of `x`.
#' @param concatenator for `as.character()`, the character used to join the
#'   tokens within each document.  Defaults to the concatenator of `x`; see
#'   [concat()].
#' @return `as.character` converts a [tokens] object to a character vector with
#'   one element per document, formed by joining the tokens of each document
#'   with `concatenator`.  Documents without tokens become empty strings, and
#'   an object with no documents returns `character()`.  Joining tokens does not
#'   restore the whitespace or the placement of punctuation in the original
#'   text.
#'
#'   Before quanteda 4.6, `as.character()` returned a single vector of all
#'   tokens across documents.  Use `unlist(x, use.names = FALSE)` to obtain
#'   that result.
#' @method as.character tokens
#' @export
as.character.tokens <- function(x, use.names = TRUE, concatenator = concat(x), ...) {
    x <- as.tokens(x)
    use.names <- check_logical(use.names)
    concatenator <- check_character(concatenator)
    if (ndoc(x) == 0)
        return(character())
    result <- vapply(as.list(x), paste0, character(1), collapse = concatenator)
    if (!use.names)
        names(result) <- NULL
    return(result)
}

#' @rdname as.tokens
#' @export
#' @return `is.tokens` returns `TRUE` if the object is of class
#'   tokens, `FALSE` otherwise.
is.tokens <- function(x) "tokens" %in% class(x)

#' @rdname as.tokens
#' @param length optional integer specifying the maximum length (number of
#'   positions) for the tensor. If `NULL` (default), the length is
#'   inferred from the maximum token position across all documents.
#' @param extract indices for documents to be extracted from `x`.
#' @param ... additional arguments passed to [torch::torch_tensor].
#' @return `as.tensor` returns a tensor from a [tokens] object,
#'   compatible with the \pkg{torch} package. Each document is represented as a
#'   row, and token positions as columns. The integer token IDs in the resulting
#'   tensor are shifted by one to comply with 1-based indexing in R.
#' @export
#' @examples
#' \dontrun{
#' library(torch)
#' toks <- tokens(c(doc1 = "a b c d e f g",
#'                  doc2 = "a b c g",
#'                  doc3 = ""))
#' as.tensor(toks)
#' }
as.tensor <- function(x, ...) {
    UseMethod("as.tensor")
}

#' @rdname as.tokens
#' @method as.tensor tokens
#' @export
as.tensor.tokens <- function(x, length = NULL, extract = NULL, ...) {

    if (!requireNamespace("torch", quietly = TRUE)) {
        stop("Package 'torch' is required for as.tensor(). ",
             "Install it with install.packages('torch').",
             call. = FALSE)
    }
    result <- as.matrix(x, length, extract = extract, drop = FALSE)
    torch::torch_tensor(result + 1L, ...)
}

#' @rdname as.tokens
#' @param drop if `TRUE` returns a vector instead of a matrix with only one row.
#' @method as.matrix tokens
#' @export
as.matrix.tokens <- function(x, length = NULL, extract = NULL, drop = TRUE, ...) {

    length <- check_integer(length, min = 1, allow_null = TRUE)
    extract <- check_integer(extract, min = 1, max = ndoc(x), max_len = Inf,
                             allow_null = TRUE)
    drop <- check_logical(drop)

    if (!is.tokens_xptr(x))
        x <- as.tokens_xptr(x)
    if (is.null(extract))
        extract <- seq_len(ndoc(x))
    if (is.null(length))
        length <- max(c(ntoken(x), 0))
    result <- cpp_as_matrix(x, length, extract_ = extract)
    if (drop && nrow(result) == 1) {
        result <- drop(result)
    } else {
        rownames(result) <- docnames(x)[extract]
    }
    return(result)
}

# extension of generics for tokens -----------

#' @rdname tokens-class
#' @return `unlist` returns a simple vector of characters from a
#'   [tokens] object.
#' @param recursive a required argument for [unlist] but inapplicable to
#'   [tokens] objects.
#' @method unlist tokens
#' @keywords internal
#' @export
unlist.tokens <- function(x, recursive = FALSE, use.names = TRUE) {
    unlist(as.list(x), use.names = use.names)
}

#' @rdname print-methods
#' @method print tokens
#' @param max_ntoken max number of tokens to print; default is from the
#'   `print_tokens_max_ntoken` setting of [quanteda_options()].
#' @export
print.tokens <- function(x, max_ndoc = quanteda_options("print_tokens_max_ndoc"),
                         max_ntoken = quanteda_options("print_tokens_max_ntoken"),
                         show_summary = quanteda_options("print_tokens_summary"),
                         ...) {

    max_ndoc <- check_integer(max_ndoc, min = -1)
    max_ntoken <- check_integer(max_ntoken, min = -1)
    show_summary <- check_logical(show_summary)

    ndoc <- ndoc(x)
    if (max_ndoc < 0)
        max_ndoc <- ndoc(x)

    if (show_summary) {
        summary_tokens(x)
    }

    if (max_ndoc > 0 && ndoc(x) > 0) {
        x <- head(as.tokens(x), max_ndoc)
        label <- paste0(names(x), " :")
        types <- c("", get_types(x))
        len <- lengths(x)
        if (max_ntoken < 0)
            max_ntoken <- max(len)
        # shift index to show padding
        x <- lapply(unclass(x), function(y) types[head(y, max_ntoken) + 1])
        for (i in seq_along(label)) {
            wrap(label[i])
            print(x[[i]], ...)
            if (len[i] > max_ntoken)
                wrap(msg("[ ... and %s more ]", len[i] - max_ntoken))
            cat("\n")
        }
        ndoc_rem <- ndoc - max_ndoc
        if (ndoc_rem > 0)
            wrap(msg("[ reached max_ndoc ... %s more %s ]",
                     ndoc_rem, inflect("document", ndoc_rem)))
    }
}


#' @rdname tokens-class
#' @method [ tokens
#' @param i document names or indices for documents to extract.
#' @param drop_docid if `TRUE`, `docid` for documents are removed as the result
#'   of extraction.
#' @export
#' @examples
#' toks <- tokens(c(d1 = "one two three", d2 = "four five six", d3 = "seven eight"))
#' str(toks)
#' toks[c(1,3)]
"[.tokens" <- function(x, i, drop_docid = TRUE) {

    if (missing(i)) return(x)
    x <- as.tokens(x)
    attrs <- attributes(x)

    index <- seq_along(docnames(x))
    names(index) <- docnames(x)
    index <- index[i]
    if (any(is.na(index)))
        stop("Subscript out of bounds")

    build_tokens(
        unclass(x)[index],
        attrs[["types"]],
        docvars = reshape_docvars(attrs[["docvars"]], index, drop_docid = drop_docid),
        meta = attrs[["meta"]],
        class = attrs[["class"]]
    )
}

#' @rdname tokens-class
#' @method [[ tokens
#' @export
#' @noRd
#' @examples
#' toks <- tokens(c(d1 = "one two three", d2 = "four five six", d3 = "seven eight"))
#' str(toks)
#' toks[[2]]
"[[.tokens" <- function(x, i) {
    unlist_character(as.list(x[head(i, 1)]), use.names = FALSE)
}

#' @method "[<-" tokens
#' @export
#' @noRd
"[<-.tokens" <- function(x, i, value) {
    stop("assignment to tokens objects is not allowed", call. = FALSE)
}

#' @method "[[<-" tokens
#' @export
#' @noRd
"[[<-.tokens" <- function(x, i, value) {
    stop("assignment to tokens objects is not allowed", call. = FALSE)
}

#' @method lengths tokens
#' @noRd
#' @export
lengths.tokens <- function(x, use.names = TRUE) {
    NextMethod()
}

#' @rdname tokens-class
#' @param t1 tokens one to be added
#' @param t2 tokens two to be added
#' @return `c(...)` and `+` return a tokens object whose documents
#'   have been added as a single sequence of documents.
#' @examples
#' # combining tokens
#' toks1 <- tokens(c(doc1 = "a b c d e", doc2 = "f g h"))
#' toks2 <- tokens(c(doc3 = "1 2 3"))
#' toks1 + toks2
#' c(toks1, toks2)
#'
#' @export
`+.tokens` <- function(t1, t2) {
    # NOTE: consider deprecating
    c(t1, t2)
}

#' @rdname tokens-class
#' @export
c.tokens_xptr <- function(...) {

    x <- list(...)

    if (!all(unlist(lapply(x, is.tokens_xptr))))
        stop("Cannot combine different types of objects", call. = FALSE)

    if (any(duplicated(unlist(lapply(x, docnames)))))
        stop("Cannot combine tokens with duplicated document names", call. = FALSE)

    docvars <- lapply(x, function(x) get_docvars(x, user = TRUE, system = TRUE))
    attrs <- lapply(x, attributes)
    what <- unlist(lapply(attrs, field_object, "what"))
    conct <- unlist(lapply(attrs, field_object, "concatenator"))

    if (length(unique(what))> 1)
        stop("Cannot combine tokens in different tokenization units", call. = FALSE)
    if (length(unique(conct))> 1)
        stop("Cannot combine tokens with different concatenators", call. = FALSE)

    ngram <- unlist(lapply(attrs, field_object, "ngram"))
    skip <- unlist(lapply(attrs, field_object, "skip"))

    temp <- combine_tokens(...)
    temp <- cpp_recompile(temp)

    build_tokens(
        temp, types = NULL,
        what = field_object(attrs[[1]], "what"),
        tokenizer = field_object(attrs[[1]], "tokenizer"),
        ngram = sort(unique(ngram)),
        skip = sort(unique(skip)),
        concatenator = field_object(attrs[[1]], "concatenator"),
        docvars = do.call(combine_docvars, docvars),
        class = attrs[[1]][["class"]]
    )
}

#' @rdname tokens-class
#' @export
c.tokens <- function(...) {

    x <- list(...)

    if (!all(unlist(lapply(x, is.tokens))))
        stop("Cannot combine different types of objects", call. = FALSE)

    as.tokens(do.call(c, lapply(x, as.tokens_xptr)))
}

combine_tokens <- function(...) {
    x <- list(...)
    result <- cpp_xptr()
    for (i in seq_along(x))
        result <- cpp_tokens_combine(result, x[[i]], get_threads())
    return(result)
}

combine_docvars <- function(...) {
    x <- list(...)
    result <- data.frame()
    for (i in seq_along(x))
        result <- rbind_fill(result, x[[i]])
    return(result)
}

get_concatenator <- function(x) {
    attr(x, "meta")$object$concatenator
}

"set_concatenator<-" <- function(x, value) {
    if (!is.character(value) || length(value) != 1L)
        stop("concatenator value must be a single character")
    attr(x, "meta")$object$concatenator <- value
    return(x)
}
