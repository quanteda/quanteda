# concatenator functions --------------

#' Return the concatenator character from an object
#'
#' Get the concatenator character from a [tokens] object.
#' @param x a [tokens] object
#' @returns a character of length 1
#' @details The concatenator character is a special delimiter used to link
#' separate tokens in multi-token phrases.  It is embedded in the meta-data of
#' tokens objects and used in downstream operations, such as [tokens_compound()]
#' or [tokens_lookup()].  It can be extracted using [concat()] and set using
#' `tokens(x, concatenator = ...)` when `x` is a tokens object.
#'
#' The default `_` is recommended since it will not be removed during normal
#' cleaning and tokenization (while nearly all other punctuation characters, at
#' least those in the Unicode punctuation class `[P]` will be removed).
#' @export
#' @examples
#' toks <- tokens(data_corpus_inaugural[1:5])
#' concat(toks)
#'
#' @export
concat <- function(x) {
    UseMethod("concat")
}

#' @export
concat.default <- function(x) {
    check_class(class(x), "concat")
}

#' @export
concat.tokens <- function(x) {
    get_concatenator(x)
}

#' @export
concat.dfm <- function(x) {
    get_concatenator(x)
}

#' @export
concat.fcm <- function(x) {
    get_concatenator(x)
}

#' @rdname concat
#' @export
concatenator <- function(x) {
    UseMethod("concatenator")
}

#' @export
concatenator.default <- function(x) {
    check_class(class(x), "concatenator")
}

#' @export
concatenator.tokens <- concat.tokens

#' @export
concatenator.dfm <- concat.dfm

#' @export
concatenator.fcm <- concat.fcm
