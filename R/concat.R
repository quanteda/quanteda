# concatenator functions --------------

#' Return the concatenator character from an object
#'
#' Get the character used to join tokens in multi-word expressions.
#' @param x a [tokens], [dfm] or [fcm] object
#' @returns a character vector of length one
#' @details The concatenator is stored in the object's metadata. For example,
#'   with the default concatenator `_`, the dictionary entry `"New York"`
#'   matches the feature `"New_York"` in [dfm_select()] and [fcm_select()].
#'   Set the concatenator when creating tokens with [tokens()] or [as.tokens()],
#'   or when converting a matrix with [as.dfm()] or [as.fcm()].
#' @examples
#' toks <- tokens(data_corpus_inaugural[1:5])
#' concat(toks)
#' concat(dfm(toks))
#' concat(fcm(toks))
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
