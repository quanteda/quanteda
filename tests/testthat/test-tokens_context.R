test_that("tokens_context() extracts the keyword and its window", {
    toks <- tokens(paste(LETTERS, collapse = " "))
    expect_identical(
        as.list(tokens_context(toks, "D", window = 2)),
        list(text1 = c("B", "C", "D", "E", "F"))
    )
    expect_identical(
        as.list(tokens_context(toks, "D", window = 0)),
        list(text1 = "D")
    )
    expect_identical(
        as.list(tokens_context(toks, "D")),
        list(text1 = LETTERS[1:9])
    )
})

test_that("tokens_context() truncates windows at the document boundaries", {
    toks <- tokens(paste(LETTERS, collapse = " "))
    expect_identical(
        as.list(tokens_context(toks, "A", window = 2)),
        list(text1 = c("A", "B", "C"))
    )
    expect_identical(
        as.list(tokens_context(toks, "Z", window = 2)),
        list(text1 = c("X", "Y", "Z"))
    )
    # window larger than the document
    expect_identical(
        as.list(tokens_context(toks, "M", window = 100)),
        list(text1 = LETTERS)
    )
})

test_that("tokens_context() returns one segment per match", {
    toks <- tokens("A B C D E F G D H")
    ctx <- tokens_context(toks, c("D", "E"), window = 1)
    expect_identical(
        as.list(ctx),
        list(text1.1 = c("C", "D", "E"), 
             text1.2 = c("D", "E", "F"), 
             text1.3 = c("G", "D", "H"))
    )
    expect_equal(ndoc(ctx), 3)
    expect_equal(
        docvars(ctx, "pattern"),
        factor(c("D", "E", "D"), levels = c("D", "E"))
    )
    expect_equal(
        docvars(ctx, "match"),
        c("D", "E", "D")
    )
    
    # multiple matches in the same document, one at the end
    ctx2 <- tokens_context(tokens("what does the fox say fox"), "fox", window = 2)
    expect_identical(
        as.list(ctx2),
        list(text1.1 = c("does", "the", "fox", "say", "fox"), 
             text1.2 = c("fox", "say", "fox"))
    )
    expect_equal(
        docvars(ctx2, "pattern"),
        factor(c("fox", "fox"), levels = "fox")
    )
    expect_equal(
        docvars(ctx2, "match"),
        c("fox", "fox")
    )
})

test_that("tokens_context() works with multiple documents", {
    toks <- tokens(c(doc1 = "a b c d e", doc2 = "x y z", doc3 = "c c"))
    ctx <- tokens_context(toks, "c", window = 1)
    expect_identical(
        as.list(ctx),
        list(doc1.1 = c("b", "c", "d"), 
             doc3.1 = c("c", "c"), 
             doc3.2 = c("c", "c"))
    )
    expect_equal(ndoc(ctx), 3)
    expect_equal(ndoc(tokens_context(toks, "nomatch")), 0)
})

test_that("tokens_context() works with phrases", {
    toks <- tokens(c(doc1 = "a a a b c d d d", doc2 = "a b c d e"))
    ctx <- tokens_context(toks, phrase("b c"), window = 2)
    expect_identical(
        as.list(ctx),
        list(doc1 = c("a", "a", "b", "c", "d", "d"), 
             doc2 = c("a", "b", "c", "d", "e"))
    )
    expect_equal(
        docvars(ctx, "pattern"),
        factor(c("b c", "b c"), levels = "b c")
    )
    expect_equal(
        docvars(ctx, "match"),
        c("b c", "b c")
    )
})

test_that("tokens_context() works with valuetype and case_insensitive", {
    toks <- tokens("Security secured securing security other")
    expect_equivalent(
        lengths(as.list(tokens_context(toks, "secur*", window = 0))),
        c(text1 = 1L, text1 = 1L, text1 = 1L, text1 = 1L)
    )
    expect_equal(
        ndoc(tokens_context(toks, "secur*", window = 0, case_insensitive = FALSE)),
        3
    )
    expect_equal(
        ndoc(tokens_context(toks, "^secur", window = 0, valuetype = "regex")),
        4
    )
    expect_equal(
        ndoc(tokens_context(toks, "security", window = 0, valuetype = "fixed")),
        2
    )
})

test_that("tokens_context() works with index", {
    toks <- tokens(data_corpus_inaugural[1:5])
    idx <- index(toks, "security")
    expect_identical(
        as.list(tokens_context(toks, index = idx)),
        as.list(tokens_context(toks, pattern = "security"))
    )
    expect_equal(ndoc(tokens_context(toks, index = idx[0, ])), 0)

    expect_error(tokens_context(toks),
                 "Either pattern or index must be provided")
    expect_warning(
        ctx <- tokens_context(toks, pattern = "security", index = index(toks, "the")),
        "index is ignored when pattern is provided"
    )
    expect_identical(as.list(ctx), as.list(tokens_context(toks, pattern = "security")))
    expect_error(tokens_context(toks, index = data.frame(1:5)),
                 "Invalid index object")
})

test_that("tokens_context() keeps padding", {
    toks <- tokens("what does the fox say cat") |>
        tokens_remove(c("what", "the"), padding = TRUE)
    expect_identical(
        as.list(tokens_context(toks, "fox", window = 2)),
        list(text1 = c("does", "", "fox", "say", "cat"))
    )
    expect_equal(
        ndoc(tokens_context(tokens_remove(toks, "*", padding = TRUE), "fox")),
        0
    )
})

test_that("tokens_context() preserves types and docvars", {
    toks <- tokens(corpus(c(d1 = "a b c", d2 = "b c d"),
                          docvars = data.frame(grp = c("x", "y"))))
    ctx <- tokens_context(toks, "c", window = 1)
    expect_true(is.tokens(ctx))
    expect_identical(docvars(ctx, "grp"), c("x", "y"))
    expect_identical(ntoken(ctx), c(d1 = 2L, d2 = 3L))
})

test_that("tokens_context() gives the same result for tokens and tokens_xptr", {
    toks <- tokens(data_corpus_inaugural[1:5])
    xtoks <- as.tokens_xptr(toks)
    expect_identical(
        as.list(tokens_context(toks, "secur*", window = 3)),
        as.list(tokens_context(xtoks, "secur*", window = 3))
    )
})

test_that("tokens_context() does not modify the input", {
    toks <- tokens(c(d1 = "a b c d", d2 = "e f g"))
    xtoks <- as.tokens_xptr(toks)
    tokens_context(xtoks, "b", window = 1)
    expect_identical(as.list(xtoks), as.list(toks))
})

test_that("tokens_context() handles empty documents and invalid arguments", {
    toks <- tokens(c(d1 = "", d2 = "a b c"))
    expect_identical(
        as.list(tokens_context(toks, "b", window = 1)),
        list(d2 = c("a", "b", "c"))
    )
    expect_error(tokens_context(toks, "b", window = -1))
    expect_error(tokens_context(toks, "b", window = "a"))
    expect_error(tokens_context(dfm(toks), "b"))
})

test_that("tokens_context() warns about unused arguments", {
    toks <- tokens(c(d1 = "a b c d e"))
    expect_warning(
        tokens_context(toks, "c", windw = 1),
        "windw argument is not used"
    )
    expect_warning(
        tokens_context(as.tokens_xptr(toks), "c", windw = 1),
        "windw argument is not used"
    )
})

test_that("tokens_context() and tokens_segment() drop internal attributes", {
    toks <- tokens(c(d1 = "a b c d e", d2 = "c x c"))
    nms <- c("padding", "docvars", "meta", "class")
    expect_setequal(
        names(attributes(tokens_context(as.tokens_xptr(toks), "c", window = 1))),
        nms
    )
    expect_setequal(
        names(attributes(tokens_segment(as.tokens_xptr(toks), "c"))),
        nms
    )
})
