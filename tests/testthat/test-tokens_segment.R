test_that("tokens_segment works for sentences", {
    txt <- c(d1 = "Sentence one.  Second sentence is this one!\n
                   Here is the third sentence.",
             d2 = "Only sentence of doc2?  No there is another.")

    corp <- corpus(txt, docvars = data.frame(title = factor(c("doc1", "doc2"))))
    toks <- tokens(corp)
    toks_sent <- tokens_segment(toks, "\\p{Sterm}", valuetype = "regex", pattern_position = "after")

    expect_equal(ndoc(toks_sent), 5)

    expect_equal(as.list(toks_sent)[4],
                 list(d2.1 = c("Only", "sentence", "of", "doc2", "?")))
    expect_equal(docvars(toks_sent, "title"),
                 as.factor(c("doc1", "doc1", "doc1", "doc2", "doc2")))
    
    expect_message(
        tokens_segment(toks, "\\p{Sterm}", valuetype = "regex", pattern_position = "after",
                       verbose = TRUE),
        "Returning tokens of .* documents \\(.* tokens, .* types\\) from tokens_segment\\(\\)"
    )

})


test_that("tokens_segment works for delimiter", {
    txt <- c(d1 = "Sentence one.  Second sentence is this one!\n
                   Here is the third sentence.",
             d2 = "Only sentence of doc2?  No there is another.")

    corp <- corpus(txt, docvars = data.frame(title = factor(c("doc1", "doc2"))))
    toks <- tokens(corp)
    toks_sent <- tokens_segment(toks, "[.!?]", valuetype = "regex", pattern_position = "after")

    expect_equal(ndoc(toks_sent), 5)

    expect_equal(as.list(toks_sent)[1],
                 list(d1.1 = c("Sentence", "one", ".")))

    expect_equal(as.list(toks_sent)[4],
                 list(d2.1 = c("Only", "sentence", "of", "doc2", "?")))

    expect_equal(docvars(toks_sent, "title"),
                 as.factor(c("doc1", "doc1", "doc1", "doc2", "doc2")))

})

test_that("tokens_segment works for delimiter with extract_pattern = TRUE", {
    txt <- c(d1 = "Sentence one.  Second sentence is this one!\n
                   Here is the third sentence.",
             d2 = "Only sentence of doc2?  No there is another.")

    corp <- corpus(txt, docvars = data.frame(title = factor(c("doc1", "doc2"))))
    toks <- tokens(corp)
    toks_sent <- tokens_segment(toks, "[.!?]", valuetype = "regex",
                                  extract_pattern = TRUE, pattern_position = "after")

    expect_equal(ndoc(toks_sent), 5)

    expect_equal(as.list(toks_sent)[1],
                 list(d1.1 = c("Sentence", "one")))

    expect_equal(as.list(toks_sent)[4],
                 list(d2.1 = c("Only", "sentence", "of", "doc2")))

    expect_equal(docvars(toks_sent, "title"),
                 as.factor(c("doc1", "doc1", "doc1", "doc2", "doc2")))

})

test_that("tokens_segment includes left-over text", {
    txt <- c("This is the main. this is left-over")
    toks <- tokens(txt)
    toks_seg1 <- tokens_segment(toks, "[.!?]", valuetype = "regex",
                                  extract_pattern = FALSE, pattern_position = "after")

    expect_equal(as.list(toks_seg1)[2],
                 list(text1.2 = c("this", "is", "left-over")))

    toks_seg2 <- tokens_segment(toks, "[.!?]", valuetype = "regex",
                                  extract_pattern = FALSE, pattern_position = "after")

    expect_equal(as.list(toks_seg2)[2],
                 list(text1.2 = c("this", "is", "left-over")))


})

test_that("tokens_segment works when removing punctuation match, remove_delimiter tests", {
    toks1 <- tokens(c("This: is a test", "Another test"))
    toks2 <- tokens(c("This is a test", "Another test."))
    toks3 <- tokens(c("This is a test", "Another test"))

    # extract_pattern = TRUE
    expect_equal(
        as.list(tokens_segment(toks1, "^\\p{P}$", valuetype = "regex",
                               extract_pattern = TRUE, pattern_position = "after")),
        list(text1.1 = "This", text1.2 = c("is", "a", "test"), text2.1 = c("Another", "test"))
    )
    expect_equal(
        as.list(tokens_segment(toks2, "^\\p{P}$", valuetype = "regex",
                               extract_pattern = TRUE, pattern_position = "after")),
        list(text1 = c("This", "is", "a", "test"), text2 = c("Another", "test"))
    )
    expect_equal(
        as.list(tokens_segment(toks3, "^\\p{P}$", valuetype = "regex",
                               extract_pattern = TRUE, pattern_position = "after")),
        list(text1 = c("This", "is", "a", "test"), text2 = c("Another", "test"))
    )

    # extract_pattern = FALSE
    expect_equal(
        as.list(tokens_segment(toks1, "^\\p{P}$", valuetype = "regex",
                               extract_pattern = FALSE, pattern_position = "after")),
        list(text1.1 = c("This", ":"), text1.2 = c("is", "a", "test"), text2.1 = c("Another", "test"))
    )
    expect_equal(
        as.list(tokens_segment(toks2, "^\\p{P}$", valuetype = "regex",
                               extract_pattern = FALSE, pattern_position = "after")),
        list(text1 = c("This", "is", "a", "test"), text2 = c("Another", "test", "."))
    )
    expect_silent(as.list(tokens_segment(toks2, "^\\p{P}$", valuetype = "regex",
                                         extract_pattern = FALSE, pattern_position = "after")))
    expect_equal(
        as.list(tokens_segment(toks3,  "^\\p{P}$", valuetype = "regex",
                               extract_pattern = FALSE, pattern_position = "after")),
        list(text1 = c("This", "is", "a", "test"), text2 = c("Another", "test"))
    )
})


test_that("tokens_segment works with tags", {
    corp <- corpus(c(d1 = "__TEST__ One two __TEST2__ Three",
                     d2 = "__TEST3__ Four"),
                   docvars = data.frame(test = c("A", "B"), stringsAsFactors = FALSE))
    toks <- tokens(corp, what = "word")
    toks_seg1 <- tokens_segment(toks, "__[A-Z0-9]+__", valuetype = "regex",
                                pattern_position = "before", extract_pattern = TRUE, use_docvars = TRUE)
    vars1 <- docvars(toks_seg1)
    expect_equal(vars1$test, c("A", "A", "B"))
    expect_equal(vars1$pattern, c("__TEST__", "__TEST2__", "__TEST3__"))
    expect_equal(as.list(toks_seg1),
                 list(d1.1 = c("One", "two"), d1.2 = "Three", d2.1 = "Four"))

    toks_seg2 <- tokens_segment(toks, "__[A-Z0-9]+__", valuetype = "regex",
                                pattern_position = "before", extract_pattern = FALSE, use_docvars = TRUE)
    vars2 <- docvars(toks_seg2)
    expect_equal(vars2$test, c("A", "A", "B"))
    expect_equal(vars2$pattern, NULL)
    expect_equal(as.list(toks_seg2),
                 list(d1.1 = c("__TEST__", "One", "two"), 
                      d1.2 = c("__TEST2__", "Three"), 
                      d2.1 = c("__TEST3__", "Four")))

    toks_seg3 <- tokens_segment(toks, "__[A-Z0-9]+__", valuetype = "regex",
                                pattern_position = "before", extract_pattern = TRUE, use_docvars = FALSE)
    vars3 <- docvars(toks_seg3)
    expect_equal(vars3$test, NULL)
    expect_equal(vars3$pattern, c("__TEST__", "__TEST2__", "__TEST3__"))
    expect_equal(as.list(toks_seg3),
                 list(d1.1 = c("One", "two"), d1.2 = "Three", d2.1 = "Four"))
    expect_equal(docid(toks_seg3), 
                 factor(c("d1", "d1", "d2"), levels = c("d1", "d2")))
    expect_equal(segid(toks_seg3), 
                 c(1L, 2L, 1L))
    
    toks_seg4 <- tokens_segment(toks, "__[A-Z0-9]+__", valuetype = "regex",
                                pattern_position = "before", extract_pattern = FALSE, use_docvars = FALSE)
    vars4 <- docvars(toks_seg4)
    expect_equal(vars4$test, NULL)
    expect_equal(vars4$pattern, NULL)
    expect_equal(as.list(toks_seg4),
                 list(d1.1 = c("__TEST__", "One", "two"), 
                      d1.2 = c("__TEST2__", "Three"), 
                      d2.1 = c("__TEST3__", "Four")))
    expect_equal(docid(toks_seg4), 
                 factor(c("d1", "d1", "d2"), levels = c("d1", "d2")))
    expect_equal(segid(toks_seg4), 
                 c(1L, 2L, 1L))
})

test_that("tokens_segment warns about a logical value in the former use_docvars position", {
    for (xptr in c(FALSE, TRUE)) {
        toks <- tokens("a .", xptr = xptr)

        expect_warning(
            tokens_segment(toks, ".", "fixed", TRUE, FALSE, "after", TRUE),
            "If you meant to set `use_docvars`, supply it by name."
        )
        expect_warning(
            expect_error(
                tokens_segment(toks, ".", "fixed", TRUE, FALSE, "after", FALSE),
                "The value of min_ntoken must be between 1 and Inf"
            ),
            "If you meant to set `use_docvars`, supply it by name."
        )
        expect_silent(
            tokens_segment(toks, ".", valuetype = "fixed", pattern_position = "after",
                           min_ntoken = 2, use_docvars = FALSE, verbose = FALSE)
        )
    }
})

test_that("min_ntoken and max_ntoken work", {
    
    ## patterns are after texts
    txt <- c(d1 = "Sentence one.  Second sentence is this one!\n
                   Here is the third sentence.",
             d2 = "Only sentence of doc2?  No there is another.")
    
    corp <- corpus(txt)
    toks <- tokens(corp)
    
    expect_identical(
        ntoken(tokens_segment(toks, "[.!?]", valuetype = "regex",
                              pattern_position = "after")),
        c(d1.1 = 3L, d1.2 = 6L, d1.3 = 6L, d2.1 = 5L, d2.2 = 5L)
    )
    
    expect_identical(
        ntoken(tokens_segment(toks, "[.!?]", valuetype = "regex",
                              pattern_position = "after",
                              min_ntoken = 4)),
        c(d1.1 = 9L, d1.2 = 6L, d2.1 = 5L, d2.2 = 5L)
    )
    
    expect_identical(
        ntoken(tokens_segment(toks, "[.!?]", valuetype = "regex",
                              pattern_position = "after",
                              min_ntoken = 4, max_ntoken = 6)),
        c(d1.1 = 6L, d1.2 = 6L, d1.3 = 3L, d2.1 = 5L, d2.2 = 5L)
    )
    
    expect_error(
        tokens_segment(toks, min_ntoken = c(1, 2)),
        "The length of min_ntoken must be 1"
    )
    
    expect_error(
        tokens_segment(toks, min_ntoken = c(5, 6)),
        "The length of min_ntoken must be 1"
    )
    
    expect_error(
        tokens_segment(toks, min_ntoken = 6, max_ntoken = 4),
        "max_ntoken must be equal to or greater than min_ntoken"
    )
    
    # patterns are before texts
    txt2 <- c(d1 = "1 Sentence one.  2 Second sentence is this one!\n
                    3 Here is the third sentence.",
              d2 = "1 Only sentence of doc2?  2 No there is another.")
    
    corp2 <- corpus(txt2)
    toks2 <- tokens(corp2)
    
    expect_identical(
        ntoken(tokens_segment(toks2, "^\\d$", valuetype = "regex",
                              pattern_position = "before")),
        c(d1.1 = 4L, d1.2 = 7L, d1.3 = 7L, d2.1 = 6L, d2.2 = 6L)
    )
    
    expect_identical(
        ntoken(tokens_segment(toks2, "^\\d$", valuetype = "regex",
                              pattern_position = "before",
                              min_ntoken = 5)),
        c(d1.1 = 11L, d1.2 = 7L, d2.1 = 6L, d2.2 = 6L)
    )
    
    
    expect_identical(
        ntoken(tokens_segment(toks2, "^\\d$", valuetype = "regex",
                              pattern_position = "before",
                              min_ntoken = 5, max_ntoken = 10)),
        c(d1.1 = 10L, d1.2 = 8L, d2.1 = 6L, d2.2 = 6L)
    )
    
    # extract matched patterns
    toks2_ext <- tokens_segment(toks2, "^\\d$", valuetype = "regex",
                                pattern_position = "before",
                                extract_pattern = TRUE,
                                min_ntoken = 5, max_ntoken = 10)
    
    expect_identical(
        ntoken(toks2_ext),
        c(d1.1 = 10L, d1.2 = 6L, d2.1 = 5L, d2.2 = 5L)
    )
    expect_identical(
        docvars(toks2_ext, "pattern"),
        c("1", "3", "1", "2")
    )
    
    # multi-word patters before texts
    txt3 <- c(a = "A-1 Sentence one.  A-2 Second sentence is this one!\n
                    A-3 Here is the third sentence.",
              b = "B-1 Only sentence of doc2?  B-2 No there is another.")
    corp3 <- corpus(txt3)
    toks3 <- tokens(corp3, split_hyphens = TRUE) |> 
        tokens_remove("-")
    
    expect_identical(
        ntoken(tokens_segment(toks3, phrase("^[AB]$ ^\\d$"), valuetype = "regex", 
                              pattern_position = "before")),
        c(a.1 = 5L, a.2 = 8L, a.3 = 8L, b.1 = 7L, b.2 = 7L)
    )
    
    expect_identical(
        ntoken(tokens_segment(toks3, phrase("^[AB]$ ^\\d$"), valuetype = "regex",
                              pattern_position = "before",
                              min_ntoken = 6)),
        c(a.1 = 13L, a.2 = 8L, b.1 = 7L, b.2 = 7L)
    )
    
    expect_identical(
        ntoken(tokens_segment(toks3, phrase("^[AB]$ ^\\d$"), valuetype = "regex",
                              pattern_position = "before",
                              min_ntoken = 6, max_ntoken = 10)),
        c(a.1 = 10L, a.2 = 10L, a.3 = 1L, b.1 = 7L, b.2 = 7L)
    )
    
    # extract matched patterns
    toks3_ext <- tokens_segment(toks3, phrase("^[AB]$ ^\\d$"), valuetype = "regex",
                                pattern_position = "before",
                                extract_pattern = TRUE,
                                min_ntoken = 6, max_ntoken = 10)
    expect_identical(
        ntoken(toks3_ext),
        c(a.1 = 10L, a.2 = 9L, b.1 = 10L, b.2 = 2L)
    )
    expect_identical(
        docvars(toks3_ext, "pattern"),
        c("A 1", NA, "B 1", NA)
    )
    
    # max_ntoken is shorter than patterns
    expect_equivalent(
        ntoken(tokens_segment(toks3, phrase("^[AB]$ ^\\d$"), valuetype = "regex",
                              pattern_position = "before",
                              min_ntoken = 1, max_ntoken = 1)),
        rep(1L, 35)
    )
    expect_equivalent(
        ntoken(tokens_segment(toks3, phrase("^[AB]$ ^\\d$"), valuetype = "regex",
                              pattern_position = "after",
                              min_ntoken = 1, max_ntoken = 1)),
        rep(1L, 35)
    )
    
})

test_that("min_ntoken and max_ntoken apply to the tokens retained in segments", {
    
    seg <- function(txt, pattern, ..., xptr) {
        toks <- tokens_segment(tokens(txt, xptr = xptr), pattern, 
                               valuetype = "fixed", ...)
        result <- unname(vapply(as.list(as.tokens(toks)), paste, character(1), 
                                collapse = " "))
        if ("pattern" %in% names(docvars(toks)))
            attr(result, "pattern") <- docvars(toks, "pattern")
        result
    }
    with_pattern <- function(x, pattern) {
        attr(x, "pattern") <- pattern
        x
    }
    
    for (xptr in c(FALSE, TRUE)) {
        
        # multi-token patterns at the end of documents
        expect_identical(
            seg("a b c d", phrase("c d"), pattern_position = "before", 
                min_ntoken = 2, xptr = xptr),
            c("a b", "c d")
        )
        expect_identical(
            seg("a b c d", phrase("c d"), pattern_position = "after", 
                min_ntoken = 2, xptr = xptr),
            "a b c d"
        )
        expect_identical(
            seg("a b c d", phrase("c d"), pattern_position = "after", 
                extract_pattern = TRUE, max_ntoken = 3, xptr = xptr),
            with_pattern("a b", "c d")
        )
        expect_identical(
            seg("a b c", phrase("c d"), pattern_position = "after", 
                max_ntoken = 2, xptr = xptr),
            c("a b", "c")
        )
        
        # segments never exceed max_ntoken, even with longer phrases
        for (pat in c("b c d", "b c d e")) {
            expect_identical(
                seg("a b c d e f g", phrase(pat), pattern_position = "after", 
                    max_ntoken = 3, xptr = xptr),
                c("a b c", "d e f", "g")
            )
            expect_identical(
                seg("a b c d e f g", phrase(pat), pattern_position = "before", 
                    max_ntoken = 3, xptr = xptr),
                c("a", "b c d", "e f g")
            )
        }
        expect_identical(
            seg("a b c d e f g", phrase("b c d e"), pattern_position = "after", 
                extract_pattern = TRUE, max_ntoken = 3, xptr = xptr),
            with_pattern(c("a", "f g"), c("b c d e", NA))
        )
        expect_identical(
            seg("a . b c d e f g h i", ".", pattern_position = "after", 
                max_ntoken = 4, xptr = xptr),
            c("a .", "b c d e", "f g h i")
        )
        
        # splitting by length keeps all tokens and records no pattern
        for (pos in c("before", "after")) {
            expect_identical(
                seg("a b c d e f g h", ".", pattern_position = pos,
                    extract_pattern = TRUE, max_ntoken = 4, xptr = xptr),
                with_pattern(c("a b c d", "e f g h"), c(NA_character_, NA_character_))
            )
            expect_identical(
                seg("a b c d e f g h", ".", pattern_position = pos,
                    max_ntoken = 3, xptr = xptr),
                c("a b c", "d e f", "g h")
            )
        }
        
        # matches at the maximum length are extracted
        expect_identical(
            seg("a b c . e f g .", ".", pattern_position = "after",
                extract_pattern = TRUE, max_ntoken = 3, xptr = xptr),
            with_pattern(c("a b c", "e f g"), c(".", "."))
        )
        expect_identical(
            seg(". a b c . e f g", ".", pattern_position = "before",
                extract_pattern = TRUE, max_ntoken = 3, xptr = xptr),
            with_pattern(c("a b c", "e f g"), c(".", "."))
        )
        expect_identical(
            seg("a b c d . e f g", ".", pattern_position = "after",
                extract_pattern = TRUE, max_ntoken = 4, xptr = xptr),
            with_pattern(c("a b c d", "e f g"), c(".", NA))
        )
        
        # matches exactly at the minimum length are boundaries
        expect_identical(
            seg("a b c . d e f .", ".", pattern_position = "after",
                min_ntoken = 4, xptr = xptr),
            c("a b c .", "d e f .")
        )
        expect_identical(
            seg(". a b c . d e f", ".", pattern_position = "before",
                min_ntoken = 4, xptr = xptr),
            c(". a b c", ". d e f")
        )
        expect_identical(
            seg("a x y b x y c", phrase("x y"), pattern_position = "after",
                min_ntoken = 3, xptr = xptr),
            c("a x y", "b x y", "c")
        )
        
        # matches that leave shorter segments are not boundaries
        expect_identical(
            seg("a b . c d e f .", ".", pattern_position = "after",
                min_ntoken = 4, xptr = xptr),
            "a b . c d e f ."
        )
        expect_identical(
            seg("a b c . d e f .", ".", pattern_position = "after",
                extract_pattern = TRUE, min_ntoken = 4, xptr = xptr),
            with_pattern("a b c . d e f", ".")
        )
        expect_identical(
            seg("a END b c d e", "END", pattern_position = "before",
                min_ntoken = 4, xptr = xptr),
            "a END b c d e"
        )
        expect_identical(
            seg(". a b . c d . e f", ".", pattern_position = "before",
                extract_pattern = TRUE, min_ntoken = 3, xptr = xptr),
            with_pattern(c("a b . c d", "e f"), c(".", "."))
        )
        
        # no empty segments when lengths are limited
        expect_identical(
            seg("a . . b .", ".", pattern_position = "after",
                extract_pattern = TRUE, max_ntoken = 10, xptr = xptr),
            with_pattern(c("a", ". b"), c(".", "."))
        )
        expect_identical(
            seg("a . . b .", ".", pattern_position = "before",
                extract_pattern = TRUE, max_ntoken = 10, xptr = xptr),
            with_pattern(c("a", ". b ."), c(NA, "."))
        )
    }
})

test_that("tokens_segment is unchanged without min_ntoken and max_ntoken", {
    
    for (xptr in c(FALSE, TRUE)) {
        
        # leading delimiters
        toks <- tokens(". a b . c", xptr = xptr)
        expect_identical(
            as.list(as.tokens(tokens_segment(toks, ".", valuetype = "fixed", 
                                             pattern_position = "after"))),
            list(text1.1 = ".", text1.2 = c("a", "b", "."), text1.3 = "c")
        )
        expect_identical(
            as.list(as.tokens(tokens_segment(toks, ".", valuetype = "fixed", 
                                             pattern_position = "after", 
                                             min_ntoken = 1))),
            list(text1.1 = ".", text1.2 = c("a", "b", "."), text1.3 = "c")
        )
        
        # extracted delimiters can leave empty segments
        toks_seg1 <- tokens_segment(tokens(". a .", xptr = xptr), ".", 
                                    valuetype = "fixed", pattern_position = "after", 
                                    extract_pattern = TRUE)
        expect_identical(unname(ntoken(toks_seg1)), c(0L, 1L))
        expect_identical(docvars(toks_seg1, "pattern"), c(".", "."))
        
        toks_seg2 <- tokens_segment(tokens("a . . b .", xptr = xptr), ".", 
                                    valuetype = "fixed", pattern_position = "after", 
                                    extract_pattern = TRUE)
        expect_identical(unname(ntoken(toks_seg2)), c(1L, 0L, 1L))
        expect_identical(docvars(toks_seg2, "pattern"), c(".", ".", "."))
        
        toks_seg3 <- tokens_segment(tokens("a . . b .", xptr = xptr), ".", 
                                    valuetype = "fixed", pattern_position = "before", 
                                    extract_pattern = TRUE)
        expect_identical(unname(ntoken(toks_seg3)), c(1L, 0L, 1L, 0L))
        expect_identical(docvars(toks_seg3, "pattern"), c(NA, ".", ".", "."))
        
        # patterns of different lengths matching at the same position
        toks_seg4 <- tokens_segment(tokens("a b c d e", xptr = xptr), 
                                    list("c", c("c", "d")), valuetype = "fixed", 
                                    pattern_position = "before", 
                                    extract_pattern = TRUE)
        expect_identical(unname(ntoken(toks_seg4)), c(2L, 0L, 2L))
        expect_identical(docvars(toks_seg4, "pattern"), c(NA, "c d", "c"))
    }
})
