test_that("test as.tokens works for spacy_parsed objects", {
    
    lis <- list(doc1 = c("a", "b", "c", "d", "e", "f", "g"),
                doc2 = c("a", "b", "c", "g"),
                doc3 = "")
    
    expect_equal(
        lengths(as.tokens(lis)),
        lengths(lis)
    )
    
    expect_equal(
        concat(as.tokens(lis, concatenator = "+")),
        "+"
    )
    expect_error(
        as.tokens(lis, concatenator = c("-", "+")),
        "The length of concatenator must be 1"
    )
    
})

test_that("test as.tokens works for spacy_parsed objects", {
    load("../data/data_spacy_parsed.rda")
    expect_equal(
        as.tokens(data_spacy_parsed) |> as.list(),
        list(text1 = c("And", "now", "for", "something", "completely", "different", "."))
    )
    expect_equal(
        as.tokens(data_spacy_parsed, include_pos = "pos") |> as.list(),
        list(text1 = c("And/CCONJ", "now/ADV", "for/ADP", "something/NOUN", 
                       "completely/ADV", "different/ADJ", "./PUNCT"))
    )
    expect_equal(
        as.tokens(data_spacy_parsed, include_pos = "tag") |> as.list(),
        list(text1 = c("And/CC", "now/RB", "for/IN", "something/NN", 
                       "completely/RB", "different/JJ", "./."))
    )
    expect_equal(
        as.tokens(data_spacy_parsed, use_lemma = TRUE) |> as.list(),
        list(text1 = c("and", "now", "for", "something", "completely", "different", "."))
    )
})
