test_that("as.dfm takes concatenator", {
    
    # matrix
    mt <- matrix(c(1, 0, 0, 1, 3, 0, 1, 1, 2), nrow = 3,
                 dimnames = list(c("a", "b", "a_b"), 
                                 c("a", "b", "a_b")))
    expect_identical(
        dimnames(as.fcm(mt)),
        list(features = c("a", "b", "a_b"), 
             features = c("a", "b", "a_b"))
    )
    expect_equal(
        concat(as.fcm(mt)),
        "_"
    )
    expect_equal(
        concatenator(as.fcm(mt)),
        "_"
    )
    expect_equal(
        concat(as.fcm(mt, concatenator = "+")),
        "+"
    )
    expect_error(
        as.fcm(mt, concatenator = c("+", "_")),
        "The length of concatenator must be 1"
    )
    
    # Matrix
    mt2 <- Matrix::Matrix(mt)
    expect_identical(
        dimnames(as.fcm(mt2)),
        list(features = c("a", "b", "a_b"), 
             features = c("a", "b", "a_b"))
    )
    expect_equal(
        concat(as.fcm(mt2)),
        "_"
    )
    expect_equal(
        concat(as.fcm(mt2, concatenator = "+")),
        "+"
    )
    expect_error(
        as.fcm(mt2, concatenator = c("+", "_")),
        "The length of concatenator must be 1"
    )
    
})

