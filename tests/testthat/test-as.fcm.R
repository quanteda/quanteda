test_that("as.dfm takes concatenator", {
    
    dict <- dictionary(list("NY" = "New York"))
    
    # matrix
    mt <- matrix(c(1, 0, 0, 1, 3, 0, 1, 1, 2), nrow = 3,
                 dimnames = list(c("new", "york", "new+york"), 
                                 c("new", "york", "new+york")))
    fcmt1 <- as.fcm(mt, concatenator = "+")
    expect_identical(
        dimnames(fcmt1),
        list(features = c("new", "york", "new+york"), 
             features = c("new", "york", "new+york"))
    )
    expect_equal(
        concat(fcmt1),
        "+"
    )
    expect_equal(
        concatenator(fcmt1),
        "+"
    )
    expect_error(
        as.fcm(mt, concatenator = c("+", "_")),
        "The length of concatenator must be 1"
    )
    expect_equal(
        as.matrix(fcm_select(fcmt1, dict)),
        matrix(c(2), nrow = 1,
               dimnames = list(features = "new+york", 
                               features = "new+york"))
    )
    
    # Matrix
    fcmt2 <- as.fcm(Matrix::Matrix(mt), concatenator = "+")
    expect_identical(
        dimnames(fcmt2),
        list(features = c("new", "york", "new+york"), 
             features = c("new", "york", "new+york"))
    )
    expect_equal(
        concat(fcmt2),
        "+"
    )
    expect_equal(
        concatenator(fcmt2),
        "+"
    )
    expect_error(
        as.fcm(mt, concatenator = c("+", "_")),
        "The length of concatenator must be 1"
    )
    expect_equal(
        as.matrix(fcm_select(fcmt2, dict)),
        matrix(c(2), nrow = 1,
               dimnames = list(features = "new+york", 
                               features = "new+york"))
    )
    
})

