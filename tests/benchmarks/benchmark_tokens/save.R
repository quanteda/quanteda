library(quanteda)

corp <- readRDS("C:/Users/watan/OneDrive/Documents/Corpus/data_corpus_guardian2016-10k.rds") |> 
    corpus_reshape()

toks <- tokens(corp, xptr = TRUE)

y <- tempfile()
z <- tempfile()

microbenchmark::microbenchmark(
    saveRDS(as.tokens(toks), y),
    tokens_save(toks, z),
    times = 1
)

file.size(y)
file.size(z)

microbenchmark::microbenchmark(
    as.tokens_xptr(readRDS(y)),
    tokens_load(z),
    times = 1
)
