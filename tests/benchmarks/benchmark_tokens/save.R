library(quanteda)

corp <- readRDS("C:/Users/watan/OneDrive/Documents/Corpus/data_corpus_guardian2016-10k.rds") |> 
    corpus_reshape()
toks <- tokens(corp, xptr = TRUE)

toks <- as.tokens_xptr(readRDS("D:/Research/Allies/data/tokens/gb/tokens_2024-01-01_2024-12-31.rds"))

x <- tempfile()
y <- tempfile()
z <- tempfile()

microbenchmark::microbenchmark(
    saveRDS(as.tokens(toks), x),
    tokens_save(toks, y),
    tokens_save2(toks, z),
    times = 5
)

file.size(x)
file.size(y)
file.size(z)

microbenchmark::microbenchmark(
    as.tokens_xptr(readRDS(x)),
    tokens_load(y),
    tokens_load2(z),
    times = 5
)
