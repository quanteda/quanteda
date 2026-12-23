library(quanteda)

toks <- readRDS("~/Corpus/data_corpus_guardian2016-10k.rds") |> 
    tokens()

microbenchmark::microbenchmark(
    tokens_segment(toks, '^\\p{Pe}$', valuetype = 'regex', extract_pattern = TRUE),
    tokens_segment(toks, '^\\p{Pe}$', valuetype = 'regex', extract_pattern = FALSE),
    tokens_segment(toks, '^\\p{Pe}$', valuetype = 'regex', extract_pattern = TRUE,
                   min_ntoken = 5, max_ntoken = 20),
    tokens_segment(toks, '^\\p{Pe}$', valuetype = 'regex', extract_pattern = FALSE,
                   min_ntoken = 5, max_ntoken = 20),
    times = 5
)


