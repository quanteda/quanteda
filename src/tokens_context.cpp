#include "lib.h"
//#include "dev.h"
using namespace quanteda;

Text context(const Text &tokens, int from, int to){
    
    if (tokens.empty()) return {}; // return empty vector for empty text
    // positions are 1-based
    from = std::max(from - 1, 0);
    to = std::min(to, (int)tokens.size());
    //Rcout << from << ", " << to << "\n";
    if (from > to)
        throw std::range_error("Invalid index");
    Text context(tokens.begin() + from, tokens.begin() + to);
    return context;
}

/* 
 * Function to extract contexts of keywords as documents
 * @used tokens_context()
 * @creator Kohei Watanabe
 * @param documents_ document index 
 * @param pos_from_ starting position of keywords (1-based)
 * @param pos_to_ ending position of keywords (1-based)
 * @param window size of the context window
 */


// [[Rcpp::export]]
TokensPtr cpp_tokens_context(TokensPtr xptr,
                   const IntegerVector documents_,
                   const IntegerVector pos_from_,
                   const IntegerVector pos_to_,
                   const int window,
                   const int thread = -1) {

    if (pos_from_.size() != documents_.size())
        throw std::range_error("Invalid pos_from");
    if (pos_to_.size() != documents_.size())
        throw std::range_error("Invalid pos_to");
    
    std::vector<int> documents = Rcpp::as< std::vector<int> >(documents_);
    std::vector<int> pos_from = Rcpp::as< std::vector<int> >(pos_from_);
    std::vector<int> pos_to = Rcpp::as< std::vector<int> >(pos_to_);
    
    // dev::Timer timer;
    // dev::start_timer("context", timer);
    std::size_t G = documents.size();
    std::size_t H = xptr->texts.size();
    
    Texts texts_new(G);
    std::vector<int> index(G);
    std::vector<std::string> matches(G, "");
    
#if QUANTEDA_USE_TBB
    tbb::task_arena arena(thread);
    arena.execute([&]{
        tbb::parallel_for(tbb::blocked_range<int>(0, G), [&](tbb::blocked_range<int> r) {
            for (int g = r.begin(); g < r.end(); ++g) {
                int h = documents[g] - 1;
                if (h < 0 || (int)H <= h)
                    throw std::range_error("Invalid documents");
                Text &text = xptr->texts[h];
                texts_new[g] = context(text, pos_from[g] - window, pos_to[g] + window);
                index[g] = (int)h + 1;
                matches[g] = join_tokens(text, pos_from[g] - 1, pos_to[g] - 1, xptr->types);
            }
        });
    });
    
#else
    for (int g = 0; g < (int)G; g++) {
        int h = documents[g] - 1L;
        if (h < 0 || (int)H <= h)
            throw std::range_error("Invalid documents");
        Text &text = xptr->texts[h];
        texts_new[g] = context(text, pos_from[g] - window, pos_to[g] + window);
        index[g] = (int)h + 1;
        matches[g] = join_tokens(text, pos_from[g] - 1, pos_to[g] - 1, xptr->types);
    }
#endif
    
    // dev::stop_timer("context", timer);
    TokensObj *ptr_new = new TokensObj(std::move(texts_new), xptr->types, false);
    TokensPtr xptr_new = TokensPtr(ptr_new, true);
    
    xptr_new.attr("matches") = encode(matches);
    xptr_new.attr("index") = Rcpp::wrap(index);
    
    return xptr_new;
}


/***R
#toks <- quanteda::tokens(c("a b c d e f g", "A B C D E F G"), xptr = TRUE)
toks <- quanteda::tokens(c("a b c d 😊 f g", "A B C D E 🎅 G"), xptr = TRUE)
toks
#cpp_tokens_context(toks, c(1, 2), c(3, 7), c(4, 8), 2)
quanteda:::cpp_as_list(cpp_tokens_context(toks, c(1), 3, 4, 10))
*/
