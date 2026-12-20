#include "lib.h"
//#include "dev.h"
using namespace quanteda;

// begin & end position of pattern matches
typedef std::pair<size_t, size_t> Bound;
typedef std::vector<Bound> Bounds;

// begin & end of new texts, begin & end of the delimiters; all ends are
// exclusive, and delimiters are empty (begin == end) for segments without them
typedef std::tuple<int, int, int, int> Segment;
typedef std::vector<Segment> Segments;

// segment at every pattern match, without limits on the lengths of segments
Segments segment_pattern(const Text &tokens,
                         UintParam &N,
                         const std::vector<std::size_t> &spans,
                         const SetNgrams &set_patterns,
                         const bool &remove,
                         const int &position){
    
    if (tokens.empty()) return {}; // return empty vector for empty text
    
    Bounds bounds;
    for (std::size_t span : spans) { // substitution starts from the longest sequences
        if (tokens.size() < span) continue;
        for (size_t i = 0; i < tokens.size() - (span - 1); i++) {
            Ngram ngram(tokens.begin() + i, tokens.begin() + i + span);
            bool is_in = set_patterns.find(ngram) != set_patterns.end();
            if (is_in) {
                bounds.push_back(std::make_pair(i, i + span));
            }
        }
    }
    
    Segments segments;
    if (bounds.empty()) {
        segments.push_back(std::make_tuple(0, tokens.size(), 0, 0));
        N++;
        return segments;
    } 
    
    // sort by the starting positions
    std::sort(bounds.begin(), bounds.end(), [](const Bound &left, const Bound &right) {
        return left.first < right.first;
    });
    
    if (position == 1) {
        // preceded by delimiter
        if (0 < bounds.front().first) {
            segments.push_back(std::make_tuple(0, bounds.front().first, 0, 0)); // first segment
            N++;
        }
        for (size_t j = 0; j < bounds.size(); j++) {
            int from = bounds[j].first; // first token of the match
            if (remove) {
                from = bounds[j].second;
            }
            int to = tokens.size(); // end of the document
            if (j < bounds.size() - 1) {
                to = bounds[j + 1].first;
            }
            to = std::max(from, to); // empty segment if matches overlap
            segments.push_back(std::make_tuple(from, to, bounds[j].first, bounds[j].second));
            N++;
        }
        
    } else {
        
        // followed by delimiter
        for (size_t j = 0; j < bounds.size(); j++) {
            int from = 0; // first token of the document
            if (j > 0) {
                from = bounds[j - 1].second;
            }
            int to = bounds[j].second; // end of the match
            if (remove) {
                to = bounds[j].first;
            }
            to = std::max(from, to); // empty segment if matches overlap
            segments.push_back(std::make_tuple(from, to, bounds[j].first, bounds[j].second));
            N++;
        }
        if (bounds.back().second < tokens.size()) {
            segments.push_back(std::make_tuple(bounds.back().second, tokens.size(), 0, 0)); // last segment
            N++;
        }
    }
    return segments;
}

// segment at pattern matches or by length, so that the number of tokens
// retained in a segment is between min_size and max_size. Only the last segment
// of a document can be shorter than min_size. Matches that cannot end a segment
// within the limits are ignored and remain in the text.
Segments segment_length(const Text &tokens,
                        UintParam &N,
                        const std::vector<std::size_t> &spans,
                        const SetNgrams &set_patterns,
                        const bool &remove,
                        const int &position,
                        const size_t &min_size,
                        const size_t &max_size){
    
    if (tokens.empty()) return {}; // return empty vector for empty text
    
    const size_t n = tokens.size();
    Segments segments;
    size_t start = 0; // first token of the current segment
    size_t delim_from = 0, delim_to = 0; // delimiter preceding the current segment
    
    while (start < n) {
        
        // find the first match that can end the current segment
        bool matched = false;
        size_t i = start; // first token of the match
        size_t len = 0; // length of the current segment if it ends at the match
        size_t span_match = 0;
        for (; i < n && i - start <= max_size; i++) {
            for (std::size_t span : spans) {
                if (n < i + span) continue;
                if (position == 1) {
                    // preceded by delimiter
                    len = i - start;
                    // do not extract a delimiter at the end of the document
                    if (remove && i + span == n) continue;
                    // a delimiter can always begin a segment that has none
                    bool begin = len == 0 && delim_from == delim_to;
                    if (!begin && (len < min_size || max_size < len)) continue;
                } else {
                    // followed by delimiter
                    len = remove ? i - start : i + span - start;
                    if (len < min_size || max_size < len) continue;
                }
                Ngram ngram(tokens.begin() + i, tokens.begin() + i + span);
                if (set_patterns.find(ngram) != set_patterns.end()) {
                    matched = true;
                    span_match = span;
                    break;
                }
            }
            if (matched) break;
        }
        
        if (matched && position == 1) {
            if (0 < len) {
                segments.push_back(std::make_tuple(start, i, delim_from, delim_to));
                N++;
            }
            delim_from = i;
            delim_to = i + span_match;
            start = remove ? delim_to : delim_from;
        } else if (matched) {
            segments.push_back(std::make_tuple(start, start + len, i, i + span_match));
            N++;
            start = i + span_match;
        } else {
            // split by length or take the rest of the document
            size_t end = (max_size < n - start) ? start + max_size : n;
            segments.push_back(std::make_tuple(start, end, delim_from, delim_to));
            N++;
            delim_from = delim_to = 0;
            start = end;
        }
    }
    return segments;
}


/* 
 * Function to segment documents
 * @used tokens_segment()
 * @creator Kohei Watanabe
 * @param texts_ tokens ojbect
 * @param types_ types
 * @param patterns_ list of target patterns
 * @param remove remove and save matched patterns if true
 * @param position determine position to split texts 1=before; 2=after
 * @param min_size minimum size of segments
 * @param max_size maximum size of segments; lengths are not limited if
 *   min_size is one and max_size is the largest integer
 */

// [[Rcpp::export]]
TokensPtr cpp_tokens_segment(TokensPtr xptr,
                             const List &patterns_,
                             const bool &remove,
                             const int &position,
                             const int min_size = 1, 
                             const int max_size = 10000,
                             const int thread = -1) {
    
    
    SetNgrams set_patterns;
    std::vector<std::size_t> spans = register_ngrams(patterns_, set_patterns);
    UintParam N(0);
    
    if (min_size < 1)
        throw std::range_error("Invalid min_size");
    if (max_size < min_size)
        throw std::range_error("Invalid max_size");
    
    // segment only by patterns if the lengths are not limited
    const bool limited = min_size > 1 || max_size < std::numeric_limits<int>::max();
    auto segment_text = [&](const Text &tokens) {
        if (limited)
            return segment_length(tokens, N, spans, set_patterns, remove, position, min_size, max_size);
        return segment_pattern(tokens, N, spans, set_patterns, remove, position);
    };
    
    // dev::Timer timer;
    // dev::start_timer("Dictionary detect", timer);
    std::size_t H = xptr->texts.size();
    std::vector<Segments> temp(H);
#if QUANTEDA_USE_TBB
    tbb::task_arena arena(thread);
    arena.execute([&]{
        tbb::parallel_for(tbb::blocked_range<int>(0, H), [&](tbb::blocked_range<int> r) {
            for (int h = r.begin(); h < r.end(); ++h) {
                temp[h] = segment_text(xptr->texts[h]);
            }    
        });
    });
#else
    for (std::size_t h = 0; h < H; h++) {
        temp[h] = segment_text(xptr->texts[h]);
    }
#endif
    
    Texts texts_new(N);
    std::vector<int> index(N);
    std::vector<std::string> matches(N, "");
    
    std::size_t j = 0;
    for (std::size_t h = 0; h < temp.size(); h++) {
        Segments segments = temp[h];
        if (segments.empty()) continue;
        Text text = xptr->texts[h];
        for (size_t i = 0; i < segments.size(); i++) {
            Segment segment = segments[i];

            // extract text segments
            if (0 <= std::get<0>(segment) && std::get<0>(segment) <= std::get<1>(segment) && 
                std::get<1>(segment) <= (int)text.size()) {
                Text text_new(text.begin() + std::get<0>(segment), text.begin() + std::get<1>(segment));
                texts_new[j] = text_new;
            }
            
            // extract matched patterns
            if (remove && 0 <= std::get<2>(segment) && std::get<2>(segment) < std::get<3>(segment) && 
                std::get<3>(segment) <= (int)text.size()) {
                Text match(text.begin() + std::get<2>(segment), text.begin() + std::get<3>(segment));
                matches[j] = join_strings(match, xptr->types, " ");
            }
            
            index[j] = (int)h + 1;
            j++;
        }
    }
    TokensObj *ptr_new = new TokensObj(std::move(texts_new), xptr->types, xptr->recompiled);
    TokensPtr xptr_new = TokensPtr(ptr_new, true);
    
    xptr_new.attr("matches") = encode(matches);
    xptr_new.attr("index") = Rcpp::wrap(index);
    
    return xptr_new;
}




/***R
library(quanteda)
toks <- tokens("a b b . c c c c c . d", xptr = TRUE)
#toks <- tokens("a b c d e f g h", xptr = TRUE)
cpp_tokens_segment(toks, list(c(3L, 4L)), FALSE, 1, min_size = 1, max_size = 3) |> 
#cpp_tokens_segment(toks, list(c(3L)), FALSE, 1, min_size = 2, max_size = 3) |> 
quanteda:::cpp_as_list()
#attributes(out)

*/
