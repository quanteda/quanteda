#include "lib.h"
//#include "dev.h"
using namespace quanteda;

typedef std::vector<std::string> CharText;
typedef std::vector<CharText> CharTexts;
#if QUANTEDA_USE_TBB
typedef tbb::concurrent_unordered_map<std::string, unsigned int> MapTypes;
#else
typedef std::unordered_map<std::string, unsigned int> MapTypes;
#endif

Text serialize(const CharText &text, 
               MapTypes &map, 
               UintParam &id,
               bool padding) {
    std::size_t I = text.size();
    Text temp;
    temp.reserve(I);
    for (size_t i = 0; i < I; i++) {
        if (text[i].empty()) {
            if (padding) {
                temp.push_back(0);
            } else {
                continue;
            }
        } else {
            auto it1 = map.find(text[i]);
            if (it1 != map.end()) {
                temp.push_back(it1->second);
            } else {
                auto it2 = map.insert(std::pair<std::string, unsigned int>(text[i], id.fetch_add(1, std::memory_order_relaxed)));
                temp.push_back(it2.first->second);
            }
        }
    }
    return temp;
}


// [[Rcpp::export]]
TokensPtr cpp_serialize(List texts_, 
                        bool padding = false,
                        const int thread = -1) {
    
    //dev::Timer timer;
    CharTexts texts = Rcpp::as<CharTexts>(texts_);
    MapTypes map;
    
    //dev::start_timer("Serialize", timer);
    UintParam id(1);
    std::size_t H = texts.size();
    Texts temp(H);
#if QUANTEDA_USE_TBB
    tbb::task_arena arena(thread);
    arena.execute([&]{
        tbb::parallel_for(tbb::blocked_range<int>(0, H), [&](tbb::blocked_range<int> r) {
            for (int h = r.begin(); h < r.end(); ++h) {
                temp[h] = serialize(texts[h], map, id, padding);
            }    
        });
    });
#else
    for (std::size_t h = 0; h < H; h++) {
        temp[h] = serialize(texts[h], map, id, padding);
    }
#endif
    
    Types types(id - 1);
    for (std::pair<std::string, unsigned int> it : map) {
        types[it.second - 1] = it.first;
    }
    //dev::stop_timer("Serialize", timer);
    TokensObj *ptr = new TokensObj(temp, types);
    return TokensPtr(ptr, true);
}

// [[Rcpp::export]]
TokensPtr cpp_serialize_add(List texts_, 
                            TokensPtr xptr,
                            bool padding = false,
                            const int thread = -1) {
    
    //dev::Timer timer;
    Types types = xptr->types;
    CharTexts texts = Rcpp::as<CharTexts>(texts_);
    
    //dev::start_timer("Register", timer);
    MapTypes map;
    for (std::size_t g = 0; g < types.size(); g++) {
        map.insert(std::pair<std::string, unsigned int>(types[g], g + 1));
    }
    //dev::stop_timer("Register", timer);
    
    //dev::start_timer("Serialize", timer);
    UintParam id(types.size() + 1);
    std::size_t H = texts.size();
    Texts temp(H);
#if QUANTEDA_USE_TBB
    tbb::task_arena arena(thread);
    arena.execute([&]{
        tbb::parallel_for(tbb::blocked_range<int>(0, H), [&](tbb::blocked_range<int> r) {
            for (int h = r.begin(); h < r.end(); ++h) {
                temp[h] = serialize(texts[h], map, id, padding);
            }    
        });
    });
#else
    for (size_t h = 0; h < H; h++) {
        temp[h] = serialize(texts[h], map, id, padding);
    }
#endif
    
    Types types_new(id - 1);
    for (std::pair<std::string, unsigned int> it : map) {
        types_new[it.second - 1] = it.first;
    }
    xptr->types = types_new;
    //dev::stop_timer("Serialize", timer);

    xptr->texts.insert(xptr->texts.end(), temp.begin(), temp.end());
    return xptr;
}


/***R
lis1 <- replicate(10, sample(c("", letters)), simplify = FALSE)
lis2 <- replicate(10, sample(c("", LETTERS)), simplify = FALSE)

out1 <- cpp_serialize(lis1)
quanteda:::cpp_get_attributes(out1)
#unclass(quanteda:::cpp_as_tokens(out1))
out2 <- cpp_serialize_add(lis2, out1)
quanteda:::cpp_get_attributes(out2)
#unclass(quanteda:::cpp_as_tokens(out2))

*/
