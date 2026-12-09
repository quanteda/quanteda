#include <cereal/archives/binary.hpp>
//#include <cereal/archives/json.hpp>
#include <cereal/types/vector.hpp>
#include <cereal/types/string.hpp>
#include <sstream>

#include "lib.h"
using namespace quanteda;

//[[Rcpp::export]]
Rcpp::RawVector cpp_to_raw(TokensPtr xptr) {
    std::stringstream ss;
    {
        cereal::BinaryOutputArchive oarchive(ss); // Create an output archive
        oarchive(*xptr);
    }
    ss.seekg(0, ss.end);
    Rcpp::RawVector result(ss.tellg());
    ss.seekg(0, ss.beg);
    ss.read(reinterpret_cast<char*>(&result[0]), result.size());
    return result;
}

//[[Rcpp::export]]
TokensPtr cpp_from_raw(Rcpp::RawVector src) {
    std::stringstream ss;
    ss.write(reinterpret_cast<char*>(&src[0]), src.size());
    ss.seekg(0, ss.beg);
    TokensObj *ptr = new TokensObj();
    {
        cereal::BinaryInputArchive iarchive(ss);
        iarchive(*ptr);
    }
    TokensPtr xptr = TokensPtr(ptr, true);
    xptr->recompile();
    return xptr;
}

// //[[Rcpp::export]]
// Rcpp::String cpp_to_json(TokensPtr xptr) {
//     std::stringstream ss;
//     {
//         cereal::JSONOutputArchive oarchive(ss, cereal::JSONOutputArchive::Options::NoIndent());
//         oarchive(*xptr);
//     }
//     return ss.str();
// }
// 
// //[[Rcpp::export]]
// TokensPtr cpp_from_json(Rcpp::String src) {
//     std::stringstream ss;
//     TokensObj *ptr = new TokensObj();
//     {
//         cereal::JSONOutputArchive iarchive(ss);
//         iarchive(*ptr);
//     }
//     TokensPtr xptr = TokensPtr(ptr, true);
//     xptr->recompile();
//     return xptr;
// }

/*** R
library(quanteda)
toks <- tokens(data_char_sampletext, xptr = TRUE)
raw <- cpp_to_raw(toks)
cpp_from_raw(raw)

saveRDS(toks, "test.rds", refhook = cpp_to_json)
readRDS("test.rds", refhook = cpp_from_json)
*/
