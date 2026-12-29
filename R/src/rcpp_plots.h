// What the files that make lists of the tables of plots share
#ifndef YARF_RCPP_PLOTS_H
#define YARF_RCPP_PLOTS_H

#include "rcpp_convert.h"
#include "yarf_plots.h"

namespace yarf_r {

inline Rcpp::NumericVector range_of(const yarf::Limits& limits) { return Rcpp::NumericVector::create(limits.low, limits.high); }

inline SEXP text_or_null(const std::string& text) { return text.empty() ? R_NilValue : Rcpp::wrap(utf8({text})); }

inline Rcpp::List list_of(const yarf::Labels& labels) {
  return Rcpp::List::create(Rcpp::_["title"] = text_or_null(labels.title), Rcpp::_["subtitle"] = text_or_null(labels.subtitle), Rcpp::_["x"] = text_or_null(labels.x),
                            Rcpp::_["y"] = text_or_null(labels.y));
}

inline std::vector<int> from_0(std::vector<int> numbers) {
  for (int& number : numbers) {
    number--;
  }
  return numbers;
}

inline std::vector<int> from_1(std::vector<int> numbers) {
  for (int& number : numbers) {
    number++;
  }
  return numbers;
}

// places from 0 as a factor
inline Rcpp::IntegerVector factor_of(const std::vector<int>& places, const std::vector<std::string>& levels) {
  Rcpp::IntegerVector codes(places.begin(), places.end());
  codes = codes + 1;
  codes.attr("levels") = utf8(levels);
  codes.attr("class") = "factor";
  return codes;
}

}  // namespace yarf_r

#endif
