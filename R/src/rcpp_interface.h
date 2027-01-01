// Between R's values and those of the C++ interface. They run on R's main thread only.
#ifndef YARF_RCPP_INTERFACE_H
#define YARF_RCPP_INTERFACE_H

#include "yarf.hpp"

#include <Rcpp.h>

namespace yarf_r {

// Factors, data frames, matrices and names keep what they are. Missing values are NA in R and NaN in the engine, and numbers of rows, trees etc. (Value::Kind::INDEX) begin at 1 in R
yarf::api::Value value_from(SEXP x);
SEXP value_to(const yarf::api::Value& value);
// The model behind a pointer of R. An error of R if it is gone, as after loading a model from a file
const yarf::api::Model& model_of(SEXP pointer);

}  // namespace yarf_r

#endif
