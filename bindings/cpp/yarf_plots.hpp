// What plots show, as named tables: a language only draws them. The texts, places, limits and colors are those of the engine: see yarf_plots.h, yarf_forest_plots.h and yarf_tree_picture.h there.
#ifndef YARF_API_PLOTS_HPP
#define YARF_API_PLOTS_HPP

#include "yarf.hpp"

namespace yarf {
namespace api {

// of a model
Results plot_diagnostics(const Model& model, const Arguments& arguments, const Caller& caller);        // plot() of a model: indices, most_points
Results plot_calibration(const Model& model, const Arguments& arguments, const Caller& caller);        // num_points
Results plot_split_values(const Model& model, const Arguments& arguments, const Caller& caller);       // covariate, num_bins
Results plot_first_depths(const Model& model, const Arguments& arguments, const Caller& caller);       // covariates, num_bars
Results plot_boundaries(const Model& model, const Arguments& arguments, const Caller& caller);         // the arguments of plot_boundaries() in R
Results plot_importance_matrix(const Model& model, const Arguments& arguments, const Caller& caller);  // those of plot_importance_matrix()
Results plot_interactions(const Model& model, const Arguments& arguments, const Caller& caller);       // num_bars, only_non_self_interactions
Results tree_picture(const Model& model, const Arguments& arguments, const Caller& caller);            // the arguments of illustrate_trees() for one tree
std::string tree_html(const Model& model, const Arguments& arguments, const Caller& caller);

// of results
Results plot_importance(const Results& importance, const Arguments& arguments);            // of Model::importance(). num_bars
Results plot_importance_test(const Results& test, const Arguments& arguments);             // of Model::importance_test()
Results plot_tuning(const Results& results, const Arguments& arguments);                   // of tune()
Results plot_rates(const Arguments& arguments);                                            // x, y, x_name, y_name: a ROC curve

}  // namespace api
}  // namespace yarf

#endif
