// SHAP values: how much each feature has moved a prediction
#ifndef YARF_SHAP_H
#define YARF_SHAP_H

#include "yarf_forest.h"

namespace yarf {

// The Shapley values of the features for each row (Lundberg et al. 2020, From local explanations to global understanding with explainable AI for trees,
// https://doi.org/10.1038/s42256-019-0138-9), exact, of their "path-dependent" kind. The value of a set of features S is the prediction when only these are known: where a node splits on another one,
// both daughters count, by their shares of the sample of the tree. With weights of the observations, by their shares of the weights.
//
// The players are the columns of the original data (TrainingData::feature_groups), so a factor is one player and not one for each level. A split on whether a value is missing belongs to its column.
//
// What is explained is the mean over the trees: of the predictions in a regression, and of the shares of the classes among the observations in the leaf in a classification, which are the probabilities of the classes.
struct ShapValues {
  int num_players = 0, num_outputs = 1;  // outputs: 1, or the classes
  std::vector<double> values;            // rows x players x outputs, column-major
  std::vector<double> baseline;          // of each output: the prediction without any feature. With the values of a row it adds up to the prediction.
};

// X: n_star x p, column-major. num_classes: 0 for a regression. Throws std::invalid_argument for forests that are no mean of numbers in the leaves (custom functions for the predictions, for predictions of
// several numbers or for the aggregation), and for custom splits that use several columns.
ShapValues shap_values(ForestModel& model, const double* X, int n_star, int num_classes, int num_threads, const Poll& poll);

}  // namespace yarf

#endif
