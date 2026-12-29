// The interface to R of yarf_rules.h
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_rules.h"

// min_frequency NaN: by cross-validation. The conditions are in one table, with the numbers of their rules and features from 1; is_level: for each feature, is it for a level of a factor?
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_extract_rules(SEXP forest, int depth, int num_quantiles, int num_trees, int max_rules, double min_frequency, int num_folds, std::vector<bool> is_level, double seed, int num_cores) {
  yarf::RuleOptions options;
  options.depth = depth;
  options.num_quantiles = num_quantiles;
  options.num_trees = num_trees;
  options.max_rules = max_rules;
  options.min_frequency = min_frequency;
  options.num_folds = num_folds;
  options.seed = static_cast<std::int64_t>(seed);
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  const yarf::RuleList list = yarf::extract_rules(model, options, num_cores, [] { Rcpp::checkUserInterrupt(); });
  std::vector<std::string> text;
  std::vector<double> frequency, weight, if_true, if_false, value;
  std::vector<int> num_true, rule, feature;
  std::vector<bool> below, missing_holds;
  const std::vector<char> levels(is_level.begin(), is_level.end());
  for (std::size_t r = 0; r < list.rules.size(); r++) {
    const yarf::Rule& one = list.rules[r];
    text.push_back(yarf::text_of(one, model.data().feature_names, levels));
    frequency.push_back(one.frequency);
    weight.push_back(one.weight);
    if_true.push_back(one.if_true);
    if_false.push_back(one.if_false);
    num_true.push_back(one.num_true);
    for (const yarf::Condition& condition : one.conditions) {
      rule.push_back(static_cast<int>(r) + 1);
      feature.push_back(condition.feature + 1);
      value.push_back(condition.value);
      below.push_back(condition.below);
      missing_holds.push_back(condition.missing_holds);
    }
  }
  Rcpp::CharacterVector texts(text.begin(), text.end());
  for (R_xlen_t i = 0; i < texts.size(); i++) {
    texts[i] = Rf_mkCharCE(text[i].c_str(), CE_UTF8);
  }
  std::vector<double> tried_frequency, unexplained, stability;
  std::vector<int> num_rules;
  for (const yarf::RuleList::Tried& one : list.tried) {
    tried_frequency.push_back(one.min_frequency);
    num_rules.push_back(one.num_rules);
    unexplained.push_back(one.unexplained);
    stability.push_back(one.stability);
  }
  return Rcpp::List::create(
      Rcpp::_["rules"] = Rcpp::DataFrame::create(Rcpp::_["rule"] = texts, Rcpp::_["frequency"] = frequency, Rcpp::_["weight"] = weight, Rcpp::_["if_true"] = if_true, Rcpp::_["if_false"] = if_false,
                                                 Rcpp::_["num_true"] = num_true, Rcpp::_["stringsAsFactors"] = false),
      Rcpp::_["conditions"] = Rcpp::DataFrame::create(Rcpp::_["rule"] = rule, Rcpp::_["feature"] = feature, Rcpp::_["value"] = value, Rcpp::_["below"] = below, Rcpp::_["missing_holds"] = missing_holds),
      Rcpp::_["constant"] = list.constant, Rcpp::_["min_frequency"] = list.min_frequency, Rcpp::_["penalty"] = list.penalty, Rcpp::_["chosen"] = list.chosen + 1,
      Rcpp::_["tried"] = Rcpp::DataFrame::create(Rcpp::_["min_frequency"] = tried_frequency, Rcpp::_["num_rules"] = num_rules, Rcpp::_["unexplained"] = unexplained, Rcpp::_["stability"] = stability));
}

// The predictions for the rows of X, and whether each rule holds for them: rows x rules
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_predict_rules(Rcpp::DataFrame rules, Rcpp::DataFrame conditions, double constant, Rcpp::NumericMatrix X) {
  yarf::RuleList list;
  list.constant = constant;
  const Rcpp::NumericVector weight = rules["weight"], if_true = rules["if_true"], if_false = rules["if_false"], value = conditions["value"];
  const Rcpp::IntegerVector rule = conditions["rule"], feature = conditions["feature"];
  const Rcpp::LogicalVector below = conditions["below"], missing_holds = conditions["missing_holds"];
  list.rules.resize(weight.size());
  for (R_xlen_t r = 0; r < weight.size(); r++) {
    list.rules[r].weight = weight[r];
    list.rules[r].if_true = if_true[r];
    list.rules[r].if_false = if_false[r];
  }
  for (R_xlen_t c = 0; c < rule.size(); c++) {
    if (rule[c] < 1 || rule[c] > weight.size() || feature[c] < 1 || feature[c] > X.ncol()) {
      Rcpp::stop("a condition is for a rule or a feature that does not exist");
    }
    list.rules[rule[c] - 1].conditions.push_back(yarf::Condition{feature[c] - 1, value[c], below[c] != 0, missing_holds[c] != 0});
  }
  Rcpp::NumericVector y_hat(X.nrow());
  Rcpp::LogicalMatrix holds(X.nrow(), static_cast<int>(list.rules.size()));
  std::vector<double> x(X.ncol());
  for (int i = 0; i < X.nrow(); i++) {
    for (int j = 0; j < X.ncol(); j++) {
      x[j] = X(i, j);
    }
    y_hat[i] = list.predict(x.data());
    for (std::size_t r = 0; r < list.rules.size(); r++) {
      const std::vector<yarf::Condition>& all = list.rules[r].conditions;
      holds(i, static_cast<int>(r)) = std::all_of(all.begin(), all.end(), [&x](const yarf::Condition& condition) { return condition.holds(x[condition.feature]); });
    }
  }
  return Rcpp::List::create(Rcpp::_["y_hat"] = y_hat, Rcpp::_["holds"] = holds);
}
