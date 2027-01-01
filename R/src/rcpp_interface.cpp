// All that R needs of the engine: R's values to those of the C++ interface (yarf_value.hpp) and back, and one function that calls the functions of the interface by their names. The interface checks the arguments.
#include "yarf_forest.h"

#include "rcpp_interface.h"
#include "yarf_models.hpp"
#include "yarf_plots.hpp"

#include <functional>
#include <map>

using yarf::api::Arguments;
using yarf::api::Caller;
using yarf::api::Model;
using yarf::api::Results;
using yarf::api::Value;

namespace yarf_r {

namespace {

std::vector<std::string> texts_from(SEXP x) {
  std::vector<std::string> texts;
  for (R_xlen_t i = 0; i < Rf_xlength(x); i++) {
    texts.push_back(Rf_translateCharUTF8(STRING_ELT(x, i)));
  }
  return texts;
}

SEXP texts_to(const std::vector<std::string>& texts) {
  Rcpp::CharacterVector result(texts.size());
  for (std::size_t i = 0; i < texts.size(); i++) {
    result[i] = Rf_mkCharLenCE(texts[i].data(), static_cast<int>(texts[i].size()), CE_UTF8);
  }
  return result;
}

template <int TYPE>
std::vector<double> numbers_from(SEXP from) {
  const Rcpp::Vector<TYPE> x(from);
  std::vector<double> numbers(x.begin(), x.end());
  for (std::size_t i = 0; i < numbers.size(); i++) {
    if (TYPE != REALSXP && x[i] == NA_INTEGER) {
      numbers[i] = yarf::MISSING;
    }
  }
  return numbers;
}

Value factor_from(SEXP x) {
  const Rcpp::CharacterVector levels = Rf_getAttrib(x, R_LevelsSymbol);
  std::vector<double> codes = numbers_from<INTSXP>(x);
  // addNA() makes a level of the missing values
  std::vector<std::string> names;
  std::vector<double> place;
  for (R_xlen_t l = 0; l < levels.size(); l++) {
    const SEXP level = STRING_ELT(levels, l);
    place.push_back(level == NA_STRING ? yarf::MISSING : static_cast<double>(names.size()));
    if (level != NA_STRING) {
      names.push_back(Rf_translateCharUTF8(level));
    }
  }
  for (double& code : codes) {
    code = yarf::is_missing(code) ? code : place.at(static_cast<std::size_t>(code) - 1);
  }
  return Value::factor(std::move(codes), std::move(names), Rf_inherits(x, "ordered"));
}

}  // namespace

Value value_from(SEXP x) {
  Value value;
  if (Rf_isFactor(x)) {
    value = factor_from(x);
  } else {
    switch (TYPEOF(x)) {
      case NILSXP: return value;
      case LGLSXP: value = Value::array(Value::Kind::FLAG, numbers_from<LGLSXP>(x)); break;
      case INTSXP: value = Value::array(Value::Kind::WHOLE, numbers_from<INTSXP>(x)); break;
      case REALSXP: value = Value::numbers_of(numbers_from<REALSXP>(x)); break;
      case STRSXP: value = Value::texts_of(texts_from(x)); break;
      case VECSXP: {
        value = Value::list();
        const SEXP names = Rf_getAttrib(x, R_NamesSymbol);
        for (R_xlen_t i = 0; i < Rf_xlength(x); i++) {
          value.add(Rf_isNull(names) ? "" : Rf_translateCharUTF8(STRING_ELT(names, i)), value_from(VECTOR_ELT(x, i)));
        }
        return value;
      }
      default: Rcpp::stop("an argument is of the type '%s', which YARF cannot use", Rf_type2char(TYPEOF(x)));
    }
  }
  const SEXP names = Rf_getAttrib(x, R_NamesSymbol), dim = Rf_getAttrib(x, R_DimSymbol);
  if (!Rf_isNull(names)) {
    value.set_names(texts_from(names));
  }
  if (Rf_length(dim) > 1) {
    std::vector<std::vector<std::string>> dim_names;
    const SEXP of_dims = Rf_getAttrib(x, R_DimNamesSymbol);
    for (R_xlen_t d = 0; d < Rf_xlength(of_dims); d++) {
      dim_names.push_back(texts_from(VECTOR_ELT(of_dims, d)));
    }
    value.set_dim(Rcpp::as<std::vector<int>>(dim), dim_names);
  }
  return value;
}

namespace {

SEXP array_to(const Value& value) {
  const std::vector<double>& numbers = value.numbers();
  switch (value.kind()) {
    case Value::Kind::NUMBER: {
      Rcpp::NumericVector result(numbers.begin(), numbers.end());
      for (double& x : result) {
        x = std::isnan(x) ? NA_REAL : x;
      }
      return result;
    }
    case Value::Kind::FLAG: {
      Rcpp::LogicalVector result(numbers.size());
      std::transform(numbers.begin(), numbers.end(), result.begin(), [](double x) { return std::isnan(x) ? NA_LOGICAL : x != 0; });
      return result;
    }
    case Value::Kind::TEXT: return texts_to(value.texts());
    default: break;
  }
  if (value.kind() == Value::Kind::WHOLE && std::any_of(numbers.begin(), numbers.end(), [](double x) { return std::abs(x) > std::numeric_limits<int>::max(); })) {
    return Rcpp::NumericVector(numbers.begin(), numbers.end());
  }
  const int first = value.kind() == Value::Kind::WHOLE ? 0 : 1;  // R counts from 1
  Rcpp::IntegerVector result(numbers.size());
  std::transform(numbers.begin(), numbers.end(), result.begin(), [first](double x) { return std::isnan(x) ? NA_INTEGER : static_cast<int>(x) + first; });
  if (value.is_factor()) {
    result.attr("levels") = texts_to(value.levels());
    result.attr("class") = value.is_ordered() ? Rcpp::CharacterVector::create("ordered", "factor") : Rcpp::CharacterVector::create("factor");
  }
  return result;
}

}  // namespace

SEXP value_to(const Value& value) {
  if (value.is_none()) {
    return R_NilValue;
  }
  const bool named = std::any_of(value.names().begin(), value.names().end(), [](const std::string& name) { return !name.empty(); });
  if (value.is_list()) {
    Rcpp::List result(value.size());
    for (std::size_t i = 0; i < value.size(); i++) {
      result[i] = value_to(value.items()[i]);
    }
    if (named) {
      result.names() = texts_to(value.names());
    }
    return result;
  }
  Rcpp::RObject result = array_to(value);
  if (!value.dim().empty()) {
    result.attr("dim") = Rcpp::wrap(value.dim());
    if (!value.dim_names().empty()) {
      Rcpp::List names(value.dim().size());
      for (std::size_t d = 0; d < value.dim_names().size(); d++) {
        if (!value.dim_names()[d].empty()) {
          names[d] = texts_to(value.dim_names()[d]);
        }
      }
      result.attr("dimnames") = names;
    }
  } else if (named) {
    result.attr("names") = texts_to(value.names());
  }
  return result;
}

const Model& model_of(SEXP pointer) {
  if (TYPEOF(pointer) != EXTPTRSXP || R_ExternalPtrAddr(pointer) == nullptr) {
    Rcpp::stop("this forest is not in memory");
  }
  return *static_cast<Model*>(R_ExternalPtrAddr(pointer));
}

namespace {

typedef Rcpp::XPtr<Model, Rcpp::PreserveStorage, Rcpp::standard_delete_finalizer<Model>, true> ModelPointer;  // true: also at the end of the session, which stops the threads

SEXP pointer_to(Model model) { return ModelPointer(new Model(std::move(model))); }

Arguments arguments_from(const Rcpp::List& list) {
  Arguments arguments;
  arguments.first_index = 1;
  const Value values = value_from(list);
  for (std::size_t i = 0; i < values.size(); i++) {
    if (values.names()[i].empty()) {
      Rcpp::stop("All arguments but the first ones need their names.");
    }
    arguments.set(values.names()[i], values.items()[i]);
  }
  return arguments;
}

// caller: what caller_for() in R returns. Its functions run on R's main thread
Caller caller_from(const Rcpp::List& from) {
  Caller caller;
  caller.num_threads = Rcpp::as<int>(from["num_cores"]);
  caller.poll = [] { Rcpp::checkUserInterrupt(); };
  const Rcpp::Function print = from["print"], note = from["note"], warn = from["warn"], draw_seed = from["draw_seed"], show = from["show"];
  caller.print = [print](const std::string& text) { print(texts_to({text})); };
  caller.note = [note](const std::string& text) { note(texts_to({text})); };
  caller.warn = [warn](const std::string& text) { warn(texts_to({text})); };
  caller.draw_seed = [draw_seed] { return Rcpp::as<double>(draw_seed()); };
  caller.show = [show](const std::string& text) { show(texts_to({text})); };
  if (!Rf_isNull(from["on_step"])) {
    const Rcpp::Function on_step = from["on_step"];
    caller.on_step = [on_step](const std::string& what, const Results& results) { on_step(what, value_to(results)); };
  }
  if (!Rf_isNull(from["toolchain"])) {
    const Rcpp::List toolchain = from["toolchain"];
    caller.compiler = Rcpp::as<std::string>(toolchain["compiler"]);
    caller.depends = Rcpp::as<std::vector<std::string>>(toolchain["depends"]);
    caller.include_dirs = {Rcpp::as<std::string>(toolchain["header_dir"])};
    caller.cache_dir = Rcpp::as<std::string>(toolchain["cache_dir"]);
    caller.temp_dir = Rcpp::as<std::string>(toolchain["temp_dir"]);
    caller.animate = Rcpp::as<bool>(toolchain["animate"]);
  }
  return caller;
}

// a new model for R: a pointer and what is known of it
Value no_value() { return Value(); }

typedef std::function<Value(const Model&, const Arguments&, const Caller&)> OfModel;

// the functions of a model that return a value, by the names that R calls them
const std::map<std::string, OfModel>& functions_of_model() {
#define YARF_PLAIN(name) {#name, [](const Model& m, const Arguments&, const Caller&) -> Value { return m.name(); }}
#define YARF_WITH_ARGUMENTS(name) {#name, [](const Model& m, const Arguments& a, const Caller&) -> Value { return m.name(a); }}
#define YARF_FULL(name) {#name, [](const Model& m, const Arguments& a, const Caller& c) -> Value { return m.name(a, c); }}
#define YARF_PLOT(name) {#name, [](const Model& m, const Arguments& a, const Caller& c) -> Value { return yarf::api::name(m, a, c); }}
  static const std::map<std::string, OfModel> functions = {
      YARF_PLAIN(status), YARF_PLAIN(update_counts), YARF_FULL(progress), YARF_FULL(finish), YARF_FULL(convergence), YARF_FULL(validation_results), YARF_FULL(test_results), YARF_PLAIN(describe), YARF_PLAIN(data), YARF_PLAIN(features), YARF_PLAIN(responses), YARF_PLAIN(other_indices), YARF_PLAIN(corrections), YARF_PLAIN(tree_sizes),
      YARF_WITH_ARGUMENTS(validation_rows), YARF_WITH_ARGUMENTS(variable_counts), YARF_WITH_ARGUMENTS(interaction_counts), YARF_WITH_ARGUMENTS(tree_nodes),
      YARF_WITH_ARGUMENTS(tree_samples), YARF_WITH_ARGUMENTS(node_rows), YARF_WITH_ARGUMENTS(compare_nodes),
      YARF_FULL(predict), YARF_FULL(predict_if), YARF_FULL(predict_all_trees), YARF_FULL(node_ids), YARF_FULL(oob_results), YARF_FULL(shrink), YARF_FULL(prune), YARF_FULL(importance), YARF_FULL(importance_test),
      YARF_FULL(interactions), YARF_FULL(prevalence), YARF_FULL(select), YARF_FULL(rules), YARF_FULL(proximity), YARF_FULL(outliers), YARF_FULL(map), YARF_FULL(paths),
      YARF_PLOT(plot_diagnostics), YARF_PLOT(plot_calibration), YARF_PLOT(plot_split_values), YARF_PLOT(plot_first_depths), YARF_PLOT(plot_boundaries), YARF_PLOT(plot_importance_matrix), YARF_PLOT(plot_interactions),
      YARF_PLOT(tree_picture),
      {"tree_html", [](const Model& m, const Arguments& a, const Caller& c) { return Value::text(yarf::api::tree_html(m, a, c)); }},
      {"bootstrap_indices", [](const Model& m, const Arguments& a, const Caller&) { return m.bootstrap_indices(a.has("num_trees") ? static_cast<int>(a.find("num_trees")->as_number()) : -1); }},
      {"samples_are_drawn", [](const Model& m, const Arguments&, const Caller&) { return Value::flag(m.samples_are_drawn()); }},
      {"feature_columns", [](const Model& m, const Arguments&, const Caller&) { return Value::array(Value::Kind::INDEX, m.feature_columns()); }},
      {"new_features", [](const Model& m, const Arguments& a, const Caller& c) { return m.new_features(a.all().at("new_data"), c); }},
      {"predict_rules", [](const Model& m, const Arguments& a, const Caller& c) {
         Arguments others = a;
         others.remove("rules");
         return m.predict_rules(a.all().at("rules"), others, c);
       }},
      {"summary", [](const Model& m, const Arguments& a, const Caller&) { return Value::text(m.summary(a.all())); }},
      {"wait", [](const Model& m, const Arguments&, const Caller& c) { return m.wait(c), no_value(); }},
      {"stop", [](const Model& m, const Arguments&, const Caller&) { return m.stop(), no_value(); }},
      {"track_oob_costs", [](const Model& m, const Arguments& a, const Caller&) { return m.track_oob_costs(a.all().at("on").as_flag()), no_value(); }},
      {"set_custom_functions", [](const Model& m, const Arguments& a, const Caller& c) { return m.set_custom_functions(a, c), no_value(); }},
  };
#undef YARF_PLAIN
#undef YARF_WITH_ARGUMENTS
#undef YARF_FULL
#undef YARF_PLOT
  return functions;
}

Model corrected(SEXP pointer, SEXP corrections) {
  Model model = model_of(pointer);  // it shares the trees
  if (!Rf_isNull(corrections)) {
    model.set_corrections(value_from(corrections));
  }
  return model;
}

}  // namespace
}  // namespace yarf_r

// Calls the function `what` of a model. corrections: the components `calibration` and `threshold` that this copy of the model has in R, or NULL
// [[Rcpp::export(rng = false)]]
SEXP cpp_of_model(std::string what, SEXP model, SEXP corrections, Rcpp::List arguments, Rcpp::List caller) {
  const auto& functions = yarf_r::functions_of_model();
  const auto found = functions.find(what);
  if (found == functions.end()) {
    Rcpp::stop("the interface has no function %s", what);
  }
  return yarf_r::value_to(found->second(yarf_r::corrected(model, corrections), yarf_r::arguments_from(arguments), yarf_r::caller_from(caller)));
}

// The functions that make a model return a pointer to it. models: those it is made from, and for each its corrections, as in cpp_of_model()
// [[Rcpp::export(rng = false)]]
SEXP cpp_new_model(std::string what, Rcpp::List models, Rcpp::List corrections, Rcpp::List arguments, Rcpp::List caller) {
  const Arguments a = yarf_r::arguments_from(arguments);
  const Caller c = yarf_r::caller_from(caller);
  const std::map<std::string, Model (*)(const Arguments&, const Caller&)> from_data = {{"fit", Model::fit}, {"fit_bag", Model::fit_bag}, {"fit_tree", Model::fit_tree}, {"prepare", Model::prepare}};
  if (from_data.count(what) > 0) {
    return yarf_r::pointer_to(from_data.at(what)(a, c));
  }
  if (what == "merge") {
    std::vector<Model> all;
    for (R_xlen_t i = 0; i < models.size(); i++) {
      all.push_back(yarf_r::corrected(models[i], corrections[i]));
    }
    return yarf_r::pointer_to(Model::merge(all, c));
  }
  const Model model = yarf_r::corrected(models[0], corrections[0]);
  return yarf_r::pointer_to(what == "duplicate" ? model.duplicate(a, c) : what == "add_trees" ? model.add_trees(a, c) : what == "update" ? model.update(a, c) : what == "calibrate" ? model.calibrate(a, c) : what == "threshold" ? model.threshold(a, c)
                            : throw std::logic_error("the interface makes no model by " + what));
}

// The whole model as bytes, with texts that only R needs
// [[Rcpp::export(rng = false)]]
Rcpp::RawVector cpp_export_model(SEXP model, SEXP corrections, Rcpp::CharacterVector for_r) {
  std::map<std::string, std::string> texts;
  if (for_r.size() > 0) {
    const std::vector<std::string> names = yarf_r::texts_from(for_r.names()), values = yarf_r::texts_from(for_r);
    for (std::size_t i = 0; i < names.size(); i++) {
      texts[names[i]] = values[i];
    }
  }
  const std::vector<unsigned char> bytes = yarf_r::corrected(model, corrections).export_bytes(texts);
  return Rcpp::RawVector(bytes.begin(), bytes.end());
}

// a list with the pointer `model` and the texts `for_r`
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_import_model(Rcpp::RawVector bytes, Rcpp::List arguments, Rcpp::List caller) {
  std::map<std::string, std::string> texts;
  Model model = Model::import_bytes(bytes.begin(), static_cast<std::size_t>(bytes.size()), yarf_r::arguments_from(arguments), yarf_r::caller_from(caller), &texts);
  Rcpp::List for_r;
  for (const auto& text : texts) {
    for_r.push_back(Rcpp::String(text.second, CE_UTF8), text.first);
  }
  return Rcpp::List::create(Rcpp::_["model"] = yarf_r::pointer_to(std::move(model)), Rcpp::_["for_r"] = for_r);
}

// Functions that fit several forests, and those that need no model. models: those it is made from, and for each its corrections, as in cpp_of_model()
// [[Rcpp::export(rng = false)]]
SEXP cpp_of_engine(std::string what, Rcpp::List models, Rcpp::List corrections, Rcpp::List arguments, Rcpp::List caller) {
  using namespace yarf::api;
  Arguments a = yarf_r::arguments_from(arguments);
  const Caller c = yarf_r::caller_from(caller);
  const auto results = [&a] {  // of a combined model, which R keeps
    const Value found = a.all().at("results");
    a.remove("results");
    return found;
  };
  const auto model = [&](int i) { return yarf_r::corrected(models[i], corrections[i]); };
  const auto with = [](std::initializer_list<Model> fitted, const Results& found) {
    Rcpp::List pointers;
    for (const Model& m : fitted) {
      pointers.push_back(yarf_r::pointer_to(m));
    }
    return Rcpp::List::create(Rcpp::_["models"] = pointers, Rcpp::_["results"] = yarf_r::value_to(found));
  };
  if (what == "boost") {
    const BoostedModel fitted = BoostedModel::fit(a, c);
    return with({fitted.first(), fitted.second()}, fitted.results());
  }
  if (what == "offset") {
    const OffsetModel fitted = OffsetModel::fit(a, c);
    return with({fitted.forest()}, fitted.results());
  }
  if (what == "ordinal") {
    const OrdinalModel fitted = OrdinalModel::fit(a, c);
    return with({fitted.forest()}, fitted.results());
  }
  if (what == "local_linear") {
    return yarf_r::value_to(LocalLinearModel::fit(model(0), a, c).results());
  }
  if (what == "isolation") {
    const IsolationModel fitted = IsolationModel::fit(a, c);
    return with({fitted.forest()}, fitted.results());
  }
  if (what == "causal") {
    const CausalModel fitted = CausalModel::fit(a, c);
    return with({fitted.forest()}, fitted.results());
  }
  if (what == "mixed") {
    const MixedModel fitted = MixedModel::fit(a, c);
    return with({fitted.forest()}, fitted.results());
  }
  if (what == "counts") {
    const CountsModel fitted = CountsModel::fit(a, c);
    return fitted.zero() ? with({fitted.zero(), fitted.counts()}, fitted.results()) : with({fitted.counts()}, fitted.results());
  }
  if (what == "tune") {
    const Tuned tuned = tune(a, c);
    return with({tuned.model}, tuned.results);
  }
  if (what == "predict_boosted" || what == "summary_boosted") {
    const Value found = results();
    const BoostedModel boosted = BoostedModel::assemble(model(0), model(1), found);
    return yarf_r::value_to(what == "predict_boosted" ? boosted.predict(a, c) : Value::text(boosted.summary()));
  }
  if (what == "predict_offset" || what == "summary_offset") {
    const Value found = results();
    const OffsetModel offset = OffsetModel::assemble(model(0), found);
    return yarf_r::value_to(what == "predict_offset" ? offset.predict(a, c) : Value::text(offset.summary()));
  }
  if (what == "predict_ordinal" || what == "summary_ordinal") {
    const Value found = results();
    const OrdinalModel ordinal = OrdinalModel::assemble(model(0), found);
    return yarf_r::value_to(what == "predict_ordinal" ? ordinal.predict(a, c) : Value::text(ordinal.summary()));
  }
  if (what == "predict_local_linear" || what == "summary_local_linear") {
    const Value found = results();
    const LocalLinearModel local = LocalLinearModel::assemble(model(0), found);
    return yarf_r::value_to(what == "predict_local_linear" ? local.predict(a, c) : Value::text(local.summary()));
  }
  if (what == "predict_isolation" || what == "summary_isolation") {
    const Value found = results();
    const IsolationModel isolation = IsolationModel::assemble(model(0), found);
    return yarf_r::value_to(what == "predict_isolation" ? isolation.predict(a, c) : Value::text(isolation.summary(a)));
  }
  if (what == "predict_causal" || what == "summary_causal" || what == "average_effect" || what == "heterogeneity") {
    const Value found = results();
    const CausalModel causal = CausalModel::assemble(model(0), found);
    return yarf_r::value_to(what == "predict_causal" ? causal.predict(a, c) : what == "average_effect" ? causal.average_effect(a, c) : what == "heterogeneity" ? causal.heterogeneity(a, c) : Value::text(causal.summary()));
  }
  if (what == "predict_mixed" || what == "summary_mixed") {
    const Value found = results();
    const MixedModel mixed = MixedModel::assemble(model(0), found);
    return yarf_r::value_to(what == "predict_mixed" ? mixed.predict(a, c) : Value::text(mixed.summary()));
  }
  if (what == "predict_counts" || what == "summary_counts") {
    const Value found = results();
    const CountsModel counts = CountsModel::assemble(models.size() == 2 ? model(0) : Model(), model(static_cast<int>(models.size()) - 1), found);
    return yarf_r::value_to(what == "predict_counts" ? counts.predict(a, c) : Value::text(counts.summary()));
  }
  if (what == "roc") {
    return yarf_r::value_to(roc(a, c));
  }
  if (what == "area_under_curve") {
    return Rcpp::wrap(area_under_curve(a));
  }
  if (what == "plot_rates") {
    return yarf_r::value_to(plot_rates(a));
  }
  if (what == "plot_importance" || what == "plot_importance_test" || what == "plot_tuning" || what == "summary_of_tuning") {
    const Value found = results();
    if (what == "summary_of_tuning") {
      return Rcpp::wrap(summary_of_tuning(found, a.has("num_rows") ? static_cast<int>(a.find("num_rows")->as_number()) : 5));
    }
    return yarf_r::value_to(what == "plot_importance" ? plot_importance(found, a) : what == "plot_tuning" ? plot_tuning(found, a) : plot_importance_test(found, a));
  }
  if (what == "compile_custom_functions") {
    return yarf_r::value_to(yarf::api::compile_custom_functions(a, c));
  }
  if (what == "forget_custom_functions") {
    yarf::api::forget_custom_functions();
    return R_NilValue;
  }
  const std::map<std::string, std::string (*)(const Results&, const Arguments&)> summaries = {
      {"summary_of_importance", summary_of_importance}, {"summary_of_interactions", summary_of_interactions}, {"summary_of_selection", summary_of_selection}, {"summary_of_rules", summary_of_rules}};
  if (summaries.count(what) > 0) {
    const Value found = results();
    return yarf_r::value_to(Value::text(summaries.at(what)(found, a)));
  }
  if (what == "summary_of_node") {
    return yarf_r::value_to(Value::text(summary_of_node(results())));
  }
  if (what == "model_fit_test") {
    return yarf_r::value_to(model_fit_test(a, c));
  }
  if (what == "javascript") {
    return yarf_r::value_to(Value::text(javascript(a.all().at("code").as_text())));
  }
  if (what == "shared_beginning") {
    return yarf_r::value_to(Value::text(shared_beginning(a.all().at("first").as_text(), a.all().at("second").as_text())));
  }
  if (what == "argument_names") {
    return yarf_r::value_to(Value::texts_of(argument_names()));
  }
  if (what == "custom_functions") {
    return yarf_r::value_to(custom_functions());
  }
  if (what == "build_info") {
    return yarf_r::value_to(build_info());
  }
  Rcpp::stop("the interface has no function %s", what);
}

// is this pointer dead, as after loading a model from a file?
// [[Rcpp::export(rng = false)]]
bool cpp_is_dead(SEXP model) { return TYPEOF(model) != EXTPTRSXP || R_ExternalPtrAddr(model) == nullptr; }
