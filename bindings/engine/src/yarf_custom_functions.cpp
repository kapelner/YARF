// The custom functions and their source: see yarf_custom_functions.h
#include "yarf_forest.h"

#include "yarf_custom_functions.h"
#include "yarf_javascript.h"

#include <cctype>

namespace yarf {

const std::vector<CustomFunctionSpec>& custom_function_specs() {
  // hook, argument, function, parameters, body. The parameters must be those of the member of Hooks in YARF.h.
  static const std::vector<CustomFunctionSpec> specs = {
      {"prepare_tree", "prepare_tree_script", "prepareTree",
       "yarf::Tree& tree, yarf::Forest& forest",
       "%s::prepareTree(tree, forest);"},
      {"mtry", "mtry_script", "tryVars",
       "yarf::Node& node, std::vector<int>& result",
       "yarf::copy_result(%s::tryVars(node), result);"},
      {"split_vals", "split_vals_script", "tryVals",
       "yarf::Node& node, int j, std::vector<double>& result",
       "yarf::copy_result(%s::tryVals(node, j), result);"},
      {"make_node_to_leaf", "make_node_to_leaf_script", "makeNodeIntoLeaf",
       "yarf::Node& node, bool& result",
       "result = %s::makeNodeIntoLeaf(node);"},
      {"cost_single_node", "cost_single_node_calc_script", "nodeCost",
       "yarf::Node& node, double& result",
       "result = %s::nodeCost(node);"},
      {"cost_both_children", "cost_both_children_calc_script", "totalChildrenCost",
       "yarf::Node& left, yarf::Node& right, double& result",
       "result = %s::totalChildrenCost(left, right);"},
      {"node_assign", "node_assign_script", "assignYhatToNode",
       "yarf::Node& node, std::vector<double>& result",
       "yarf::copy_result(%s::assignYhatToNode(node), result);"},
      {"leaf_predict", "leaf_predict_script", "predictAtLeaf",
       "const yarf::Node& leaf, const double* x, int p, std::vector<double>& result",
       "const Eigen::VectorXd values = Eigen::Map<const Eigen::VectorXd>(x, p); yarf::copy_result(%s::predictAtLeaf(leaf, values), result);"},
      {"after_node_birth", "after_node_birth_function_script", "nodeAfterNodeBirth",
       "yarf::Node& node",
       "%s::nodeAfterNodeBirth(node);"},
      {"missing_direction", "missing_direction_script", "missingDirection",
       "yarf::Node& node, int j, double split_value, int& result",
       "result = %s::missingDirection(node, j, split_value);"},
      {"split_candidates", "split_candidates_script", "trySplits",
       "yarf::Node& node, std::vector<yarf::CustomSplit>& result",
       "result = %s::trySplits(node);"},
      {"split_direction", "split_direction_script", "goesRight",
       "const double* rows, int p, int num_rows, const yarf::CustomSplit& split, char* right",
       "for (int i = 0; i < num_rows; i++) {\n"
       "      const Eigen::Map<const Eigen::VectorXd> x(rows + static_cast<std::size_t>(i) * p, p);\n"
       "      right[i] = %s::goesRight(x, split) ? 1 : 0;\n    }"},
      {"choose_split", "choose_split_script", "chooseSplit",
       "yarf::Node& node, const yarf::Candidates& candidates, int& result",
       "result = %s::chooseSplit(node, candidates);"},
      {"split_priority", "split_priority_script", "splitPriority",
       "yarf::Node& node, const yarf::Candidate& split, double& result",
       "result = %s::splitPriority(node, split);"},
      {"converged", "convergence_script", "hasConverged",
       "const double* costs, int num, yarf::Forest& forest, bool& result",
       "Eigen::VectorXd oob_costs = Eigen::Map<const Eigen::VectorXd>(costs, num); result = %s::hasConverged(oob_costs, forest);"},
      {"aggregation", "aggregation_script", "aggregateYhatsIntoOneYhat",
       "const double* y_hats, int num_used, int num_outputs, const double* x, int p, int row, const int* trees, "
       "const yarf::Node* const* leaves, yarf::Forest& forest, std::vector<double>& result",
       "auto f = [](auto&&... a) -> decltype(%s::aggregateYhatsIntoOneYhat(a...)) { return %s::aggregateYhatsIntoOneYhat(a...); };\n"
       "    yarf::call_aggregation(f, y_hats, num_used, num_outputs, x, p, row, trees, leaves, forest, result);"},
      {"oob_cost", "oob_cost_calculation_script", "oobCost",
       "const double* y_hat, int num_outputs, double y, int row, const yarf::TrainingData& data, double& result",
       "auto f = [](auto&&... a) -> decltype(%s::oobCost(a...)) { return %s::oobCost(a...); };\n"
       "    result = yarf::call_oob_cost(f, y_hat, num_outputs, y, row, data);"},
      {"prune_if", "prune_if_script", "pruneIf",
       "yarf::Node& node, bool& result",
       "result = %s::pruneIf(node);"},
      {"prox_single_node", "prox_single_node_calc_script", "proxNodeCost",
       "yarf::Node& node, double& result",
       "result = %s::proxNodeCost(node);"},
      {"print_at_split_node", "print_at_split_node_script", "printAtSplitNode",
       "yarf::Node& node, std::string& result",
       "result = %s::printAtSplitNode(node);"},
      {"print_at_leaf", "print_at_leaf_script", "printAtLeaf",
       "yarf::Node& node, std::string& result",
       "result = %s::printAtLeaf(node);"},
      {"predict_if", "predict_if_script", "predictIf",
       "yarf::Node& leaf, bool& result",
       "result = %s::predictIf(leaf);"}};
  return specs;
}

const CustomFunctionSpec& custom_function_spec(const std::string& hook) {
  for (const CustomFunctionSpec& spec : custom_function_specs()) {
    if (hook == spec.hook) {
      return spec;
    }
  }
  throw std::invalid_argument("there is no custom function called " + hook);
}

// all hooks
#define YARF_ALL_HOOKS(HOOK) \
  HOOK(prepare_tree) HOOK(mtry) HOOK(split_vals) HOOK(make_node_to_leaf) HOOK(cost_single_node) HOOK(cost_both_children) \
  HOOK(node_assign) HOOK(leaf_predict) HOOK(after_node_birth) HOOK(missing_direction) HOOK(split_candidates) HOOK(split_direction) \
  HOOK(choose_split) HOOK(split_priority) HOOK(converged) HOOK(aggregation) HOOK(oob_cost) HOOK(prune_if) HOOK(prox_single_node) \
  HOOK(print_at_split_node) HOOK(print_at_leaf) HOOK(predict_if)

void copy_hook(Hooks& to, const Hooks& from, const std::string& hook) {
#define YARF_COPY(name)   \
  if (hook == #name) {    \
    to.name = from.name;  \
    return;               \
  }
  YARF_ALL_HOOKS(YARF_COPY)
#undef YARF_COPY
  throw std::invalid_argument("there is no custom function called " + hook);
}

#define YARF_COUNT(name) +1
static_assert(sizeof(Hooks) == (0 YARF_ALL_HOOKS(YARF_COUNT)) * sizeof(Hook<Node&>), "YARF_ALL_HOOKS must have every member of Hooks");
#undef YARF_COUNT

bool any_hook(const Hooks& hooks) {
#define YARF_IS_SET(name) hooks.name != nullptr ||
  return YARF_ALL_HOOKS(YARF_IS_SET) false;
#undef YARF_IS_SET
}

namespace {

bool is_space(char c) { return std::isspace(static_cast<unsigned char>(c)) != 0; }
bool is_word(char c) { return std::isalnum(static_cast<unsigned char>(c)) != 0 || c == '_'; }

std::size_t skip_spaces(const std::string& code, std::size_t at) {
  while (at < code.size() && is_space(code[at])) {
    at++;
  }
  return at;
}

// Is there `name (` as a whole word? Comments and strings count too: this only gives an early message, and the compiler has the last word.
bool has_function(const std::string& code, const std::string& name) {
  for (std::size_t at = code.find(name); at != std::string::npos; at = code.find(name, at + 1)) {
    const std::size_t next = skip_spaces(code, at + name.size());
    if ((at == 0 || !is_word(code[at - 1])) && next < code.size() && code[next] == '(') {
      return true;
    }
  }
  return false;
}

// is there a line that begins with `function name(`?
bool is_javascript(const std::string& code) {
  const std::string keyword = "function";
  for (std::size_t at = code.find(keyword); at != std::string::npos; at = code.find(keyword, at + 1)) {
    std::size_t before = at;
    while (before > 0 && is_space(code[before - 1]) && code[before - 1] != '\n') {
      before--;
    }
    if (before > 0 && code[before - 1] != '\n') {
      continue;
    }
    const std::size_t name = skip_spaces(code, at + keyword.size());
    std::size_t end = name;
    while (end < code.size() && is_word(code[end])) {
      end++;
    }
    const std::size_t next = skip_spaces(code, end);
    if (name > at + keyword.size() && end > name && next < code.size() && code[next] == '(') {
      return true;
    }
  }
  return false;
}

// #include, or a comment // [[...]] with which some compilers of custom functions, as Rcpp, are told what they need
bool belongs_outside(const std::string& line) {
  std::size_t at = skip_spaces(line, 0);
  if (line.compare(at, 1, "#") == 0) {
    at = skip_spaces(line, at + 1);
    return line.compare(at, 7, "include") == 0 && (at + 7 == line.size() || !is_word(line[at + 7]));
  }
  return line.compare(at, 2, "//") == 0 && line.compare(skip_spaces(line, at + 2), 2, "[[") == 0;
}

// The code without the lines that belong outside, which are added to `outside` unless they are there. They leave empty lines, so
// that the messages of the compiler have the right line numbers.
std::string take_out(const std::string& code, std::vector<std::string>& outside) {
  std::string rest;
  for (std::size_t begin = 0; begin < code.size();) {
    const std::size_t end = std::min(code.find('\n', begin), code.size());
    const std::string line = code.substr(begin, end - begin);
    if (belongs_outside(line)) {
      if (std::find(outside.begin(), outside.end(), line) == outside.end()) {
        outside.push_back(line);
      }
    } else {
      rest += line;
    }
    rest += '\n';
    begin = end + 1;
  }
  return rest.empty() ? "\n" : rest;
}

}  // namespace

void check_script(const std::string& code, const std::string& argument, const char* function) {
  if (is_javascript_code(code)) {  // set_javascript_hook() sees whether it is a function
    if (function != nullptr && code.find(function) == std::string::npos) {
      throw std::invalid_argument("'" + argument + "' must contain the JavaScript function " + function + "()");
    }
    return;
  }
  if (is_javascript(code)) {
    throw std::invalid_argument("'" + argument + "' looks like JavaScript. Give it as js(\"...\"), or write it in C++");
  }
  if (function != nullptr && !has_function(code, function)) {
    throw std::invalid_argument("'" + argument + "' must contain the C++ function " + function + "()");
  }
}

std::string fill_in(const std::string& body, const std::string& name_space) {
  std::string result;
  std::size_t begin = 0;
  for (std::size_t at = body.find("%s"); at != std::string::npos; at = body.find("%s", begin)) {
    result += body.substr(begin, at - begin) + name_space;
    begin = at + 2;
  }
  return result + body.substr(begin);
}

std::string custom_functions_source(const std::vector<CustomScript>& scripts, const std::string& shared_scripts,
                                    const std::string& header_hash) {
  std::vector<std::string> outside;
  std::string shared, code, hooks;
  if (!shared_scripts.empty()) {
    shared = "#line 1 \"shared_scripts\"\n" + take_out(shared_scripts, outside);
  }
  for (const CustomScript& script : scripts) {
    const CustomFunctionSpec& spec = custom_function_spec(script.hook);
    const std::string name_space = "yarf_" + script.hook;
    code += "namespace " + name_space + " {\n#line 1 \"" + spec.argument + "\"\n" + take_out(script.code, outside) + "}\n";
    hooks += "static void yarf_hook_" + script.hook + "(" + spec.parameters + ", std::string& error) noexcept {\n" +
             "  yarf::guard(error, [&] { " + fill_in(spec.body, name_space) + " });\n}\n";
  }
  // The same numbers on every computer, whatever flags the compiler is called with: no multiply-add is fused, and Eigen adds up in the order of
  // the elements, not in one that depends on the width of the processor's registers. All of it must come before the first include.
  std::string source = "// YARF.h " + header_hash +
                       "\n#if defined(__clang__)\n#pragma clang fp contract(off)\n#elif defined(__GNUC__)\n#pragma GCC optimize(\"fp-contract=off\")\n#endif\n"
                       "#ifndef EIGEN_DONT_VECTORIZE\n#define EIGEN_DONT_VECTORIZE\n#endif\n#include <YARF.h>\n";
  for (const std::string& line : outside) {
    source += line + "\n";
  }
  return source +
         "using Eigen::MatrixXd; using Eigen::VectorXd;\n"
         "using yarf::Candidate; using yarf::Candidates; using yarf::CustomSplit; "
         "using yarf::Query; using yarf::TrainingData; using yarf::Tree;\n"
         "using yarf::Forest; using yarf::Node; using yarf::is_missing; using yarf::median; using yarf::percentile;\n" +
         shared + code + "#line 1 \"YARF\"\n" + hooks;
}

}  // namespace yarf
