// Custom functions in JavaScript: see yarf_javascript.h.
//
// From the bottom up: jumping out of a broken QuickJS (survives), the interpreter of a thread (Instance), numbers and objects in both directions
// (to_js, object_of, to_number etc.), the members of nodes, trees etc. (members), and a function for each hook (js_*).
//
// Who owns a JSValue: a function that returns one gives it to the caller, who must release it (Value does); a JSValueConst is only borrowed. An
// exception of JavaScript becomes the C++ exception Thrown, and no C++ exception may pass through a function of QuickJS.
#include "yarf_forest.h"
#include "yarf_javascript.h"

#include <atomic>
#include <csetjmp>
#include <exception>
#include <initializer_list>
#include <map>
#include <mutex>
#include <unordered_map>

#include "quickjs.h"

// what QuickJS calls instead of abort(): see yarf_quickjs.c
extern "C" [[noreturn]] void yarf_quickjs_abort();

namespace yarf {

const char* const JAVASCRIPT_MARK = "// language: JavaScript";

bool is_javascript_code(const std::string& code) { return code.compare(0, std::string(JAVASCRIPT_MARK).size(), JAVASCRIPT_MARK) == 0; }

bool javascript_can_fail_inside = false;

namespace {

// QuickJS has found an error in itself and cannot go on: it calls yarf_quickjs_abort(), which jumps back to survives(). A C++ exception would
// have to pass through the functions of QuickJS, which are C; with GCC on Windows that damages the heap if they are nested. The jump runs no
// destructors, so what the functions in between hold is lost, with the interpreter: nothing may touch it any more, and the thread gets a new one.
thread_local std::jmp_buf* way_back = nullptr;

#if defined(_WIN32) && defined(__x86_64__)
#define YARF_SETJMP(buffer) _setjmp(buffer, nullptr) /* without the frame, longjmp() does not unwind the stack */
#else
#define YARF_SETJMP(buffer) setjmp(buffer)
#endif

// f(), which may not throw. false: QuickJS gave up. Everything that calls QuickJS runs in one of these.
template <class F>
bool survives(F f) noexcept {
  std::jmp_buf here;
  std::jmp_buf* const before = way_back;
  if (YARF_SETJMP(here) != 0) {
    way_back = before;
    return false;
  }
  way_back = &here;
  f();
  way_back = before;
  return true;
}

const char* const BROKEN_MESSAGE = "the JavaScript engine has found an error in itself; please report this with your script";

// What a hook gets as its context
struct Script {
  std::string argument;  // of the user, for messages
  std::string function;
  std::string code;
  std::string shared;
};

// The code of the user, without the line of the mark, so that the numbers of the lines are right
std::string without_mark(const std::string& code) {
  return is_javascript_code(code) ? code.substr(std::min(code.find('\n'), code.size() - 1) + 1) : code;
}

// JavaScript has thrown: the exception waits in the context
struct Thrown {};

struct Instance;
// A call of a member: node.y_quantile(50), or reading or setting node.y_pred
struct Call {
  JSContext* ctx;
  Instance& instance;
  void* self;  // the object of the engine
  int argc;
  JSValueConst* argv;
};
typedef JSValue (*Member)(Call& call);
struct MemberSpec {
  const char* name;
  char kind;  // 'm': a method, 'g': the value of a field, 's': sets a field
  Member run;
};

// the classes that JavaScript sees, in the order of members(), RUN_MEMBER and CLASS_NAMES
enum ClassOf { NODE, TREE, FOREST, DATA, CANDIDATES, CANDIDATE, SPLIT, QUERY, RANDOM, NUM_CLASSES };

// An object of the engine in JavaScript. It may be used only during the call that made it: the engine may delete it later.
struct Handle {
  void* object;
  std::uint64_t call;
};

const std::vector<MemberSpec>& members(int of);  // of: a ClassOf

std::atomic<int> num_open{0};

// The interpreter of a thread, with a context of its own for each script
struct Instance {
  JSRuntime* runtime;
  JSClassID ids[NUM_CLASSES];
  std::uint64_t call = 1;  // the number of the current call
  // Of the current call: for Math.random(), and whether nodes and trees may be changed. Both only while the thread builds the tree, since
  // other threads may use a finished one at the same time.
  Random* rng = nullptr;
  bool writable = false;
  int depth = 0;  // how many hooks of this thread are being run, one inside the other
  struct Loaded {
    JSContext* ctx;
    JSValue function;    // that of the user
    int num_parameters;  // of it, which decides what aggregateYhatsIntoOneYhat() and oobCost() get
  };
  std::unordered_map<const Script*, Loaded> loaded;

  Instance();
  ~Instance() {
    for (auto& script : loaded) {
      JS_FreeValue(script.second.ctx, script.second.function);
      JS_FreeContext(script.second.ctx);
    }
    JS_FreeRuntime(runtime);
    num_open--;
  }
  Instance(const Instance&) = delete;
  Instance& operator=(const Instance&) = delete;
  // Runs the script the first time. std::invalid_argument if that fails
  const Loaded& load(const Script& script);
  // QuickJS measures its stack from where the interpreter was made, but R may call from deeper down. So the measure begins anew with each call from
  // outside. Hooks inside a hook share its room, as threads do not have more.
  void measure_stack_from_here() {
    if (depth == 0) {
      JS_UpdateStackTop(runtime);
    }
  }
};

// A plain pointer: GCC on Windows may free the thread_local memory of a thread before it runs the destructors of what is in there (GCC bugs
// 80816 and 83562). So close_javascript() does what a destructor would.
thread_local Instance* instance_of_thread = nullptr;

// that of this thread, made when it is first needed
Instance& instance() {
  if (instance_of_thread == nullptr) {
    instance_of_thread = new Instance();
  }
  return *instance_of_thread;
}

// Leaves the broken interpreter of the thread as it is
void leave_instance() {
  if (instance_of_thread == nullptr) {
    return;
  }
  static std::mutex mutex;
  static std::vector<Instance*>& left = *new std::vector<Instance*>();  // so that tools that look for leaks know them
  std::lock_guard<std::mutex> lock(mutex);
  left.push_back(instance_of_thread);
  instance_of_thread = nullptr;
  num_open--;
}

Instance& instance_of(JSContext* ctx) { return *static_cast<Instance*>(JS_GetRuntimeOpaque(JS_GetRuntime(ctx))); }

// a value that is released at the end of the block
class Value {
 public:
  Value(JSContext* ctx, JSValue value) : ctx_(ctx), value_(value) {
    if (JS_IsException(value)) {
      throw Thrown();
    }
  }
  ~Value() { JS_FreeValue(ctx_, value_); }
  Value(const Value&) = delete;
  Value& operator=(const Value&) = delete;
  JSValueConst get() const { return value_; }

 private:
  JSContext* ctx_;
  JSValue value_;
};

std::string text_of(JSContext* ctx, JSValueConst value) {
  const char* text = JS_ToCString(ctx, value);
  if (text == nullptr) {
    throw Thrown();
  }
  const std::string result = text;
  JS_FreeCString(ctx, text);
  return result;
}

// takes the exception out of the context
std::string message_of(JSContext* ctx) {
  const JSValue exception = JS_GetException(ctx);
  std::string message = "unknown exception";
  try {
    message = text_of(ctx, exception);
    if (JS_IsError(exception)) {
      const Value stack(ctx, JS_GetPropertyStr(ctx, exception, "stack"));
      if (!JS_IsUndefined(stack.get())) {
        std::string where = text_of(ctx, stack.get());
        while (!where.empty() && where.back() == '\n') {
          where.pop_back();
        }
        message += where.empty() ? "" : "\n" + where;
      }
    }
  } catch (const Thrown&) {
    JS_FreeValue(ctx, JS_GetException(ctx));
  }
  JS_FreeValue(ctx, exception);
  return message;
}

// ---- from C++ to JavaScript ----

// throws if JavaScript has thrown. All functions here that make a JSValue do.
JSValue checked(JSValue value) {
  if (JS_IsException(value)) {
    throw Thrown();
  }
  return value;
}

// a copy of the bytes
JSValue typed_array(JSContext* ctx, const void* data, std::size_t bytes, JSTypedArrayEnum type) {
  const Value buffer(ctx, JS_NewArrayBufferCopy(ctx, static_cast<const std::uint8_t*>(data), bytes));
  JSValueConst arguments[1] = {buffer.get()};
  return checked(JS_NewTypedArray(ctx, 1, arguments, type));
}
JSValue to_js(JSContext* ctx, const double* values, std::size_t n) {
  return typed_array(ctx, values, n * sizeof(double), JS_TYPED_ARRAY_FLOAT64);
}
JSValue to_js(JSContext* ctx, const VectorXd& values) { return to_js(ctx, values.data(), static_cast<std::size_t>(values.size())); }
JSValue to_js(JSContext* ctx, const std::vector<double>& values) { return to_js(ctx, values.data(), values.size()); }
JSValue to_js(JSContext* ctx, const std::vector<int>& values) {
  return typed_array(ctx, values.data(), values.size() * sizeof(int), JS_TYPED_ARRAY_INT32);
}
JSValue to_js(JSContext* ctx, const std::string& text) { return checked(JS_NewStringLen(ctx, text.data(), text.size())); }
// an array of element(0), ..., element(n - 1)
template <class T>
JSValue to_js_array(JSContext* ctx, std::size_t n, T element) {
  const JSValue array = checked(JS_NewArray(ctx));
  for (std::size_t i = 0; i < n; i++) {
    if (JS_SetPropertyUint32(ctx, array, static_cast<std::uint32_t>(i), element(i)) < 0) {
      JS_FreeValue(ctx, array);
      throw Thrown();
    }
  }
  return array;
}
// an array of rows
JSValue to_js(JSContext* ctx, const MatrixXd& M) {
  std::vector<double> row(static_cast<std::size_t>(M.cols()));
  return to_js_array(ctx, static_cast<std::size_t>(M.rows()), [&](std::size_t i) {
    for (std::size_t j = 0; j < row.size(); j++) {
      row[j] = M(static_cast<Eigen::Index>(i), static_cast<Eigen::Index>(j));
    }
    return to_js(ctx, row);
  });
}

JSValue to_js(JSContext* ctx, const std::vector<std::string>& texts) {
  return to_js_array(ctx, texts.size(), [&](std::size_t i) { return to_js(ctx, texts[i]); });
}

// An object of the engine for the current call, or null for a null pointer
JSValue object_of(JSContext* ctx, ClassOf type, const void* object) {
  if (object == nullptr) {
    return JS_NULL;
  }
  Instance& of_thread = instance_of(ctx);
  const JSValue value = checked(JS_NewObjectClass(ctx, of_thread.ids[type]));
  JS_SetOpaque(value, new Handle{const_cast<void*>(object), of_thread.call});
  return value;
}

// ---- from JavaScript to C++ ----

// These throw Thrown, or std::invalid_argument for a value of the wrong kind
double to_number(JSContext* ctx, JSValueConst value) {
  if (JS_IsUndefined(value)) {
    throw std::invalid_argument("a number is needed, not undefined");
  }
  double number;
  if (JS_ToFloat64(ctx, &number, value) < 0) {
    throw Thrown();
  }
  return number;
}

int to_int(JSContext* ctx, JSValueConst value) {
  const double number = to_number(ctx, value);
  if (!(std::abs(number) <= 2147483647) || number != std::floor(number)) {
    throw std::invalid_argument("an integer is needed, not " + text_of(ctx, value));
  }
  return static_cast<int>(number);
}

// f(i, element) for all elements of an array, typed or not
template <class F>
void for_elements(JSContext* ctx, JSValueConst array, F f) {
  std::int64_t n = 0;
  if (!JS_IsArray(array) && JS_GetTypedArrayType(array) < 0) {
    throw std::invalid_argument("an array is needed, not " + text_of(ctx, array));
  }
  if (JS_GetLength(ctx, array, &n) < 0) {
    throw Thrown();
  }
  for (std::int64_t i = 0; i < n; i++) {
    const Value element(ctx, JS_GetPropertyUint32(ctx, array, static_cast<std::uint32_t>(i)));
    f(static_cast<std::size_t>(i), element.get());
  }
}

// an array, or a single number
std::vector<double> to_numbers(JSContext* ctx, JSValueConst value) {
  std::vector<double> numbers;
  if (JS_GetTypedArrayType(value) == JS_TYPED_ARRAY_FLOAT64) {  // without a call for each number
    std::size_t offset = 0, bytes = 0, all = 0;
    const Value buffer(ctx, JS_GetTypedArrayBuffer(ctx, value, &offset, &bytes, nullptr));
    const std::uint8_t* data = JS_GetArrayBuffer(ctx, &all, buffer.get());
    numbers.resize(bytes / sizeof(double));
    if (bytes > 0 && data == nullptr) {
      throw Thrown();
    }
    if (bytes > 0) {
      std::copy(data + offset, data + offset + bytes, reinterpret_cast<std::uint8_t*>(numbers.data()));
    }
    return numbers;
  }
  if (JS_IsNumber(value) || JS_IsBool(value)) {
    numbers.push_back(to_number(ctx, value));
  } else {
    for_elements(ctx, value, [&](std::size_t, JSValueConst element) { numbers.push_back(to_number(ctx, element)); });
  }
  return numbers;
}

std::vector<int> to_ints(JSContext* ctx, JSValueConst value) {
  std::vector<int> numbers;
  if (JS_IsNumber(value)) {
    numbers.push_back(to_int(ctx, value));
  } else {
    for_elements(ctx, value, [&](std::size_t, JSValueConst element) { numbers.push_back(to_int(ctx, element)); });
  }
  return numbers;
}

bool to_bool(JSContext* ctx, JSValueConst value) {
  if (JS_IsUndefined(value)) {
    throw std::invalid_argument("true or false is needed, not undefined");
  }
  const int result = JS_ToBool(ctx, value);
  if (result < 0) {
    throw Thrown();
  }
  return result != 0;
}

// ---- the members ----

// undefined if there are not so many
JSValueConst argument(Call& call, int i) { return i < call.argc ? call.argv[i] : JS_UNDEFINED; }
int int_argument(Call& call, int i) { return to_int(call.ctx, argument(call, i)); }

template <class T>
T& self(Call& call) {
  return *static_cast<T*>(call.self);
}
// self() for a change of the object: throws unless the tree is being built
template <class T>
T& changed(Call& call) {
  if (!call.instance.writable) {
    throw std::logic_error("nodes and trees can be changed only while the tree is built");
  }
  return self<T>(call);
}
Random& rng_of(Call& call, const Tree& tree) {
  if (!call.instance.writable) {
    throw std::logic_error("the random numbers of a tree can be used only while it is built");
  }
  return const_cast<Tree&>(tree).rng;
}
double element_of(const MatrixXd& M, int i, int j) {
  if (i < 0 || i >= M.rows() || j < 0 || j >= M.cols()) {
    throw std::out_of_range("there is no row " + std::to_string(i) + " or no column " + std::to_string(j));
  }
  return M(i, j);
}
// of a row of the training data
double element_of(const VectorXd& v, int i) {
  if (i < 0 || i >= v.size()) {
    throw std::out_of_range("there is no row " + std::to_string(i));
  }
  return v[i];
}
const Candidate& candidate_of(Call& call) {
  const Candidates& candidates = self<const Candidates>(call);
  const int k = int_argument(call, 0);
  if (k < 0 || k >= candidates.size()) {
    throw std::out_of_range("there is no candidate " + std::to_string(k));
  }
  return candidates[k];
}

// In these, T is the class of the object, `at` the object and `call` the call
#define YARF_MEMBER(T, body) \
  [](Call& call) -> JSValue { \
    T& at = self<T>(call);    \
    (void)at;                 \
    body                      \
  }
#define YARF_NUMBER(T, expression) YARF_MEMBER(T, return JS_NewFloat64(call.ctx, static_cast<double>(expression));)
#define YARF_BOOL(T, expression) YARF_MEMBER(T, return JS_NewBool(call.ctx, expression);)
#define YARF_VALUE(T, expression) YARF_MEMBER(T, return to_js(call.ctx, expression);)
#define YARF_OBJECT(T, type, pointer) YARF_MEMBER(T, return object_of(call.ctx, type, pointer);)
#define YARF_SET(T, field, convert) \
  [](Call& call) -> JSValue { changed<T>(call).field = convert(call.ctx, argument(call, 0)); return JS_UNDEFINED; }

const std::vector<MemberSpec>& members(int of) {
  static const std::vector<MemberSpec> all[NUM_CLASSES] = {
      // NODE
      {{"node_ys", 'm', YARF_VALUE(const Node, at.node_ys())},
       {"weights", 'm', YARF_VALUE(const Node, at.weights())},
       {"node_Xs_by_feature", 'm', YARF_VALUE(const Node, at.node_Xs_by_feature(int_argument(call, 0)))},
       {"node_Xs", 'm', YARF_VALUE(const Node, at.node_Xs())},
       {"node_X_others", 'm', YARF_VALUE(const Node, at.node_X_others())},
       {"uniqueXvals", 'm', YARF_VALUE(const Node, at.uniqueXvals(int_argument(call, 0)))},
       {"y_mean", 'm', YARF_NUMBER(const Node, at.y_mean())},
       {"y_quantile", 'm', YARF_NUMBER(const Node, at.y_quantile(to_number(call.ctx, argument(call, 0))))},
       {"nodeSize", 'm', YARF_NUMBER(const Node, at.nodeSize())},
       {"indices", 'm', YARF_VALUE(const Node, at.indices())},
       {"otherSize", 'm', YARF_NUMBER(const Node, at.otherSize())},
       {"other_node_indices", 'm', YARF_VALUE(const Node, at.other_node_indices())},
       {"other_ys", 'm', YARF_VALUE(const Node, at.other_ys())},
       {"other_Xs", 'm', YARF_VALUE(const Node, at.other_Xs())},
       {"other_X_others", 'm', YARF_VALUE(const Node, at.other_X_others())},
       {"cost", 'm', YARF_NUMBER(const Node, at.cost())},
       {"parentCost", 'm', YARF_NUMBER(const Node, at.parentCost())},
       {"stringLocation", 'm', YARF_VALUE(const Node, at.stringLocation())},
       {"data", 'm', YARF_OBJECT(const Node, DATA, at.tree->data)},
       {"rng", 'm', YARF_OBJECT(const Node, RANDOM, &rng_of(call, *at.tree))},
       {"tree", 'g', YARF_OBJECT(const Node, TREE, at.tree)},
       {"parent", 'g', YARF_OBJECT(const Node, NODE, at.parent)},
       {"left", 'g', YARF_OBJECT(const Node, NODE, at.left)},
       {"right", 'g', YARF_OBJECT(const Node, NODE, at.right)},
       {"depth", 'g', YARF_NUMBER(const Node, at.depth)},
       {"is_leaf", 'g', YARF_BOOL(const Node, at.is_leaf)},
       {"split_attribute", 'g', YARF_NUMBER(const Node, at.split_attribute)},
       {"split_value", 'g', YARF_NUMBER(const Node, at.split_value)},
       {"split_on_missing", 'g', YARF_BOOL(const Node, at.split_on_missing)},
       {"send_missing_data_right", 'g', YARF_BOOL(const Node, at.send_missing_data_right)},
       {"left_levels", 'g', YARF_VALUE(const Node, at.left_levels.levels())},
       {"custom_split", 'g', YARF_OBJECT(const Node, SPLIT, at.custom_split.get())},
       {"y_preds", 'g', YARF_VALUE(const Node, at.y_preds)},
       {"y_pred", 'g', YARF_NUMBER(const Node, at.y_pred)},
       {"y_pred", 's', YARF_SET(Node, y_pred, to_number)},
       // node.other_info["name"] of C++; undefined if there is none
       {"get_other_info", 'm',
        YARF_MEMBER(const Node, const auto info = at.other_info.find(text_of(call.ctx, argument(call, 0)));
                    return info == at.other_info.end() ? JS_UNDEFINED : to_js(call.ctx, info->second);)},
       {"set_other_info", 'm', [](Call& call) -> JSValue {
          changed<Node>(call).other_info[text_of(call.ctx, argument(call, 0))] = to_numbers(call.ctx, argument(call, 1));
          return JS_UNDEFINED;
        }}},
      // TREE
      {{"tree_num", 'g', YARF_NUMBER(const Tree, at.tree_num)},
       {"num_leaves", 'g', YARF_NUMBER(const Tree, at.num_leaves)},
       {"completed", 'g', YARF_BOOL(const Tree, at.completed.load(std::memory_order_acquire))},
       {"root", 'g', YARF_OBJECT(const Tree, NODE, at.root)},
       {"data", 'g', YARF_OBJECT(const Tree, DATA, at.data)},
       {"splits_on", 'm', YARF_BOOL(const Tree, at.splits_on(int_argument(call, 0)))},
       {"rng", 'g', YARF_OBJECT(const Tree, RANDOM, &rng_of(call, at))},
       {"y", 'g', YARF_VALUE(const Tree, at.y)},
       {"y", 's', YARF_SET(Tree, y, to_numbers)},
       {"weights", 'g', YARF_VALUE(const Tree, at.weights)},
       {"weights", 's', YARF_SET(Tree, weights, to_numbers)},
       {"is_a_regression", 'g', YARF_BOOL(const Tree, at.is_a_regression)},
       {"is_a_regression", 's', YARF_SET(Tree, is_a_regression, to_bool)},
       {"bootstrap_indices", 'g', YARF_VALUE(const Tree, at.bootstrap_indices)},
       {"bootstrap_indices", 's', YARF_SET(Tree, bootstrap_indices, to_ints)},
       {"other_indices", 'g', YARF_VALUE(const Tree, at.other_indices)},
       {"other_indices", 's', YARF_SET(Tree, other_indices, to_ints)}},
      // FOREST
      {{"num_trees", 'g', YARF_NUMBER(const Forest, at.num_trees)},
       {"data", 'g', YARF_OBJECT(const Forest, DATA, &at.data)},
       {"trees", 'g', YARF_MEMBER(const Forest, return to_js_array(call.ctx, at.trees.size(), [&](std::size_t t) {
          return object_of(call.ctx, TREE, at.trees[t].get());
        });)},
       {"fitted", 'm', YARF_VALUE(const Forest, at.fitted(int_argument(call, 0), call.argc > 1 ? int_argument(call, 1) : 0))}},
      // DATA. X, y etc. are copied for each use, so there is a function for a single number of each.
      {{"n", 'g', YARF_NUMBER(const TrainingData, at.n)},
       {"p", 'g', YARF_NUMBER(const TrainingData, at.p)},
       {"is_a_regression", 'g', YARF_BOOL(const TrainingData, at.is_a_regression)},
       {"X", 'g', YARF_VALUE(const TrainingData, at.X)},
       {"y", 'g', YARF_VALUE(const TrainingData, at.y)},
       {"Xother", 'g', YARF_VALUE(const TrainingData, at.Xother)},
       {"weights", 'g', YARF_VALUE(const TrainingData, at.weights)},
       {"X_at", 'm', YARF_NUMBER(const TrainingData, element_of(at.X, int_argument(call, 0), int_argument(call, 1)))},
       {"y_at", 'm', YARF_NUMBER(const TrainingData, element_of(at.y, int_argument(call, 0)))},
       {"Xother_at", 'm', YARF_NUMBER(const TrainingData, element_of(at.Xother, int_argument(call, 0), int_argument(call, 1)))},
       {"feature_names", 'g', YARF_VALUE(const TrainingData, at.feature_names)},
       {"other_data_names", 'g', YARF_VALUE(const TrainingData, at.other_data_names)},
       {"feature_group_names", 'g', YARF_VALUE(const TrainingData, at.feature_group_names)},
       {"feature_groups", 'g', YARF_MEMBER(const TrainingData, return to_js_array(call.ctx, at.feature_groups.size(), [&](std::size_t i) {
          return to_js(call.ctx, at.feature_groups[i]);
        });)}},
      // CANDIDATES: get(k) is candidates[k] of C++
      {{"size", 'm', YARF_NUMBER(const Candidates, at.size())},
       {"get", 'm', YARF_OBJECT(const Candidates, CANDIDATE, &candidate_of(call))},
       {"left_indices", 'm', YARF_VALUE(const Candidates, at.left_indices(int_argument(call, 0)))},
       {"right_indices", 'm', YARF_VALUE(const Candidates, at.right_indices(int_argument(call, 0)))},
       {"left_other_indices", 'm', YARF_VALUE(const Candidates, at.left_other_indices(int_argument(call, 0)))},
       {"right_other_indices", 'm', YARF_VALUE(const Candidates, at.right_other_indices(int_argument(call, 0)))}},
      // CANDIDATE
      {{"feature", 'g', YARF_NUMBER(const Candidate, at.feature)},
       {"value", 'g', YARF_NUMBER(const Candidate, at.value)},
       {"on_missing", 'g', YARF_BOOL(const Candidate, at.on_missing)},
       {"missing_right", 'g', YARF_BOOL(const Candidate, at.missing_right)},
       {"custom", 'g', YARF_OBJECT(const Candidate, SPLIT, at.custom)},
       {"left_levels", 'g', YARF_VALUE(const Candidate, at.left_levels == nullptr ? std::vector<int>() : at.left_levels->levels())},
       {"cost", 'g', YARF_NUMBER(const Candidate, at.cost)},
       {"left_cost", 'g', YARF_NUMBER(const Candidate, at.left_cost)},
       {"right_cost", 'g', YARF_NUMBER(const Candidate, at.right_cost)},
       {"num_left", 'g', YARF_NUMBER(const Candidate, at.num_left)},
       {"num_right", 'g', YARF_NUMBER(const Candidate, at.num_right)}},
      // SPLIT
      {{"features", 'g', YARF_VALUE(const CustomSplit, at.features)}, {"values", 'g', YARF_VALUE(const CustomSplit, at.values)}},
      // QUERY
      {{"x", 'g', YARF_VALUE(const Query, at.x)},
       {"row", 'g', YARF_NUMBER(const Query, at.row)},
       {"trees", 'g', YARF_VALUE(const Query, at.trees)},
       {"leaves", 'g', YARF_MEMBER(const Query, return to_js_array(call.ctx, at.leaves.size(), [&](std::size_t i) {
          return object_of(call.ctx, NODE, at.leaves[i]);
        });)},
       {"n", 'g', YARF_NUMBER(const Query, at.n)},
       {"weights", 'm', YARF_VALUE(const Query, at.weights())},
       {"other_weights", 'm', YARF_VALUE(const Query, at.other_weights())}},
      // RANDOM
      {{"rand", 'm', YARF_NUMBER(Random, at.rand())},
       {"rand_int", 'm', YARF_NUMBER(Random, at.rand_int(int_argument(call, 0)))},
       // the array itself, in another order
       {"shuffle", 'm', YARF_MEMBER(Random, std::vector<double> values = to_numbers(call.ctx, argument(call, 0)); at.shuffle(values);
                                    for (std::size_t i = 0; i < values.size(); i++) {
                                      if (JS_SetPropertyUint32(call.ctx, argument(call, 0), static_cast<std::uint32_t>(i),
                                                               JS_NewFloat64(call.ctx, values[i])) < 0) {
                                        throw Thrown();
                                      }
                                    } return JS_DupValue(call.ctx, argument(call, 0));)}}};
  return all[of];
}

// What QuickJS calls for member number `which` of a class
template <int OF>
JSValue run_member(JSContext* ctx, JSValueConst self, int argc, JSValueConst* argv, int which) {
  try {
    Instance& of_thread = instance_of(ctx);
    const Handle* handle = static_cast<const Handle*>(JS_GetOpaque2(ctx, self, of_thread.ids[OF]));
    if (handle == nullptr) {
      return JS_EXCEPTION;
    }
    if (handle->call != of_thread.call) {
      return JS_ThrowReferenceError(ctx, "nodes, trees etc. can be used only during the call that they were given to");
    }
    Call call{ctx, of_thread, handle->object, argc, argv};
    return members(OF)[static_cast<std::size_t>(which)].run(call);
  } catch (const Thrown&) {
    return JS_EXCEPTION;
  } catch (const std::exception& e) {
    return JS_ThrowInternalError(ctx, "%s", e.what());
  }
}

// called by the garbage collector; the object of the engine stays
void free_handle(JSRuntime* runtime, JSValueConst value) {
  JSClassID id;
  delete static_cast<Handle*>(JS_GetAnyOpaque(value, &id));
  (void)runtime;
}

JSCFunctionMagic* const RUN_MEMBER[NUM_CLASSES] = {&run_member<NODE>,      &run_member<TREE>,  &run_member<FOREST>,
                                                   &run_member<DATA>,      &run_member<CANDIDATES>, &run_member<CANDIDATE>,
                                                   &run_member<SPLIT>,     &run_member<QUERY>, &run_member<RANDOM>};
const char* const CLASS_NAMES[NUM_CLASSES] = {"Node",      "Tree",        "Forest", "TrainingData", "Candidates",
                                              "Candidate", "CustomSplit", "Query",  "Random"};

Instance::Instance() : runtime(JS_NewRuntime()) {
  if (runtime == nullptr) {
    throw std::runtime_error("no memory for JavaScript");
  }
  JS_SetRuntimeOpaque(runtime, this);
  JS_SetMaxStackSize(runtime, 256 * 1024);  // threads have only 512 KB on some systems
  for (int of = 0; of < NUM_CLASSES; of++) {
    ids[of] = 0;
    JS_NewClassID(runtime, &ids[of]);
    JSClassDef definition = {};
    definition.class_name = CLASS_NAMES[of];
    definition.finalizer = &free_handle;
    JS_NewClass(runtime, ids[of], &definition);
  }
  num_open++;
}

// Math.random()
JSValue random_number(JSContext* ctx, JSValueConst, int, JSValueConst*) {
  Random* rng = instance_of(ctx).rng;
  if (rng == nullptr) {
    return JS_ThrowInternalError(ctx, "Math.random() works only while a tree is built");
  }
  return JS_NewFloat64(ctx, rng->rand());
}

JSValue fail_inside(JSContext*, JSValueConst, int, JSValueConst*) { yarf_quickjs_abort(); }

// The functions that C++ has too: 0 is_missing(), 1 median(), 2 percentile()
JSValue general_function(JSContext* ctx, JSValueConst, int argc, JSValueConst* argv, int which) {
  try {
    const JSValueConst first = argc > 0 ? argv[0] : JS_UNDEFINED;
    if (which == 0) {
      return JS_NewBool(ctx, is_missing(to_number(ctx, first)));
    }
    const std::vector<double> values = to_numbers(ctx, first);
    const double p = which == 1 ? 50 : to_number(ctx, argc > 1 ? argv[1] : JS_UNDEFINED);
    return JS_NewFloat64(ctx, percentile(Eigen::Map<const VectorXd>(values.data(), static_cast<Eigen::Index>(values.size())), p));
  } catch (const Thrown&) {
    return JS_EXCEPTION;
  } catch (const std::exception& e) {
    return JS_ThrowInternalError(ctx, "%s", e.what());
  }
}

const Instance::Loaded& Instance::load(const Script& script) {
  const auto known = loaded.find(&script);
  if (known != loaded.end()) {
    return known->second;
  }
  JSContext* ctx = JS_NewContext(runtime);
  if (ctx == nullptr) {
    throw std::runtime_error("no memory for JavaScript");
  }
  JSValue function = JS_UNDEFINED;
  try {
    for (int of = 0; of < NUM_CLASSES; of++) {
      const JSValue prototype = checked(JS_NewObject(ctx));
      const std::vector<MemberSpec>& specs = members(of);
      for (std::size_t i = 0; i < specs.size(); i++) {
        const JSValue run = JS_NewCFunctionMagic(ctx, RUN_MEMBER[of], specs[i].name, 0, JS_CFUNC_generic_magic, static_cast<int>(i));
        if (specs[i].kind == 'm') {
          JS_SetPropertyStr(ctx, prototype, specs[i].name, run);
        } else {
          const JSAtom name = JS_NewAtom(ctx, specs[i].name);
          const bool get = specs[i].kind == 'g';
          JS_DefineProperty(ctx, prototype, name, JS_UNDEFINED, get ? run : JS_UNDEFINED, get ? JS_UNDEFINED : run,
                            JS_PROP_CONFIGURABLE | JS_PROP_HAS_CONFIGURABLE | (get ? JS_PROP_HAS_GET : JS_PROP_HAS_SET));
          JS_FreeAtom(ctx, name);
          JS_FreeValue(ctx, run);
        }
      }
      JS_SetClassProto(ctx, ids[of], prototype);
    }
    const Value global(ctx, JS_GetGlobalObject(ctx));
    {
      const Value math(ctx, JS_GetPropertyStr(ctx, global.get(), "Math"));
      JS_SetPropertyStr(ctx, math.get(), "random", JS_NewCFunction(ctx, &random_number, "random", 0));
    }
    const char* const names[3] = {"is_missing", "median", "percentile"};
    for (int i = 0; i < 3; i++) {
      JS_SetPropertyStr(ctx, global.get(), names[i], JS_NewCFunctionMagic(ctx, &general_function, names[i], 0, JS_CFUNC_generic_magic, i));
    }
    if (javascript_can_fail_inside) {
      JS_SetPropertyStr(ctx, global.get(), "fail_inside", JS_NewCFunction(ctx, &fail_inside, "fail_inside", 0));
    }
    const auto run = [&](const std::string& code, const std::string& name) {
      JSEvalOptions options = {};
      options.version = JS_EVAL_OPTIONS_VERSION;
      options.eval_flags = JS_EVAL_TYPE_GLOBAL;
      options.filename = name.c_str();
      options.line_num = 1;
      const Value result(ctx, JS_Eval2(ctx, code.c_str(), code.size(), &options));
    };
    run(script.shared, "shared_scripts");
    run(script.code, script.argument);
    // not a property of the global object, as `const f = (node) => ...` is none
    function = checked(JS_Eval(ctx, script.function.c_str(), script.function.size(), script.argument.c_str(), JS_EVAL_TYPE_GLOBAL));
    if (!JS_IsFunction(ctx, function)) {
      throw std::invalid_argument(script.function + " is not a function");
    }
    const Value length(ctx, JS_GetPropertyStr(ctx, function, "length"));
    const int num_parameters = to_int(ctx, length.get());
    return loaded.emplace(&script, Loaded{ctx, function, num_parameters}).first->second;
  } catch (const Thrown&) {
    const std::string message = message_of(ctx);
    JS_FreeValue(ctx, function);
    JS_FreeContext(ctx);
    throw std::invalid_argument(message);
  } catch (...) {
    JS_FreeValue(ctx, function);
    JS_FreeContext(ctx);
    throw;
  }
}

typedef std::initializer_list<JSValue> Values;  // no memory that a jump out of QuickJS would lose

// What a hook uses to call its function
struct Caller {
  JSContext* ctx;
  const Instance::Loaded& script;

  JSValue node(const Node& of) const { return object_of(ctx, NODE, &of); }
  // use(result). The arguments are released.
  template <class Use>
  void call(const Values& arguments, Use use) const {
    const JSValue result =
        JS_Call(ctx, script.function, JS_UNDEFINED, static_cast<int>(arguments.size()), const_cast<JSValue*>(arguments.begin()));
    for (const JSValue argument : arguments) {
      JS_FreeValue(ctx, argument);
    }
    const Value released(ctx, result);
    use(released.get());
  }
};

// Runs body(caller) for the script of a hook. rng: of the tree if the thread builds it, otherwise nullptr
template <class Body>
void run_script(void* context, Random* rng, std::string& error, Body body) noexcept {
  const bool survived = survives([&]() noexcept {
    try {
      Instance& of_thread = instance();
      of_thread.measure_stack_from_here();
      const Caller caller{nullptr, of_thread.load(*static_cast<const Script*>(context))};
      struct Frame {
        Instance& of_thread;
        ~Frame() {
          of_thread.depth--;
          of_thread.call++;
          of_thread.rng = nullptr;
          of_thread.writable = false;
        }
      } frame{of_thread};
      of_thread.depth++;
      of_thread.rng = rng;
      of_thread.writable = rng != nullptr;
      try {
        body(Caller{caller.script.ctx, caller.script});
      } catch (const Thrown&) {
        error = message_of(caller.script.ctx);
      }
    } catch (const std::exception& e) {
      error = e.what();
    } catch (...) {
      error = "unknown exception";
    }
  });
  if (!survived) {
    leave_instance();
    error = BROKEN_MESSAGE;
  }
}

// a function of a node that gives one value
template <class T, class Convert>
void of_node(void* script, Node& node, Random* rng, T& result, std::string& error, Convert convert) {
  run_script(script, rng, error, [&](const Caller& js) {
    js.call({js.node(node)}, [&](JSValueConst value) { result = convert(js.ctx, value); });
  });
}

// The hooks. Their parameters are those of Hooks in YARF.h, after the context, a Script. Those that build a tree give its random numbers.
void js_prepare_tree(void* script, Tree& tree, Forest& forest, std::string& error) {
  run_script(script, &tree.rng, error, [&](const Caller& js) {
    js.call({object_of(js.ctx, TREE, &tree), object_of(js.ctx, FOREST, &forest)}, [](JSValueConst) {});
  });
}
void js_mtry(void* script, Node& node, std::vector<int>& result, std::string& error) {
  of_node(script, node, &node.rng(), result, error, to_ints);
}
void js_split_vals(void* script, Node& node, int j, std::vector<double>& result, std::string& error) {
  run_script(script, &node.rng(), error, [&](const Caller& js) {
    js.call({js.node(node), JS_NewInt32(js.ctx, j)}, [&](JSValueConst value) { result = to_numbers(js.ctx, value); });
  });
}
void js_make_node_to_leaf(void* script, Node& node, bool& result, std::string& error) {
  of_node(script, node, &node.rng(), result, error, to_bool);
}
void js_cost_single_node(void* script, Node& node, double& result, std::string& error) {
  of_node(script, node, &node.rng(), result, error, to_number);
}
void js_cost_both_children(void* script, Node& left, Node& right, double& result, std::string& error) {
  run_script(script, &left.rng(), error, [&](const Caller& js) {
    js.call({js.node(left), js.node(right)}, [&](JSValueConst value) { result = to_number(js.ctx, value); });
  });
}
void js_node_assign(void* script, Node& node, std::vector<double>& result, std::string& error) {
  of_node(script, node, &node.rng(), result, error, to_numbers);
}
void js_leaf_predict(void* script, const Node& leaf, const double* x, int p, std::vector<double>& result, std::string& error) {
  run_script(script, nullptr, error, [&](const Caller& js) {
    js.call({js.node(leaf), to_js(js.ctx, x, static_cast<std::size_t>(p))}, [&](JSValueConst value) { result = to_numbers(js.ctx, value); });
  });
}
void js_after_node_birth(void* script, Node& node, std::string& error) {
  run_script(script, &node.rng(), error, [&](const Caller& js) { js.call({js.node(node)}, [](JSValueConst) {}); });
}
void js_missing_direction(void* script, Node& node, int j, double split_value, int& result, std::string& error) {
  run_script(script, &node.rng(), error, [&](const Caller& js) {
    js.call({js.node(node), JS_NewInt32(js.ctx, j), JS_NewFloat64(js.ctx, split_value)},
            [&](JSValueConst value) { result = to_int(js.ctx, value); });
  });
}
void js_split_candidates(void* script, Node& node, std::vector<CustomSplit>& result, std::string& error) {
  run_script(script, &node.rng(), error, [&](const Caller& js) {
    js.call({js.node(node)}, [&](JSValueConst value) {
      result.clear();
      for_elements(js.ctx, value, [&](std::size_t, JSValueConst split) {
        const Value features(js.ctx, JS_GetPropertyStr(js.ctx, split, "features"));
        const Value values(js.ctx, JS_GetPropertyStr(js.ctx, split, "values"));
        CustomSplit custom;
        custom.features = to_ints(js.ctx, features.get());
        if (!JS_IsUndefined(values.get())) {
          custom.values = to_numbers(js.ctx, values.get());
        }
        result.push_back(std::move(custom));
      });
    });
  });
}
void js_split_direction(void* script, const double* rows, int p, int num_rows, const CustomSplit& split, char* right, std::string& error) {
  run_script(script, nullptr, error, [&](const Caller& js) {
    for (int i = 0; i < num_rows; i++) {
      js.call({to_js(js.ctx, rows + static_cast<std::size_t>(i) * p, static_cast<std::size_t>(p)), object_of(js.ctx, SPLIT, &split)},
              [&](JSValueConst value) { right[i] = to_bool(js.ctx, value) ? 1 : 0; });
    }
  });
}
void js_choose_split(void* script, Node& node, const Candidates& candidates, int& result, std::string& error) {
  run_script(script, &node.rng(), error, [&](const Caller& js) {
    js.call({js.node(node), object_of(js.ctx, CANDIDATES, &candidates)}, [&](JSValueConst value) { result = to_int(js.ctx, value); });
  });
}
void js_split_priority(void* script, Node& node, const Candidate& split, double& result, std::string& error) {
  run_script(script, &node.rng(), error, [&](const Caller& js) {
    js.call({js.node(node), object_of(js.ctx, CANDIDATE, &split)}, [&](JSValueConst value) { result = to_number(js.ctx, value); });
  });
}
void js_converged(void* script, const double* costs, int num, Forest& forest, bool& result, std::string& error) {
  run_script(script, nullptr, error, [&](const Caller& js) {
    js.call({to_js(js.ctx, costs, static_cast<std::size_t>(num)), object_of(js.ctx, FOREST, &forest)},
            [&](JSValueConst value) { result = to_bool(js.ctx, value); });
  });
}
// (y_hats, forest) or (y_hats, query, forest), where y_hats is an array of rows
void js_aggregation(void* script, const double* y_hats, int num_used, int num_outputs, const double* x, int p, int row, const int* trees,
                    const Node* const* leaves, Forest& forest, std::vector<double>& result, std::string& error) {
  run_script(script, nullptr, error, [&](const Caller& js) {
    const auto take = [&](JSValueConst value) { result = to_numbers(js.ctx, value); };
    if (js.script.num_parameters > 2) {
      const auto with_query = [&](MatrixXd& values, Query& query, Forest& yarf) {
        js.call({to_js(js.ctx, values), object_of(js.ctx, QUERY, &query), object_of(js.ctx, FOREST, &yarf)}, take);
        return std::vector<double>(result);
      };
      call_aggregation(with_query, y_hats, num_used, num_outputs, x, p, row, trees, leaves, forest, result);
    } else {
      need_one_number(num_outputs, "aggregateYhatsIntoOneYhat(y_hats, query, yarf)");
      js.call({to_js(js.ctx, y_hats, static_cast<std::size_t>(num_used)), object_of(js.ctx, FOREST, &forest)}, take);
    }
  });
}
// (y_hat, y), where y_hat is an array if there are several numbers, or (y_hat, row, data), where it always is
void js_oob_cost(void* script, const double* y_hat, int num_outputs, double y, int row, const TrainingData& data, double& result,
                 std::string& error) {
  run_script(script, nullptr, error, [&](const Caller& js) {
    const auto take = [&](JSValueConst value) { result = to_number(js.ctx, value); };
    const std::size_t n = static_cast<std::size_t>(num_outputs);
    if (js.script.num_parameters > 2) {
      js.call({to_js(js.ctx, y_hat, n), JS_NewInt32(js.ctx, row), object_of(js.ctx, DATA, &data)}, take);
    } else {
      js.call({n == 1 ? JS_NewFloat64(js.ctx, y_hat[0]) : to_js(js.ctx, y_hat, n), JS_NewFloat64(js.ctx, y)}, take);
    }
  });
}
void js_prune_if(void* script, Node& node, bool& result, std::string& error) { of_node(script, node, nullptr, result, error, to_bool); }
void js_prox_single_node(void* script, Node& node, double& result, std::string& error) {
  of_node(script, node, nullptr, result, error, to_number);
}
void js_print_at_split_node(void* script, Node& node, std::string& result, std::string& error) {
  of_node(script, node, nullptr, result, error, text_of);
}
void js_print_at_leaf(void* script, Node& node, std::string& result, std::string& error) {
  of_node(script, node, nullptr, result, error, text_of);
}
void js_predict_if(void* script, Node& leaf, bool& result, std::string& error) { of_node(script, leaf, nullptr, result, error, to_bool); }

}  // namespace

void close_javascript() {
  if (survives([]() noexcept { delete instance_of_thread; })) {
    instance_of_thread = nullptr;
  } else {
    leave_instance();
  }
}

int num_open_javascript() { return num_open; }

void set_javascript_hook(Hooks& hooks, const CustomScript& script, const std::string& shared_scripts) {
  const CustomFunctionSpec& spec = custom_function_spec(script.hook);
  static std::mutex mutex;
  static std::map<std::string, std::unique_ptr<Script>> scripts;
  Script* context = nullptr;
  {
    std::lock_guard<std::mutex> lock(mutex);
    std::unique_ptr<Script>& known = scripts[script.hook + "\n" + std::to_string(shared_scripts.size()) + "\n" + shared_scripts + script.code];
    if (known == nullptr) {
      known.reset(new Script{spec.argument, spec.function, without_mark(script.code), without_mark(shared_scripts)});
    }
    context = known.get();
  }
  std::string error;
  const bool survived = survives([&]() noexcept {
    try {
      instance().measure_stack_from_here();
      instance().load(*context);
    } catch (const std::exception& e) {
      error = e.what();
    }
  });
  if (!survived) {
    leave_instance();
    error = BROKEN_MESSAGE;
  }
  if (!error.empty()) {
    throw std::invalid_argument("the JavaScript of " + std::string(spec.argument) + " cannot be used: " + error);
  }
  Hooks all;
  all.prepare_tree = {&js_prepare_tree, context};
  all.mtry = {&js_mtry, context};
  all.split_vals = {&js_split_vals, context};
  all.make_node_to_leaf = {&js_make_node_to_leaf, context};
  all.cost_single_node = {&js_cost_single_node, context};
  all.cost_both_children = {&js_cost_both_children, context};
  all.node_assign = {&js_node_assign, context};
  all.leaf_predict = {&js_leaf_predict, context};
  all.after_node_birth = {&js_after_node_birth, context};
  all.missing_direction = {&js_missing_direction, context};
  all.split_candidates = {&js_split_candidates, context};
  all.split_direction = {&js_split_direction, context};
  all.choose_split = {&js_choose_split, context};
  all.split_priority = {&js_split_priority, context};
  all.converged = {&js_converged, context};
  all.aggregation = {&js_aggregation, context};
  all.oob_cost = {&js_oob_cost, context};
  all.prune_if = {&js_prune_if, context};
  all.prox_single_node = {&js_prox_single_node, context};
  all.print_at_split_node = {&js_print_at_split_node, context};
  all.print_at_leaf = {&js_print_at_leaf, context};
  all.predict_if = {&js_predict_if, context};
  copy_hook(hooks, all, script.hook);
}

}  // namespace yarf

extern "C" void yarf_quickjs_abort() {
  if (yarf::way_back == nullptr) {
    std::terminate();  // called outside of survives(), which would be an error here
  }
  std::longjmp(*yarf::way_back, 1);
}
