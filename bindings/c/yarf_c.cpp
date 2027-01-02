// The C interface: see yarf.h. Each function converts its arguments, calls the one of the C++ interface with the same name and catches its exceptions. Nothing is decided here.
#include "yarf.h"

#include "yarf.hpp"
#include "yarf_models.hpp"
#include "yarf_plots.hpp"

#include <atomic>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <new>

using yarf::api::Arguments;
using yarf::api::BoostedModel;
using yarf::api::CountsModel;
using yarf::api::Caller;
using yarf::api::IsolationModel;
using yarf::api::MixedModel;
using yarf::api::Model;
using yarf::api::CausalModel;
using yarf::api::LocalLinearModel;
using yarf::api::OffsetModel;
using yarf::api::OrdinalModel;
using yarf::api::Value;

struct yarf_options {
  Arguments arguments;
};
struct yarf_stop {
  std::atomic<bool> raised{false};
};
struct yarf_caller {
  Caller caller;
  std::function<void()> poll;
  const yarf_stop* stop = nullptr;
};
struct yarf_model {
  Model model;
};
struct yarf_boosted {
  BoostedModel model;
};
struct yarf_offset {
  OffsetModel model;
};
struct yarf_ordinal {
  OrdinalModel model;
};
struct yarf_causal {
  CausalModel model;
};
struct yarf_local_linear {
  LocalLinearModel model;
};
struct yarf_isolation {
  IsolationModel model;
};
struct yarf_mixed {
  MixedModel model;
};
struct yarf_counts {
  CountsModel model;
};

namespace {

// --- errors ---

struct Interrupted {};  // of no other type, so that nothing in the engine takes it for a failure

thread_local std::string last_error;
thread_local const char* last_error_text = "";

void remember(const char* text) noexcept {
  try {
    last_error = text;
    last_error_text = last_error.c_str();
  } catch (...) {
    last_error_text = "out of memory";
  }
}

template <class Do>
yarf_status guarded(const Do& f) noexcept {
  try {
    f();
    return YARF_OK;
  } catch (const Interrupted&) {
    remember("interrupted");
    return YARF_INTERRUPTED;
  } catch (const std::bad_alloc&) {
    last_error_text = "out of memory";
    return YARF_FAILED;
  } catch (const std::invalid_argument& e) {
    remember(e.what());
    return YARF_INVALID;
  } catch (const std::out_of_range& e) {
    remember(e.what());
    return YARF_INVALID;
  } catch (const std::exception& e) {
    remember(e.what());
    return YARF_FAILED;
  } catch (...) {
    remember("an unknown error");
    return YARF_FAILED;
  }
}

// a pointer instead of a status
template <class T, class Do>
T* made(const Do& f) noexcept {
  T* result = nullptr;
  return guarded([&] { result = f(); }) == YARF_OK ? result : nullptr;
}

template <class T>
T& need(T* pointer, const char* what) {
  if (pointer == nullptr) {
    throw std::invalid_argument(std::string("'") + what + "' is NULL");
  }
  return *pointer;
}

// --- between the types ---

// A yarf_value is a Value under another name, so that the elements of lists need no objects of their own
const Value* from_c(const yarf_value* value) { return reinterpret_cast<const Value*>(value); }
Value* from_c(yarf_value* value) { return reinterpret_cast<Value*>(value); }
const yarf_value* to_c(const Value* value) { return reinterpret_cast<const yarf_value*>(value); }
yarf_value* to_c(Value* value) { return reinterpret_cast<yarf_value*>(value); }
yarf_value* new_value(Value value) { return to_c(new Value(std::move(value))); }

const Value& value_or_none(const yarf_value* value) {
  static const Value none;
  return value == nullptr ? none : *from_c(value);
}
Value& list_of(yarf_value* list) {
  Value& value = *from_c(&need(list, "list"));
  if (!value.is_list()) {
    throw std::invalid_argument("this value is no list");
  }
  return value;
}
const Arguments& arguments_of(const yarf_options* options) {
  static const Arguments none;
  return options == nullptr ? none : options->arguments;
}
std::string name_of(const char* name) { return name == nullptr ? "" : name; }
const char* c_text(const std::vector<std::string>& texts, size_t i) { return i < texts.size() ? texts[i].c_str() : nullptr; }

template <class Number>
std::vector<double> numbers_from(const Number* numbers, size_t n) {
  if (n > 0) {
    need(numbers, "numbers");
  }
  return n == 0 ? std::vector<double>() : std::vector<double>(numbers, numbers + n);
}
std::vector<std::string> texts_from(const char* const* texts, size_t n) {
  std::vector<std::string> result;
  if (n > 0) {
    need(texts, "texts");
  }
  for (size_t i = 0; i < n; i++) {
    result.emplace_back(&need(texts[i], "texts"));
  }
  return result;
}
Value factor_from(const int32_t* codes, size_t n, const char* const* levels, size_t num_levels, int32_t ordered) {
  std::vector<double> numbers = numbers_from(codes, n);
  for (double& code : numbers) {
    if (code >= static_cast<double>(num_levels)) {
      throw std::invalid_argument("a code of a factor is that of no level");
    }
    code = code < 0 ? std::nan("") : code;
  }
  return Value::factor(std::move(numbers), texts_from(levels, num_levels), ordered != 0);
}

Caller caller_of(const yarf_caller* from) {
  if (from == nullptr) {
    return Caller();
  }
  Caller caller = from->caller;
  if (from->stop != nullptr || from->poll) {
    const yarf_stop* stop = from->stop;
    const std::function<void()> poll = from->poll;
    caller.poll = [stop, poll] {
      if (stop != nullptr && stop->raised.load()) {
        throw Interrupted();
      }
      if (poll) {
        poll();
      }
    };
    caller.poll();  // a flag that is raised already ends short calls too
  }
  return caller;
}

void check(int answer) {
  if (answer != 0) {
    throw Interrupted();
  }
}

std::function<void(const std::string&)> text_function(yarf_text_function f, void* user) {
  if (f == nullptr) {
    return {};
  }
  return [f, user](const std::string& text) { check(f(text.c_str(), user)); };
}

// --- the shapes that the functions of the interface have ---

// f() gives a Value, which goes to *out
template <class Do>
yarf_status to_value(yarf_value** out, const Do& f) noexcept {
  if (out != nullptr) {
    *out = nullptr;
  }
  return guarded([&] {
    need(out, "out");
    *out = new_value(f());
  });
}
Value as_value(Value value) { return value; }
Value as_value(std::string text) { return Value::text(std::move(text)); }

// f() gives a model of the C++ interface
template <class Holder, class Do>
yarf_status to_model(Holder** out, const Do& f) noexcept {
  if (out != nullptr) {
    *out = nullptr;
  }
  return guarded([&] {
    need(out, "out");
    *out = new Holder{f()};
  });
}

template <class Holder, class Object, class Result>
yarf_status ask(const Holder* model, yarf_value** out, Result (Object::*f)() const) noexcept {
  return to_value(out, [&] { return as_value((need(model, "model").model.*f)()); });
}
template <class Result>
yarf_status ask(const yarf_model* model, const yarf_options* options, yarf_value** out, Result (Model::*f)(const Arguments&) const) noexcept {
  return to_value(out, [&] { return as_value((need(model, "model").model.*f)(arguments_of(options))); });
}
template <class Holder, class Object, class Result>
yarf_status ask(const Holder* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out, Result (Object::*f)(const Arguments&, const Caller&) const) noexcept {
  return to_value(out, [&] { return as_value((need(model, "model").model.*f)(arguments_of(options), caller_of(caller))); });
}
template <class Result>
yarf_status plot(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out, Result (*f)(const Model&, const Arguments&, const Caller&)) noexcept {
  return to_value(out, [&] { return as_value(f(need(model, "model").model, arguments_of(options), caller_of(caller))); });
}
yarf_status plot(const yarf_value* results, const yarf_options* options, yarf_value** out, Value (*f)(const Value&, const Arguments&)) noexcept {
  return to_value(out, [&] { return f(*from_c(&need(results, "results")), arguments_of(options)); });
}

yarf_status set(yarf_options* options, const char* name, const std::function<Value()>& value) noexcept {
  return guarded([&] {
    need(options, "options");
    options->arguments.set(&need(name, "name"), value());
  });
}
yarf_status add(yarf_value* list, const char* name, const std::function<Value()>& value) noexcept {
  return guarded([&] {
    Value& to = list_of(list);
    to.add(name_of(name), value());
  });
}

// --- files ---

struct File {
  std::FILE* file;
  File(const char* path, const char* mode) : file(std::fopen(&need(path, "path"), mode)) {
    if (file == nullptr) {
      throw std::runtime_error(std::string("the file \"") + path + "\" cannot be opened");
    }
  }
  ~File() {
    if (file != nullptr) {
      std::fclose(file);
    }
  }
  File(const File&) = delete;
  File& operator=(const File&) = delete;
};

std::vector<unsigned char> bytes_of(const yarf_model* model, const yarf_value* for_language) {
  std::map<std::string, std::string> texts;
  if (for_language != nullptr) {
    const Value& list = *from_c(for_language);
    if (!list.is_list()) {
      throw std::invalid_argument("'for_language' must be a list of texts with names");
    }
    for (size_t i = 0; i < list.size(); i++) {
      if (!list.items()[i].is_text() || list.items()[i].size() != 1) {
        throw std::invalid_argument("'for_language' must be a list of texts with names");
      }
      texts[list.names()[i]] = list.items()[i].as_text();
    }
  }
  return need(model, "model").model.export_bytes(texts);
}

yarf_status import_from(const std::function<std::vector<unsigned char>()>& read, const yarf_options* options, const yarf_caller* caller, yarf_model** out, yarf_value** for_language) noexcept {
  if (for_language != nullptr) {
    *for_language = nullptr;
  }
  return to_model(out, [&] {
    const std::vector<unsigned char> bytes = read();
    std::map<std::string, std::string> texts;
    Model model = Model::import_bytes(bytes.data(), bytes.size(), arguments_of(options), caller_of(caller), &texts);
    if (for_language != nullptr) {
      Value list = Value::list();
      for (const auto& text : texts) {
        list.add(text.first, Value::text(text.second));
      }
      *for_language = new_value(std::move(list));
    }
    return model;
  });
}

}  // namespace

extern "C" {

const char* yarf_last_error(void) { return last_error_text; }

// --- values ---

yarf_value* yarf_value_new_none(void) {
  return made<yarf_value>([] { return new_value(Value()); });
}
yarf_value* yarf_value_new_flags(const int32_t* flags, size_t n) {
  return made<yarf_value>([&] {
    std::vector<double> numbers = numbers_from(flags, n);
    for (double& flag : numbers) {
      flag = flag < 0 ? std::nan("") : flag != 0 ? 1 : 0;
    }
    return new_value(Value::array(Value::Kind::FLAG, numbers));
  });
}
yarf_value* yarf_value_new_numbers(const double* numbers, size_t n) {
  return made<yarf_value>([&] { return new_value(Value::numbers_of(numbers_from(numbers, n))); });
}
yarf_value* yarf_value_new_whole(const double* numbers, size_t n) {
  return made<yarf_value>([&] { return new_value(Value::array(Value::Kind::WHOLE, numbers_from(numbers, n))); });
}
yarf_value* yarf_value_new_index(const int32_t* numbers, size_t n) {
  return made<yarf_value>([&] { return new_value(Value::array(Value::Kind::INDEX, numbers_from(numbers, n))); });
}
yarf_value* yarf_value_new_texts(const char* const* texts, size_t n) {
  return made<yarf_value>([&] { return new_value(Value::texts_of(texts_from(texts, n))); });
}
yarf_value* yarf_value_new_factor(const int32_t* codes, size_t n, const char* const* levels, size_t num_levels, int32_t ordered) {
  return made<yarf_value>([&] { return new_value(factor_from(codes, n, levels, num_levels, ordered)); });
}
yarf_value* yarf_list_new(void) {
  return made<yarf_value>([] { return new_value(Value::list()); });
}
yarf_value* yarf_value_copy(const yarf_value* value) {
  return made<yarf_value>([&] { return new_value(value_or_none(value)); });
}
void yarf_value_free(yarf_value* value) { delete from_c(value); }

yarf_status yarf_value_set_names(yarf_value* value, const char* const* names, size_t n) {
  return guarded([&] {
    Value& to = *from_c(&need(value, "value"));
    if (n != to.size()) {
      throw std::invalid_argument("there must be a name for each element");
    }
    to.set_names(texts_from(names, n));
  });
}
yarf_status yarf_value_set_dim(yarf_value* value, const int32_t* dim, size_t num_dims) {
  return guarded([&] {
    Value& to = *from_c(&need(value, "value"));
    std::vector<int> lengths;
    double size = 1;
    for (size_t k = 0; k < num_dims; k++) {
      lengths.push_back((&need(dim, "dim"))[k]);
      size *= lengths.back() < 0 ? std::nan("") : lengths.back();
    }
    if (num_dims > 0 && size != static_cast<double>(to.size())) {
      throw std::invalid_argument("the dimensions do not fit the number of elements");
    }
    to.set_dim(std::move(lengths));
  });
}

yarf_status yarf_value_set_dim_names(yarf_value* value, size_t d, const char* const* names, size_t n) {
  return guarded([&] {
    Value& to = *from_c(&need(value, "value"));
    if (d >= to.dim().size() || n != static_cast<size_t>(to.dim()[d])) {
      throw std::invalid_argument("there must be a name for each place along a dimension that the value has");
    }
    std::vector<std::vector<std::string>> all = to.dim_names();
    all.resize(to.dim().size());
    all[d] = texts_from(names, n);
    to.set_dim(to.dim(), std::move(all));
  });
}

yarf_status yarf_list_add(yarf_value* list, const char* name, const yarf_value* value) {
  return add(list, name, [&] { return value_or_none(value); });
}
yarf_status yarf_list_give(yarf_value* list, const char* name, yarf_value* value) {
  const std::unique_ptr<Value> given(from_c(value));
  return add(list, name, [&] { return std::move(need(given.get(), "value")); });
}
yarf_status yarf_list_add_numbers(yarf_value* list, const char* name, const double* numbers, size_t n) {
  return add(list, name, [&] { return Value::numbers_of(numbers_from(numbers, n)); });
}
yarf_status yarf_list_add_texts(yarf_value* list, const char* name, const char* const* texts, size_t n) {
  return add(list, name, [&] { return Value::texts_of(texts_from(texts, n)); });
}
yarf_status yarf_list_add_factor(yarf_value* list, const char* name, const int32_t* codes, size_t n, const char* const* levels, size_t num_levels, int32_t ordered) {
  return add(list, name, [&] { return factor_from(codes, n, levels, num_levels, ordered); });
}

yarf_kind yarf_value_kind(const yarf_value* value) { return static_cast<yarf_kind>(value_or_none(value).kind()); }
size_t yarf_value_size(const yarf_value* value) { return value_or_none(value).size(); }
const double* yarf_value_numbers(const yarf_value* value) {
  const Value& v = value_or_none(value);
  return v.is_none() || v.is_text() || v.is_list() ? nullptr : v.numbers().data();
}
const char* yarf_value_text(const yarf_value* value, size_t i) {
  const Value& v = value_or_none(value);
  return v.is_text() ? c_text(v.texts(), i) : nullptr;
}
size_t yarf_value_num_levels(const yarf_value* value) {
  const Value& v = value_or_none(value);
  return v.is_factor() ? v.levels().size() : 0;
}
const char* yarf_value_level(const yarf_value* value, size_t i) {
  const Value& v = value_or_none(value);
  return v.is_factor() ? c_text(v.levels(), i) : nullptr;
}
int32_t yarf_value_is_ordered(const yarf_value* value) { return value_or_none(value).is_ordered() ? 1 : 0; }
int32_t yarf_value_has_names(const yarf_value* value) { return value_or_none(value).names().empty() ? 0 : 1; }
const char* yarf_value_name(const yarf_value* value, size_t i) {
  const Value& v = value_or_none(value);
  return i >= v.size() ? nullptr : v.names().empty() ? "" : c_text(v.names(), i);
}
size_t yarf_value_num_dims(const yarf_value* value) { return value_or_none(value).dim().size(); }
int32_t yarf_value_dim(const yarf_value* value, size_t k) {
  const std::vector<int>& dim = value_or_none(value).dim();
  return k < dim.size() ? dim[k] : -1;
}
const char* yarf_value_dim_name(const yarf_value* value, size_t k, size_t i) {
  const std::vector<std::vector<std::string>>& names = value_or_none(value).dim_names();
  return k < names.size() ? c_text(names[k], i) : nullptr;
}
const yarf_value* yarf_value_item(const yarf_value* list, size_t i) {
  const Value& v = value_or_none(list);
  return i < v.items().size() ? to_c(&v.items()[i]) : nullptr;
}
const yarf_value* yarf_value_find(const yarf_value* list, const char* name) {
  const yarf_value* found = nullptr;
  guarded([&] { found = to_c(value_or_none(list).find(&need(name, "name"))); });
  return found;
}
int32_t yarf_value_equal(const yarf_value* a, const yarf_value* b) { return value_or_none(a) == value_or_none(b) ? 1 : 0; }

// --- options ---

yarf_options* yarf_options_new(void) {
  return made<yarf_options>([] { return new yarf_options(); });
}
yarf_options* yarf_options_copy(const yarf_options* options) {
  return made<yarf_options>([&] { return new yarf_options(need(options, "options")); });
}
void yarf_options_free(yarf_options* options) { delete options; }

yarf_status yarf_set_none(yarf_options* options, const char* name) {
  return set(options, name, [] { return Value(); });
}
yarf_status yarf_set_flag(yarf_options* options, const char* name, int32_t flag) {
  return set(options, name, [&] { return Value::flag(flag != 0); });
}
yarf_status yarf_set_number(yarf_options* options, const char* name, double number) {
  return set(options, name, [&] { return Value::number(number); });
}
yarf_status yarf_set_whole(yarf_options* options, const char* name, int64_t number) {
  return set(options, name, [&] { return Value::whole(static_cast<double>(number)); });
}
yarf_status yarf_set_text(yarf_options* options, const char* name, const char* text) {
  return set(options, name, [&] { return Value::text(&need(text, "text")); });
}
yarf_status yarf_set_numbers(yarf_options* options, const char* name, const double* numbers, size_t n) {
  return set(options, name, [&] { return Value::numbers_of(numbers_from(numbers, n)); });
}
yarf_status yarf_set_texts(yarf_options* options, const char* name, const char* const* texts, size_t n) {
  return set(options, name, [&] { return Value::texts_of(texts_from(texts, n)); });
}
yarf_status yarf_set_factor(yarf_options* options, const char* name, const int32_t* codes, size_t n, const char* const* levels, size_t num_levels, int32_t ordered) {
  return set(options, name, [&] { return factor_from(codes, n, levels, num_levels, ordered); });
}
yarf_status yarf_set_value(yarf_options* options, const char* name, const yarf_value* value) {
  return set(options, name, [&] { return value_or_none(value); });
}
yarf_status yarf_give_value(yarf_options* options, const char* name, yarf_value* value) {
  const std::unique_ptr<Value> given(from_c(value));
  return set(options, name, [&] { return std::move(need(given.get(), "value")); });
}
int32_t yarf_is_set(const yarf_options* options, const char* name) {
  bool is_set = false;
  guarded([&] { is_set = need(options, "options").arguments.has(&need(name, "name")); });
  return is_set ? 1 : 0;
}
yarf_status yarf_set_first_index(yarf_options* options, int32_t first_index) {
  return guarded([&] {
    if (first_index != 0 && first_index != 1) {
      throw std::invalid_argument("'first_index' must be 0 or 1");
    }
    need(options, "options").arguments.first_index = first_index;
  });
}

// --- the caller ---

yarf_stop* yarf_stop_new(void) {
  return made<yarf_stop>([] { return new yarf_stop(); });
}
void yarf_stop_free(yarf_stop* stop) { delete stop; }
void yarf_stop_request(yarf_stop* stop) {
  if (stop != nullptr) {
    stop->raised = true;
  }
}
void yarf_stop_reset(yarf_stop* stop) {
  if (stop != nullptr) {
    stop->raised = false;
  }
}

yarf_caller* yarf_caller_new(void) {
  return made<yarf_caller>([] { return new yarf_caller(); });
}
void yarf_caller_free(yarf_caller* caller) { delete caller; }

yarf_status yarf_caller_set_num_threads(yarf_caller* caller, int32_t num_threads) {
  return guarded([&] {
    if (num_threads < 1) {
      throw std::invalid_argument("'num_threads' must be at least 1");
    }
    need(caller, "caller").caller.num_threads = num_threads;
  });
}
yarf_status yarf_caller_set_poll(yarf_caller* caller, yarf_poll_function poll, void* user) {
  return guarded([&] {
    need(caller, "caller").poll = poll == nullptr ? std::function<void()>() : [poll, user] { check(poll(user)); };
  });
}
yarf_status yarf_caller_set_stop(yarf_caller* caller, const yarf_stop* stop) {
  return guarded([&] { need(caller, "caller").stop = stop; });
}
yarf_status yarf_caller_set_print(yarf_caller* caller, yarf_text_function print, void* user) {
  return guarded([&] { need(caller, "caller").caller.print = text_function(print, user); });
}
yarf_status yarf_caller_set_note(yarf_caller* caller, yarf_text_function note, void* user) {
  return guarded([&] { need(caller, "caller").caller.note = text_function(note, user); });
}
yarf_status yarf_caller_set_warn(yarf_caller* caller, yarf_text_function warn, void* user) {
  return guarded([&] { need(caller, "caller").caller.warn = text_function(warn, user); });
}
yarf_status yarf_caller_set_on_step(yarf_caller* caller, yarf_step_function on_step, void* user) {
  return guarded([&] {
    std::function<void(const std::string&, const Value&)> f;
    if (on_step != nullptr) {
      f = [on_step, user](const std::string& what, const Value& results) { check(on_step(what.c_str(), to_c(&results), user)); };
    }
    need(caller, "caller").caller.on_step = f;
  });
}
yarf_status yarf_caller_set_draw_seed(yarf_caller* caller, yarf_seed_function draw_seed, void* user) {
  return guarded([&] {
    std::function<double()> f;
    if (draw_seed != nullptr) {
      f = [draw_seed, user] {
        double seed = 0;
        check(draw_seed(&seed, user));
        return seed;
      };
    }
    need(caller, "caller").caller.draw_seed = f;
  });
}
yarf_status yarf_caller_set_compiler(yarf_caller* caller, const char* compiler) {
  return guarded([&] { need(caller, "caller").caller.compiler = name_of(compiler); });
}
yarf_status yarf_caller_set_depends(yarf_caller* caller, const char* const* depends, size_t n) {
  return guarded([&] { need(caller, "caller").caller.depends = texts_from(depends, n); });
}
yarf_status yarf_caller_set_include_dirs(yarf_caller* caller, const char* const* include_dirs, size_t n) {
  return guarded([&] { need(caller, "caller").caller.include_dirs = texts_from(include_dirs, n); });
}
yarf_status yarf_caller_set_cache_dir(yarf_caller* caller, const char* cache_dir) {
  return guarded([&] { need(caller, "caller").caller.cache_dir = name_of(cache_dir); });
}
yarf_status yarf_caller_set_temp_dir(yarf_caller* caller, const char* temp_dir) {
  return guarded([&] { need(caller, "caller").caller.temp_dir = name_of(temp_dir); });
}
yarf_status yarf_caller_set_show(yarf_caller* caller, yarf_text_function show, int32_t animate, void* user) {
  return guarded([&] {
    Caller& to = need(caller, "caller").caller;
    to.show = text_function(show, user);
    to.animate = animate != 0;
  });
}

// --- models ---

yarf_status yarf_model_fit_bag(const yarf_options* options, const yarf_caller* caller, yarf_model** out) {
  return to_model(out, [&] { return Model::fit_bag(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_model_fit_tree(const yarf_options* options, const yarf_caller* caller, yarf_model** out) {
  return to_model(out, [&] { return Model::fit_tree(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_model_fit(const yarf_options* options, const yarf_caller* caller, yarf_model** out) {
  return to_model(out, [&] { return Model::fit(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_model_prepare(const yarf_options* options, const yarf_caller* caller, yarf_model** out) {
  return to_model(out, [&] { return Model::prepare(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_model_build(yarf_model* model, const yarf_caller* caller) {
  return guarded([&] { need(model, "model").model.build(caller_of(caller)); });
}
yarf_status yarf_model_duplicate(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.duplicate(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_model_update(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.update(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_model_add_trees(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.add_trees(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_model_merge(const yarf_model* const* models, size_t num_models, const yarf_caller* caller, yarf_model** out) {
  return to_model(out, [&] {
    std::vector<Model> all;
    for (size_t k = 0; k < num_models; k++) {
      all.push_back(need((&need(models, "models"))[k], "models").model);
    }
    return Model::merge(all, caller_of(caller));
  });
}
yarf_status yarf_model_copy(const yarf_model* model, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model; });
}
void yarf_model_free(yarf_model* model) { delete model; }

yarf_status yarf_model_status(const yarf_model* model, yarf_value** out) { return ask(model, out, &Model::status); }
yarf_status yarf_model_progress(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::progress); }
yarf_status yarf_model_finish(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::finish); }
yarf_status yarf_model_wait(const yarf_model* model, const yarf_caller* caller) {
  return guarded([&] { need(model, "model").model.wait(caller_of(caller)); });
}
yarf_status yarf_model_stop(const yarf_model* model) {
  return guarded([&] { need(model, "model").model.stop(); });
}
yarf_status yarf_model_track_oob_costs(const yarf_model* model, int32_t on) {
  return guarded([&] { need(model, "model").model.track_oob_costs(on != 0); });
}
yarf_status yarf_model_convergence(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::convergence); }

yarf_status yarf_model_describe(const yarf_model* model, yarf_value** out) { return ask(model, out, &Model::describe); }
yarf_status yarf_model_data(const yarf_model* model, yarf_value** out) { return ask(model, out, &Model::data); }
yarf_status yarf_model_features(const yarf_model* model, yarf_value** out) { return ask(model, out, &Model::features); }
yarf_status yarf_model_responses(const yarf_model* model, yarf_value** out) { return ask(model, out, &Model::responses); }
yarf_status yarf_model_feature_names(const yarf_model* model, yarf_value** out) {
  return to_value(out, [&] { return Value::texts_of(need(model, "model").model.feature_names()); });
}
yarf_status yarf_model_feature_columns(const yarf_model* model, yarf_value** out) {
  return to_value(out, [&] { return Value::array(Value::Kind::INDEX, need(model, "model").model.feature_columns()); });
}
yarf_status yarf_model_bootstrap_indices(const yarf_model* model, int32_t num_trees, yarf_value** out) {
  return to_value(out, [&] { return need(model, "model").model.bootstrap_indices(num_trees); });
}
yarf_status yarf_model_other_indices(const yarf_model* model, yarf_value** out) { return ask(model, out, &Model::other_indices); }
yarf_status yarf_model_samples_are_drawn(const yarf_model* model, int32_t* out) {
  return guarded([&] { need(out, "out") = need(model, "model").model.samples_are_drawn() ? 1 : 0; });
}

yarf_status yarf_model_predict(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::predict); }
yarf_status yarf_model_predict_if(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::predict_if); }
yarf_status yarf_model_predict_all_trees(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return ask(model, options, caller, out, &Model::predict_all_trees);
}
yarf_status yarf_model_node_ids(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::node_ids); }
yarf_status yarf_model_new_features(const yarf_model* model, const yarf_value* new_data, const yarf_caller* caller, yarf_value** out) {
  return to_value(out, [&] { return need(model, "model").model.new_features(*from_c(&need(new_data, "new_data")), caller_of(caller)); });
}

yarf_status yarf_model_oob_results(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::oob_results); }
yarf_status yarf_model_validation_results(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::validation_results); }
yarf_status yarf_model_test_results(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::test_results); }
yarf_status yarf_model_validation_rows(const yarf_model* model, const yarf_options* options, yarf_value** out) { return ask(model, options, out, &Model::validation_rows); }
yarf_status yarf_model_calibrate(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.calibrate(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_model_threshold(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.threshold(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_model_corrections(const yarf_model* model, yarf_value** out) { return ask(model, out, &Model::corrections); }
yarf_status yarf_model_set_corrections(yarf_model* model, const yarf_value* corrections) {
  return guarded([&] { need(model, "model").model.set_corrections(*from_c(&need(corrections, "corrections"))); });
}

yarf_status yarf_model_shrink(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::shrink); }
yarf_status yarf_model_prune(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::prune); }
yarf_status yarf_model_set_custom_functions(const yarf_model* model, const yarf_options* scripts, const yarf_caller* caller) {
  return guarded([&] { need(model, "model").model.set_custom_functions(arguments_of(scripts), caller_of(caller)); });
}

yarf_status yarf_model_importance(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::importance); }
yarf_status yarf_model_importance_test(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return ask(model, options, caller, out, &Model::importance_test);
}
yarf_status yarf_model_interactions(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::interactions); }
yarf_status yarf_model_prevalence(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::prevalence); }
yarf_status yarf_model_select(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::select); }
yarf_status yarf_model_rules(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::rules); }
yarf_status yarf_model_proximity(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::proximity); }
yarf_status yarf_model_outliers(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::outliers); }
yarf_status yarf_model_map(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::map); }
yarf_status yarf_model_variable_counts(const yarf_model* model, const yarf_options* options, yarf_value** out) { return ask(model, options, out, &Model::variable_counts); }
yarf_status yarf_model_interaction_counts(const yarf_model* model, const yarf_options* options, yarf_value** out) { return ask(model, options, out, &Model::interaction_counts); }
yarf_status yarf_model_predict_rules(const yarf_model* model, const yarf_value* rules, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return to_value(out, [&] { return need(model, "model").model.predict_rules(*from_c(&need(rules, "rules")), arguments_of(options), caller_of(caller)); });
}

yarf_status yarf_model_tree_sizes(const yarf_model* model, yarf_value** out) { return ask(model, out, &Model::tree_sizes); }
yarf_status yarf_model_tree_nodes(const yarf_model* model, const yarf_options* options, yarf_value** out) { return ask(model, options, out, &Model::tree_nodes); }
yarf_status yarf_model_tree_samples(const yarf_model* model, const yarf_options* options, yarf_value** out) { return ask(model, options, out, &Model::tree_samples); }
yarf_status yarf_model_compare_nodes(const yarf_model* model, const yarf_options* options, yarf_value** out) { return ask(model, options, out, &Model::compare_nodes); }
yarf_status yarf_model_node_rows(const yarf_model* model, const yarf_options* options, yarf_value** out) { return ask(model, options, out, &Model::node_rows); }
yarf_status yarf_model_paths(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &Model::paths); }

yarf_status yarf_model_export(const yarf_model* model, const yarf_value* for_language, unsigned char** bytes, size_t* size) {
  if (bytes != nullptr) {
    *bytes = nullptr;
  }
  if (size != nullptr) {
    *size = 0;
  }
  return guarded([&] {
    need(bytes, "bytes");
    need(size, "size");
    const std::vector<unsigned char> all = bytes_of(model, for_language);
    *bytes = static_cast<unsigned char*>(std::malloc(all.size() + 1));
    if (*bytes == nullptr) {
      throw std::bad_alloc();
    }
    std::copy(all.begin(), all.end(), *bytes);
    *size = all.size();
  });
}
void yarf_bytes_free(unsigned char* bytes) { std::free(bytes); }
yarf_status yarf_model_export_file(const yarf_model* model, const yarf_value* for_language, const char* path) {
  return guarded([&] {
    need(path, "path");
    const std::vector<unsigned char> all = bytes_of(model, for_language);  // before an old file is overwritten
    File to(path, "wb");
    const bool written = std::fwrite(all.data(), 1, all.size(), to.file) == all.size();
    const bool closed = std::fclose(to.file) == 0;
    to.file = nullptr;
    if (!written || !closed) {
      throw std::runtime_error(std::string("the file \"") + path + "\" could not be written");
    }
  });
}
yarf_status yarf_model_import(const unsigned char* bytes, size_t size, const yarf_options* options, const yarf_caller* caller, yarf_model** out, yarf_value** for_language) {
  return import_from([&] { return std::vector<unsigned char>(&need(bytes, "bytes"), bytes + size); }, options, caller, out, for_language);
}
yarf_status yarf_model_import_file(const char* path, const yarf_options* options, const yarf_caller* caller, yarf_model** out, yarf_value** for_language) {
  return import_from(
      [&] {
        const File from(path, "rb");
        std::vector<unsigned char> all, part(1 << 16);
        while (const size_t n = std::fread(part.data(), 1, part.size(), from.file)) {
          all.insert(all.end(), part.begin(), part.begin() + static_cast<std::ptrdiff_t>(n));
        }
        if (std::ferror(from.file) != 0) {
          throw std::runtime_error(std::string("the file \"") + path + "\" could not be read");
        }
        return all;
      },
      options, caller, out, for_language);
}

yarf_status yarf_model_summary(const yarf_model* model, const yarf_value* oob_results, yarf_value** out) {
  return to_value(out, [&] { return Value::text(need(model, "model").model.summary(oob_results == nullptr ? Value::list() : *from_c(oob_results))); });
}

// --- models of several forests ---

yarf_status yarf_boosted_fit(const yarf_options* options, const yarf_caller* caller, yarf_boosted** out) {
  return to_model(out, [&] { return BoostedModel::fit(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_boosted_assemble(const yarf_model* first, const yarf_model* second, const yarf_value* results, yarf_boosted** out) {
  return to_model(out, [&] { return BoostedModel::assemble(need(first, "first").model, need(second, "second").model, *from_c(&need(results, "results"))); });
}
void yarf_boosted_free(yarf_boosted* model) { delete model; }
yarf_status yarf_boosted_predict(const yarf_boosted* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &BoostedModel::predict); }
yarf_status yarf_boosted_results(const yarf_boosted* model, yarf_value** out) {
  return to_value(out, [&] { return need(model, "model").model.results(); });
}
yarf_status yarf_boosted_summary(const yarf_boosted* model, yarf_value** out) { return ask(model, out, &BoostedModel::summary); }
yarf_status yarf_boosted_first(const yarf_boosted* model, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.first(); });
}
yarf_status yarf_boosted_second(const yarf_boosted* model, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.second(); });
}

yarf_status yarf_offset_fit(const yarf_options* options, const yarf_caller* caller, yarf_offset** out) {
  return to_model(out, [&] { return OffsetModel::fit(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_offset_assemble(const yarf_model* forest, const yarf_value* results, yarf_offset** out) {
  return to_model(out, [&] { return OffsetModel::assemble(need(forest, "forest").model, *from_c(&need(results, "results"))); });
}
void yarf_offset_free(yarf_offset* model) { delete model; }
yarf_status yarf_offset_predict(const yarf_offset* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &OffsetModel::predict); }
yarf_status yarf_offset_results(const yarf_offset* model, yarf_value** out) {
  return to_value(out, [&] { return need(model, "model").model.results(); });
}
yarf_status yarf_offset_summary(const yarf_offset* model, yarf_value** out) { return ask(model, out, &OffsetModel::summary); }
yarf_status yarf_offset_forest(const yarf_offset* model, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.forest(); });
}

yarf_status yarf_ordinal_fit(const yarf_options* options, const yarf_caller* caller, yarf_ordinal** out) {
  return to_model(out, [&] { return OrdinalModel::fit(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_ordinal_assemble(const yarf_model* forest, const yarf_value* results, yarf_ordinal** out) {
  return to_model(out, [&] { return OrdinalModel::assemble(need(forest, "forest").model, *from_c(&need(results, "results"))); });
}
void yarf_ordinal_free(yarf_ordinal* model) { delete model; }
yarf_status yarf_ordinal_predict(const yarf_ordinal* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &OrdinalModel::predict); }
yarf_status yarf_ordinal_results(const yarf_ordinal* model, yarf_value** out) {
  return to_value(out, [&] { return need(model, "model").model.results(); });
}
yarf_status yarf_ordinal_summary(const yarf_ordinal* model, yarf_value** out) { return ask(model, out, &OrdinalModel::summary); }
yarf_status yarf_ordinal_forest(const yarf_ordinal* model, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.forest(); });
}

yarf_status yarf_local_linear_fit(const yarf_model* forest, const yarf_options* options, const yarf_caller* caller, yarf_local_linear** out) {
  return to_model(out, [&] { return LocalLinearModel::fit(need(forest, "forest").model, arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_local_linear_assemble(const yarf_model* forest, const yarf_value* results, yarf_local_linear** out) {
  return to_model(out, [&] { return LocalLinearModel::assemble(need(forest, "forest").model, *from_c(&need(results, "results"))); });
}
void yarf_local_linear_free(yarf_local_linear* model) { delete model; }
yarf_status yarf_local_linear_predict(const yarf_local_linear* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &LocalLinearModel::predict); }
yarf_status yarf_local_linear_results(const yarf_local_linear* model, yarf_value** out) {
  return to_value(out, [&] { return need(model, "model").model.results(); });
}
yarf_status yarf_local_linear_summary(const yarf_local_linear* model, yarf_value** out) { return ask(model, out, &LocalLinearModel::summary); }
yarf_status yarf_local_linear_forest(const yarf_local_linear* model, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.forest(); });
}

yarf_status yarf_isolation_fit(const yarf_options* options, const yarf_caller* caller, yarf_isolation** out) {
  return to_model(out, [&] { return IsolationModel::fit(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_isolation_assemble(const yarf_model* forest, const yarf_value* results, yarf_isolation** out) {
  return to_model(out, [&] { return IsolationModel::assemble(need(forest, "forest").model, *from_c(&need(results, "results"))); });
}
void yarf_isolation_free(yarf_isolation* model) { delete model; }
yarf_status yarf_isolation_predict(const yarf_isolation* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &IsolationModel::predict); }
yarf_status yarf_isolation_results(const yarf_isolation* model, yarf_value** out) {
  return to_value(out, [&] { return need(model, "model").model.results(); });
}
yarf_status yarf_isolation_summary(const yarf_isolation* model, const yarf_options* options, yarf_value** out) {
  return to_value(out, [&] { return Value::text(need(model, "model").model.summary(arguments_of(options))); });
}
yarf_status yarf_isolation_forest(const yarf_isolation* model, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.forest(); });
}

yarf_status yarf_causal_fit(const yarf_options* options, const yarf_caller* caller, yarf_causal** out) {
  return to_model(out, [&] { return CausalModel::fit(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_causal_assemble(const yarf_model* forest, const yarf_value* results, yarf_causal** out) {
  return to_model(out, [&] { return CausalModel::assemble(need(forest, "forest").model, *from_c(&need(results, "results"))); });
}
void yarf_causal_free(yarf_causal* model) { delete model; }
yarf_status yarf_causal_predict(const yarf_causal* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &CausalModel::predict); }
yarf_status yarf_causal_average_effect(const yarf_causal* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &CausalModel::average_effect); }
yarf_status yarf_causal_heterogeneity(const yarf_causal* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &CausalModel::heterogeneity); }
yarf_status yarf_causal_results(const yarf_causal* model, yarf_value** out) {
  return to_value(out, [&] { return need(model, "model").model.results(); });
}
yarf_status yarf_causal_summary(const yarf_causal* model, yarf_value** out) { return ask(model, out, &CausalModel::summary); }
yarf_status yarf_causal_forest(const yarf_causal* model, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.forest(); });
}

yarf_status yarf_mixed_fit(const yarf_options* options, const yarf_caller* caller, yarf_mixed** out) {
  return to_model(out, [&] { return MixedModel::fit(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_mixed_assemble(const yarf_model* forest, const yarf_value* results, yarf_mixed** out) {
  return to_model(out, [&] { return MixedModel::assemble(need(forest, "forest").model, *from_c(&need(results, "results"))); });
}
void yarf_mixed_free(yarf_mixed* model) { delete model; }
yarf_status yarf_mixed_predict(const yarf_mixed* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &MixedModel::predict); }
yarf_status yarf_mixed_results(const yarf_mixed* model, yarf_value** out) {
  return to_value(out, [&] { return need(model, "model").model.results(); });
}
yarf_status yarf_mixed_summary(const yarf_mixed* model, yarf_value** out) { return ask(model, out, &MixedModel::summary); }
yarf_status yarf_mixed_forest(const yarf_mixed* model, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.forest(); });
}

yarf_status yarf_counts_fit(const yarf_options* options, const yarf_caller* caller, yarf_counts** out) {
  return to_model(out, [&] { return CountsModel::fit(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_counts_assemble(const yarf_model* zero, const yarf_model* counts, const yarf_value* results, yarf_counts** out) {
  return to_model(out, [&] { return CountsModel::assemble(zero == nullptr ? Model() : zero->model, need(counts, "counts").model, *from_c(&need(results, "results"))); });
}
void yarf_counts_free(yarf_counts* model) { delete model; }
yarf_status yarf_counts_predict(const yarf_counts* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) { return ask(model, options, caller, out, &CountsModel::predict); }
yarf_status yarf_counts_results(const yarf_counts* model, yarf_value** out) {
  return to_value(out, [&] { return need(model, "model").model.results(); });
}
yarf_status yarf_counts_summary(const yarf_counts* model, yarf_value** out) { return ask(model, out, &CountsModel::summary); }
yarf_status yarf_counts_zero_forest(const yarf_counts* model, yarf_model** out) {
  return to_model(out, [&] {
    const Model zero = need(model, "model").model.zero();
    zero.core();  // or an error
    return zero;
  });
}
yarf_status yarf_counts_forest(const yarf_counts* model, yarf_model** out) {
  return to_model(out, [&] { return need(model, "model").model.counts(); });
}

yarf_status yarf_tune(const yarf_options* options, const yarf_caller* caller, yarf_model** model, yarf_value** results) {
  if (model != nullptr) {
    *model = nullptr;
  }
  if (results != nullptr) {
    *results = nullptr;
  }
  return guarded([&] {
    yarf::api::Tuned tuned = yarf::api::tune(arguments_of(options), caller_of(caller));
    std::unique_ptr<yarf_model> best(new yarf_model{std::move(tuned.model)});
    if (results != nullptr) {
      *results = new_value(std::move(tuned.results));
    }
    if (model != nullptr) {
      *model = best.release();
    }
  });
}
yarf_status yarf_summary_of_tuning(const yarf_value* results, int32_t num_rows, yarf_value** out) {
  return to_value(out, [&] { return Value::text(yarf::api::summary_of_tuning(*from_c(&need(results, "results")), num_rows)); });
}
yarf_status yarf_roc(const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return to_value(out, [&] { return yarf::api::roc(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_model_fit_test(const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return to_value(out, [&] { return yarf::api::model_fit_test(arguments_of(options), caller_of(caller)); });
}
yarf_status yarf_area_under_curve(const yarf_options* options, double* out) {
  return guarded([&] { need(out, "out") = yarf::api::area_under_curve(arguments_of(options)); });
}

// --- plots ---

yarf_status yarf_plot_diagnostics(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return plot(model, options, caller, out, yarf::api::plot_diagnostics);
}
yarf_status yarf_plot_calibration(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return plot(model, options, caller, out, yarf::api::plot_calibration);
}
yarf_status yarf_plot_split_values(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return plot(model, options, caller, out, yarf::api::plot_split_values);
}
yarf_status yarf_plot_first_depths(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return plot(model, options, caller, out, yarf::api::plot_first_depths);
}
yarf_status yarf_plot_boundaries(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return plot(model, options, caller, out, yarf::api::plot_boundaries);
}
yarf_status yarf_plot_importance_matrix(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return plot(model, options, caller, out, yarf::api::plot_importance_matrix);
}
yarf_status yarf_plot_interactions(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return plot(model, options, caller, out, yarf::api::plot_interactions);
}
yarf_status yarf_tree_picture(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return plot(model, options, caller, out, yarf::api::tree_picture);
}
yarf_status yarf_tree_html(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out) {
  return plot(model, options, caller, out, yarf::api::tree_html);
}
yarf_status yarf_plot_importance(const yarf_value* importance, const yarf_options* options, yarf_value** out) { return plot(importance, options, out, yarf::api::plot_importance); }
yarf_status yarf_plot_importance_test(const yarf_value* test, const yarf_options* options, yarf_value** out) { return plot(test, options, out, yarf::api::plot_importance_test); }
yarf_status yarf_plot_tuning(const yarf_value* results, const yarf_options* options, yarf_value** out) { return plot(results, options, out, yarf::api::plot_tuning); }
yarf_status yarf_plot_rates(const yarf_options* options, yarf_value** out) {
  return to_value(out, [&] { return yarf::api::plot_rates(arguments_of(options)); });
}

// --- the library ---

const char* yarf_version(void) { return YARF_VERSION; }
yarf_status yarf_build_info(yarf_value** out) { return to_value(out, yarf::api::build_info); }
yarf_status yarf_compile_custom_functions(const yarf_options* scripts, const yarf_caller* caller, yarf_value** out) {
  return to_value(out, [&] { return yarf::api::compile_custom_functions(arguments_of(scripts), caller_of(caller)); });
}
yarf_status yarf_forget_custom_functions(void) {
  return guarded([] { yarf::api::forget_custom_functions(); });
}
yarf_status yarf_javascript(const char* code, yarf_value** out) {
  return to_value(out, [&] { return Value::text(yarf::api::javascript(&need(code, "code"))); });
}
yarf_status yarf_shared_beginning(const char* first, const char* second, yarf_value** out) {
  return to_value(out, [&] { return Value::text(yarf::api::shared_beginning(&need(first, "first"), &need(second, "second"))); });
}
yarf_status yarf_summary_of_importance(const yarf_value* results, const yarf_options* options, yarf_value** out) {
  return to_value(out, [&] { return Value::text(yarf::api::summary_of_importance(*from_c(&need(results, "results")), arguments_of(options))); });
}
yarf_status yarf_summary_of_interactions(const yarf_value* results, const yarf_options* options, yarf_value** out) {
  return to_value(out, [&] { return Value::text(yarf::api::summary_of_interactions(*from_c(&need(results, "results")), arguments_of(options))); });
}
yarf_status yarf_summary_of_selection(const yarf_value* results, const yarf_options* options, yarf_value** out) {
  return to_value(out, [&] { return Value::text(yarf::api::summary_of_selection(*from_c(&need(results, "results")), arguments_of(options))); });
}
yarf_status yarf_summary_of_node(const yarf_value* node, yarf_value** out) {
  return to_value(out, [&] { return Value::text(yarf::api::summary_of_node(*from_c(&need(node, "node")))); });
}
yarf_status yarf_summary_of_rules(const yarf_value* results, const yarf_options* options, yarf_value** out) {
  return to_value(out, [&] { return Value::text(yarf::api::summary_of_rules(*from_c(&need(results, "results")), arguments_of(options))); });
}
yarf_status yarf_argument_names(yarf_value** out) {
  return to_value(out, [] { return Value::texts_of(yarf::api::argument_names()); });
}
yarf_status yarf_custom_functions(yarf_value** out) { return to_value(out, yarf::api::custom_functions); }

}  // extern "C"
