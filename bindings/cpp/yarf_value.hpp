// What goes into the engine and comes out of it, for every language: one kind of value for all arguments and results
#ifndef YARF_VALUE_HPP
#define YARF_VALUE_HPP

#include <cstddef>
#include <initializer_list>
#include <limits>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

namespace yarf {
namespace api {

// Nothing, or an array of flags, numbers, indices or texts, or a list of values. A single number is an array of one. A language converts these to its own types and back, once for all functions.
class Value {
 public:
  enum class Kind {
    NONE = 0,    // NULL, None, nil: an argument that is not given, or a result that does not exist
    FLAG = 1,    // 0 or 1; NaN: missing
    NUMBER = 2,  // NaN: missing
    WHOLE = 3,   // numbers without a fraction, for languages that have integers
    INDEX = 4,   // of rows, columns, trees or classes, from 0. Languages that count from 1 add 1 to results
    TEXT = 5,    // in UTF-8
    LIST = 6,    // also a table: a column for each element, with its name
    FACTOR = 7   // numbers() are the places of the values in levels(), from 0; NaN: missing
  };

  Value() = default;
  static Value flag(bool x) { return Value(Kind::FLAG, {x ? 1.0 : 0.0}); }
  static Value number(double x) { return Value(Kind::NUMBER, {x}); }
  static Value whole(double x) { return Value(Kind::WHOLE, {x}); }
  static Value text(std::string x) { return Value(std::vector<std::string>(1, std::move(x))); }
  static Value numbers_of(std::vector<double> x) { return Value(Kind::NUMBER, std::move(x)); }
  template <class Numbers>
  static Value array(Kind kind, const Numbers& x) {
    return Value(kind, std::vector<double>(x.begin(), x.end()));
  }
  static Value texts_of(std::vector<std::string> x) { return Value(std::move(x)); }
  static Value factor(std::vector<double> codes, std::vector<std::string> levels, bool ordered = false) {
    Value v(Kind::FACTOR, std::move(codes));
    v.texts_ = std::move(levels);
    v.ordered_ = ordered;
    return v;
  }
  static Value list() {
    Value v;
    v.kind_ = Kind::LIST;
    return v;
  }

  Kind kind() const { return kind_; }
  bool is_none() const { return kind_ == Kind::NONE; }
  bool is_numeric() const { return kind_ == Kind::NUMBER || kind_ == Kind::WHOLE || kind_ == Kind::INDEX; }
  bool is_text() const { return kind_ == Kind::TEXT; }
  bool is_factor() const { return kind_ == Kind::FACTOR; }
  const std::vector<std::string>& levels() const { return texts_; }  // of a factor
  bool is_ordered() const { return ordered_; }
  bool is_list() const { return kind_ == Kind::LIST; }
  std::size_t size() const { return is_list() ? items_.size() : is_text() ? texts_.size() : numbers_.size(); }

  const std::vector<double>& numbers() const { return numbers_; }
  std::vector<double>& numbers() { return numbers_; }
  const std::vector<std::string>& texts() const { return texts_; }
  const std::vector<Value>& items() const { return items_; }

  // of the elements: empty, or one for each, "" for those without
  const std::vector<std::string>& names() const { return names_; }
  Value& set_names(std::vector<std::string> names) {
    names_ = std::move(names);
    return *this;
  }
  // Column-major; empty for a vector. dim_names: empty, or for each dimension the names, or none
  const std::vector<int>& dim() const { return dim_; }
  const std::vector<std::vector<std::string>>& dim_names() const { return dim_names_; }
  // for functions that need them: throws std::invalid_argument unless there is a name for each place along dimension d
  const std::vector<std::string>& names_along(std::size_t d) const;
  Value& set_dim(std::vector<int> dim, std::vector<std::vector<std::string>> dim_names = {}) {
    dim_ = std::move(dim);
    dim_names_ = std::move(dim_names);
    return *this;
  }

  // --- lists ---
  Value& add(const std::string& name, Value value) {  // at the end
    kind_ = Kind::LIST;
    names_.push_back(name);
    items_.push_back(std::move(value));
    return *this;
  }
  Value& append(Value value) { return add("", std::move(value)); }
  Value& set(const std::string& name, Value value) {  // in the place of one with this name, or at the end
    if (Value* old = find(name)) {
      *old = std::move(value);
      return *this;
    }
    return add(name, std::move(value));
  }
  void remove(const std::string& name);
  const Value* find(const std::string& name) const {  // nullptr: there is none
    for (std::size_t i = 0; i < items_.size(); i++) {
      if (names_[i] == name) {
        return &items_[i];
      }
    }
    return nullptr;
  }
  Value* find(const std::string& name) { return const_cast<Value*>(static_cast<const Value*>(this)->find(name)); }
  const Value& at(const std::string& name) const;  // throws std::out_of_range
  bool has(const std::string& name) const {        // and is it something?
    const Value* found = find(name);
    return found != nullptr && !found->is_none();
  }

  // the first element. They throw std::logic_error for another kind or an empty array
  double as_number() const;
  bool as_flag() const { return as_number() != 0; }
  const std::string& as_text() const;

  bool operator==(const Value& other) const;  // NaN is equal to NaN
  bool operator!=(const Value& other) const { return !(*this == other); }

 private:
  Value(Kind kind, std::vector<double> numbers) : kind_(kind), numbers_(std::move(numbers)) {}
  explicit Value(std::vector<std::string> texts) : kind_(Kind::TEXT), texts_(std::move(texts)) {}

  Kind kind_ = Kind::NONE;
  bool ordered_ = false;
  std::vector<double> numbers_;
  std::vector<std::string> texts_;
  std::vector<Value> items_;
  std::vector<std::string> names_;
  std::vector<int> dim_;
  std::vector<std::vector<std::string>> dim_names_;
};

// A named list of results, in a fixed order
typedef Value Results;

// The arguments of a function by their names, which are those of the R package in every language. An argument that is not there, or is NONE, has its default, which only the engine knows. All functions throw
// std::invalid_argument, with a text for the user, for a name they do not have, a value of the wrong kind, and arguments that do not go together.
class Arguments {
 public:
  Arguments() : values_(Value::list()) {}
  Arguments(std::initializer_list<std::pair<const char*, Value>> values) : Arguments() {
    for (const auto& value : values) {
      set(value.first, value.second);
    }
  }
  Arguments& set(const std::string& name, Value value) {
    values_.set(name, std::move(value));
    return *this;
  }
  Arguments& set(const std::string& name, bool value) { return set(name, Value::flag(value)); }
  Arguments& set(const std::string& name, int value) { return set(name, Value::whole(value)); }
  Arguments& set(const std::string& name, double value) { return set(name, Value::number(value)); }
  Arguments& set(const std::string& name, const char* value) { return set(name, Value::text(value)); }
  Arguments& set(const std::string& name, std::string value) { return set(name, Value::text(std::move(value))); }
  void remove(const std::string& name) { values_.remove(name); }
  bool has(const std::string& name) const { return values_.has(name); }  // given, and not NONE
  const Value* find(const std::string& name) const { return values_.has(name) ? values_.find(name) : nullptr; }
  const Value& all() const { return values_; }

  // The number that this language gives to the first row, column and tree: 0, or 1 as in R, Julia and MATLAB. It is for the numbers in the arguments, and in the texts of errors.
  int first_index = 0;

 private:
  Value values_;
};

}  // namespace api
}  // namespace yarf

#endif
