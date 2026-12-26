// Numbers to bytes and back, for saved forests and model files
#ifndef YARF_BYTES_H
#define YARF_BYTES_H

#include "yarf_forest.h"

#include <cstring>

// The lowest byte comes first on every machine. Lists and texts begin with their length in 32 bits, so none may have 2^32 elements or more.
namespace yarf {

inline bool highest_byte_first() {
  const std::uint16_t one = 1;
  unsigned char first;
  std::memcpy(&first, &one, 1);
  return first == 0;
}

class Writer {
 public:
  std::vector<unsigned char> bytes;

  // T: a type of numbers with a fixed size
  template <class T>
  void put(T value) {
    unsigned char raw[sizeof(T)];
    std::memcpy(raw, &value, sizeof(T));
    if (highest_byte_first()) {
      std::reverse(raw, raw + sizeof(T));
    }
    bytes.insert(bytes.end(), raw, raw + sizeof(T));
  }

  template <class T>
  void put_all(const std::vector<T>& values) {
    put<std::uint32_t>(static_cast<std::uint32_t>(values.size()));
    for (const T& value : values) {
      put(value);
    }
  }

  void put_text(const std::string& text) {
    put<std::uint32_t>(static_cast<std::uint32_t>(text.size()));
    bytes.insert(bytes.end(), text.begin(), text.end());
  }
};

// Throws std::runtime_error where the bytes end too early, before any memory is asked for. The bytes belong to the caller and must stay until
// the reader is done.
class Reader {
 public:
  // what: the thing that is read, for the messages: "saved forest"
  Reader(const unsigned char* bytes, std::size_t size, const char* what) : at_(bytes), left_(size), what_(what) {}

  template <class T>
  T get() {
    need(1, sizeof(T));
    unsigned char raw[sizeof(T)];
    std::memcpy(raw, at_, sizeof(T));
    if (highest_byte_first()) {
      std::reverse(raw, raw + sizeof(T));
    }
    T value;
    std::memcpy(&value, raw, sizeof(T));
    at_ += sizeof(T);
    left_ -= sizeof(T);
    return value;
  }

  template <class T>
  std::vector<T> get_all() {
    const std::uint32_t size = get<std::uint32_t>();
    need(size, sizeof(T));
    std::vector<T> values(size);
    for (T& value : values) {
      value = get<T>();
    }
    return values;
  }

  std::string get_text() {
    const std::vector<unsigned char> bytes = get_bytes(get<std::uint32_t>());
    return std::string(bytes.begin(), bytes.end());
  }

  std::vector<unsigned char> get_bytes(std::uint64_t size) {
    need(size, 1);
    std::vector<unsigned char> bytes(at_, at_ + size);
    at_ += size;
    left_ -= static_cast<std::size_t>(size);
    return bytes;
  }

  // the number of bytes that are not read yet
  std::size_t left() const { return left_; }

  [[noreturn]] void damaged(const std::string& why) const {
    throw std::runtime_error(std::string("the ") + what_ + " is damaged: " + why);
  }

 private:
  const unsigned char* at_;
  std::size_t left_;
  const char* what_;

  // throws unless so many elements are left
  void need(std::uint64_t num, std::size_t size_of_each) const {
    if (left_ / size_of_each < num) {
      damaged("it ends too early");
    }
  }
};

}  // namespace yarf

#endif
