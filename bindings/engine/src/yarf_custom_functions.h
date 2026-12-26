// The list of the custom functions, and the C++ source that is made of the code of the user
#ifndef YARF_CUSTOM_FUNCTIONS_H
#define YARF_CUSTOM_FUNCTIONS_H

#include "yarf_forest.h"

// Custom functions: from the code of the user to one C++ source with a hook (see Hooks in YARF.h) for each of them. yarf_toolchain.h
// compiles it.
//
// A new hook needs a member of Hooks, a row in custom_function_specs(), a name in YARF_ALL_HOOKS, a function in yarf_javascript.cpp and an argument in R.
namespace yarf {

struct CustomFunctionSpec {
  const char* hook;        // the member of Hooks
  const char* argument;    // the argument that gives the code
  const char* function;    // the function that must be in the code
  const char* parameters;  // of the hook, without `error`
  const char* body;        // of the hook: any statements. Every %s becomes the namespace of the code.
};

const std::vector<CustomFunctionSpec>& custom_function_specs();
// throws std::invalid_argument if there is no such hook, as copy_hook() does
const CustomFunctionSpec& custom_function_spec(const std::string& hook);

// to.<hook> = from.<hook>
void copy_hook(Hooks& to, const Hooks& from, const std::string& hook);

// is there any custom function?
bool any_hook(const Hooks& hooks);

struct CustomScript {
  std::string hook;  // the member of Hooks
  std::string code;  // C++, or JavaScript with its mark
};

// Throws std::invalid_argument if the code looks like JavaScript but is not marked as such (see yarf_javascript.h), or does not call or define
// `function` (nullptr: not checked)
void check_script(const std::string& code, const std::string& argument, const char* function);

// Each script gets a namespace yarf_<hook>, so that helpers with the same name do not clash. Its lines with #include and
// // [[...]] go to the top. header_hash: a hash of YARF.h, so that nothing compiled for another version of it is used again.
std::string custom_functions_source(const std::vector<CustomScript>& scripts, const std::string& shared_scripts,
                                    const std::string& header_hash);

// the body with name_space for every %s
std::string fill_in(const std::string& body, const std::string& name_space);

}  // namespace yarf

#endif
