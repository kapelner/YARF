// Custom functions in JavaScript
#ifndef YARF_JAVASCRIPT_H
#define YARF_JAVASCRIPT_H

#include "yarf_custom_functions.h"

// They are run by QuickJS-ng (yarf_quickjs.c). They need no compiler and can only reach what they are given here, but are
// slower than C++. The functions, their arguments and the members of nodes, trees etc. have the names of C++.
namespace yarf {

// Code in JavaScript has this as its first line, so that models, files and other languages need nothing else to tell it from C++.
// js("...") of the languages puts it there.
extern const char* const JAVASCRIPT_MARK;
bool is_javascript_code(const std::string& code);

// Sets the hook of a script. shared_scripts: JavaScript that is run before it, with or without the mark. Throws std::invalid_argument if the code
// has an error or lacks the function. The same script is set up once and stays in memory until the program ends, as compiled functions do.
void set_javascript_hook(Hooks& hooks, const CustomScript& script, const std::string& shared_scripts);

// Every thread that runs JavaScript has an interpreter of its own, which stays until the thread calls this: at its end, or whenever it needs no
// more JavaScript for a while (a new one is made when needed). The threads of the engine do it with a CloseJavascript; those of the program,
// which run a hook now and then, should do it before they end. Not in a hook.
void close_javascript();
struct CloseJavascript {
  CloseJavascript() = default;
  CloseJavascript(const CloseJavascript&) = delete;
  CloseJavascript& operator=(const CloseJavascript&) = delete;
  ~CloseJavascript() { close_javascript(); }
};
int num_open_javascript();  // the interpreters of all threads, for the tests

// For the tests: gives the scripts that are set after it a function fail_inside(), which does what QuickJS does if it finds an error in itself
extern bool javascript_can_fail_inside;

}  // namespace yarf

#endif
