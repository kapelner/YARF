/* Compiles QuickJS-ng for use in a program that must go on: it may neither end it nor write to its standard output (R CMD check looks for
   both). The release is in quickjs-amalgam.h, without its lines with #pragma GCC diagnostic, which R CMD check does not accept either:
   empty those again in a new release. */
#include <stdio.h>
#include <stdlib.h>

/* QuickJS calls abort() if it finds an error in itself. This one jumps out of it: see survives() in yarf_javascript.cpp. */
#if defined(__GNUC__)
__attribute__((noreturn))
#endif
extern void yarf_quickjs_abort(void);

/* what it prints is for its own developers */
static inline int yarf_quickjs_printf(const char *format, ...) {
  (void)format;
  return 0;
}

/* with arguments, so that __attribute__((format(printf, 1, 2))) stays */
#define abort() yarf_quickjs_abort()
#define printf(...) yarf_quickjs_printf(__VA_ARGS__)

#include "quickjs-amalgam.h"
