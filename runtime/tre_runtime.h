// Included by every generated C file. Must not include a system header that
// declares functions: those could clash with a program's own names.
#ifndef TRE_RUNTIME_H
#define TRE_RUNTIME_H

#include <stdint.h>

// Prints "file:line:column: panic: message" to stderr and exits with 101.
_Noreturn void rt_panic(const char *file, int64_t line, int64_t column,
                        const char *message);

// Ends the program with the code. Panics if it is not from 0 to 255.
_Noreturn void rt_exit(const char *file, int64_t line, int64_t column,
                       int64_t code);

// Prints the number and a newline to stdout.
void rt_print_int(int64_t value);

// The program's `fn main() -> int`, defined by the generated code.
int64_t tre_main(void);

#endif
