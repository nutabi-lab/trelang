#include "tre_runtime.h"

#include <stdio.h>
#include <stdlib.h>

enum { PANIC_EXIT_CODE = 101 };

_Noreturn void rt_panic(const char *file, int64_t line, int64_t column,
                        const char *message) {
    fflush(stdout);
    fprintf(stderr, "%s:%lld:%lld: panic: %s\n", file, (long long)line,
            (long long)column, message);
    exit(PANIC_EXIT_CODE);
}

_Noreturn void rt_exit(const char *file, int64_t line, int64_t column,
                       int64_t code) {
    if (code < 0 || code > 255) {
        rt_panic(file, line, column, "exit code is not from 0 to 255");
    }
    exit((int)code);
}

void rt_print_int(int64_t value) {
    printf("%lld\n", (long long)value);
}

int main(void) {
    int64_t code = tre_main();
    if (code < 0 || code > 255) {
        fflush(stdout);
        fprintf(stderr,
                "panic: main returned %lld, but exit codes go from 0 to 255\n",
                (long long)code);
        return PANIC_EXIT_CODE;
    }
    return (int)code;
}
