#include <stdio.h>

#define ADD(first, ...) ((first) + (__VA_ARGS__))
#define VALUE(...) __VA_ARGS__
#define PRINT(...) printf(__VA_ARGS__)

static void test_variadic_macros(void) {
    int result = ADD(1, 2, 3) + VALUE(4);
    PRINT("variadic_macro: %d\n", result);
}

int main(void) {
    test_variadic_macros();
    return 0;
}
