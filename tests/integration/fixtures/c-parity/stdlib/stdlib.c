#include <stdio.h>
#include <stdlib.h>

static void test_abs(void) {
    printf("abs: %d %d\n", abs(-3), abs(5));
}

static void test_div(void) {
    div_t result = div(17, 5);
    printf("div: %d %d\n", result.quot, result.rem);
}

int main(void) {
    test_abs();
    test_div();
    return 0;
}
