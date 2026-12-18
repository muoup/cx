#include <stdio.h>

#define PREFIX "prefix: "

static void divider(void) {
    printf("divider\n");
}

static void test_adjacent_string_literals(void) {
    if (1 >= 0 && 0 < 1) {
        printf("first\n"
               "second\n"
               "http://example.com\n");
        divider();
    }
}

static void test_string_concatenation(void) {
    printf("concat: %s\n", PREFIX "value");
}

static void test_location_macros(void) {
    int line = __LINE__;
    printf("line: %d %d\n", line, __LINE__ - line);
}

int main(void) {
    test_adjacent_string_literals();
    test_string_concatenation();
    test_location_macros();
    return 0;
}
