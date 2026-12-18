#include <stdio.h>

static int local_sequence(void) {
    struct Alignment {
        char c;
        union {
            long integer;
            double real;
        } value;
    };
    int i = 0;
    while ((void)++i, i < 3) {
    }
    return i;
}

static int later_sequence(void) {
    int i = 0;
    i = 1, i += 2;
    return i;
}

static void test_comma_after_local_tag(void) {
    printf("comma_tag: %d %d\n", local_sequence(), later_sequence());
}

#define checked(condition, value) ((void)(condition), (value))

static int add3(int a, int b, int c) { return a + b + c; }
static int twice(int a) { return a * 2; }

static void test_comma_expression_arguments(void) {
    int state = 1;
    int a = add3(((void)0, 4), 5, 6);
    int b = ((void)state, twice(7));
    int c = twice(((void)state, 8));
    int d = add3(checked(state, 2), checked(state, 3), (state, 1, 4));

    printf("comma_args: %d %d %d %d\n", a, b, c, d);
}

static void test_ternary_assignment(void) {
    int value = 0;

    value = value < 16 ? value + 1 : 8;
    int first = value;

    value = 16;
    value = value < 16 ? value + 1 : 8;

    int assigned_condition = 0;
    int parenthesized = (assigned_condition = 1) ? 7 : 9;

    printf("ternary_assign: %d %d %d %d\n", first, value, assigned_condition, parenthesized);
}

static void test_ternary_string_literals(int argc) {
    const char *first = argc ? "version" : "none";
    printf("ternary_str: %s %s\n", first, argc ? "none" : "version");
}

int main(int argc, char **argv) {
    (void)argv;
    test_comma_after_local_tag();
    test_comma_expression_arguments();
    test_ternary_assignment();
    test_ternary_string_literals(argc);
    return 0;
}
