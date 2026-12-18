#include <stdio.h>

#define TEST_VAL 42
#define STORE(xx, yy, cc) fb[(yy) * f_w + (xx)] = (cc)
#define ADD(a, b) ((a) + (b))
#define DEPRECATED(message) __attribute__((deprecated(message)))
#define SUM(a, b, \
            c, d) \
    ((a) + (b) + (c) + (d))

static void test_define_macro(void) {
    printf("define: %d\n", TEST_VAL);
}

static void draw(unsigned char *fb, int f_w, int color) {
    int x = 1;
    int y = 0;
    STORE(x, y, color);
}

static void test_function_like_macro_assignment(void) {
    unsigned char values[4] = {0};
    draw(values, 4, 7);
    printf("macro_assign: %d\n", values[1]);
}

static int twice(int value) DEPRECATED
    ("use ADD instead");

static int twice(int value) { return value * 2; }

static void test_macro_invocation_next_line(void) {
    int sum = ADD
        (2, 3);
    printf("next_line: %d %d\n", sum, twice(6));
}

static void test_macro_parameter_continuation(void) {
    printf("param_cont: %d\n", SUM(1, 2, 3, 4));
}

int main(void) {
    test_define_macro();
    test_function_like_macro_assignment();
    test_macro_invocation_next_line();
    test_macro_parameter_continuation();
    return 0;
}
