#include <stdio.h>

static int inc_values[2];

static void test_basic_arithmetic(void) {
    int x = 0;
    int n = 10;
    n = n + x;
    printf("basic_arith: %d\n", n);
}

static void test_signed_division(void) {
    int quotient = -7 / 3;
    int remainder = -7 % 3;
    printf("signed_div: %d %d\n", quotient, remainder);
}

static void test_shift_assignment(void) {
    int left = 3;
    unsigned int right = 16;
    left <<= 2;
    right >>= 2;
    printf("shift_assign: %d %u\n", left, right);
}

static void test_prefix_increment_value(void) {
    int value = 2;
    int a = --value;
    int b = value--;
    int c = value;
    int d = ++value;
    printf("inc_dec: %d %d %d %d\n", a, b, c, d);
}

static void test_lvalue_increment(void) {
    inc_values[0] = 1;
    inc_values[0]++;
    int *current = inc_values;
    current++;
    printf("lvalue_inc: %d %d\n", inc_values[0], (int)(current - inc_values));
}

static void test_compound_expr(void) {
    int x = 10;
    x += 5;
    printf("compound: %d\n", x);
}

static void test_chained_assignment(void) {
    int first;
    int second;
    int third;
    first = second = third = 17;
    printf("chained: %d %d %d\n", first, second, third);
}

int main(void) {
    test_basic_arithmetic();
    test_signed_division();
    test_shift_assignment();
    test_prefix_increment_value();
    test_lvalue_increment();
    test_compound_expr();
    test_chained_assignment();
    return 0;
}
