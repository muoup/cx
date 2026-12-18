#include <stdio.h>

static int add(int x, int y) {
    return x + y;
}

static void test_complex_expressions(void) {
    int a = 10;
    int b = 5;
    int c = 2;

    int result1 = a + b * c;
    int result2 = (a + b) * c;
    int result3 = add(a, b) / c;
    int result4 = (a > b) && (c < b);

    printf("complex: %d %d %d %d\n", result1, result2, result3, !!result4);
}

static void test_bitwise_and_relational(void) {
    int x = 0x5a;
    int y = 0x3c;
    printf("bitwise: %d %d %d %d %d\n",
           x & y, x | y, x ^ y, ~0, (x < y) + (x != y) + (x >= y));
}

int main(void) {
    test_complex_expressions();
    test_bitwise_and_relational();
    return 0;
}
