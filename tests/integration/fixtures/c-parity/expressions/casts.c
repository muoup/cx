#include <stdio.h>

static void test_float_varargs(void) {
    float x = 1.5f;
    int y = 2;
    printf("float_varargs: %.1f %d\n", x, y < 3);
}

static void test_scalar_casts(void) {
    double d = 3.75;
    int truncated = (int)d;
    unsigned char wrapped = (unsigned char)300;
    signed char sign_ext = (signed char)250;
    printf("scalar_casts: %d %u %d\n", truncated, wrapped, sign_ext);
}

int main(void) {
    test_float_varargs();
    test_scalar_casts();
    return 0;
}
