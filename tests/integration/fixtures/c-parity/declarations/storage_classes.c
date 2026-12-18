#include <stdio.h>

static int counter(void) {
    static int i = 0;
    return i++;
}

static void test_static_variable(void) {
    printf("static_var:");
    for (int i = 0; i < 10; i++) {
        printf(" %d", counter());
    }
    printf("\n");
}

static int accum(int delta) {
    static struct {
        int total;
        int calls;
    } state = { 10, 0 };
    state.total += delta;
    state.calls++;
    return state.total * 10 + state.calls;
}

static void test_static_struct(void) {
    int a = accum(2);
    int b = accum(3);
    printf("static_struct: %d %d\n", a, b);
}

int main(void) {
    test_static_variable();
    test_static_struct();
    return 0;
}
