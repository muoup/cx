#include <stdio.h>

static int add_one(int value) {
    return value + 1;
}

static int add_two(int value) {
    return value + 2;
}

static int (*operations[])(int) = {add_one, add_two};
static int (*operation)(int) = add_one;

static void test_function_pointer_array(void) {
    printf("fn_ptr_array: %d %d\n", (*operations[0])(3), (*operations[1])(3));
}

static void test_function_pointer_global(void) {
    printf("fn_ptr_global: %d\n", operation(4));
}

int main(void) {
    test_function_pointer_array();
    test_function_pointer_global();
    return 0;
}
