#include <stdio.h>

static int get_condition_1(void) {
    printf("eval_1 ");
    return 1;
}

static void test_short_circuit_eval(void) {
    int condition1 = 1;
    int condition2 = 0;

    printf("sc_1: %d\n", condition1 && get_condition_1());
    printf("sc_2: %d\n", condition2 && get_condition_1());
    printf("sc_3: %d\n", condition1 || get_condition_1());
    printf("sc_4: %d\n", condition2 || get_condition_1());
}

static void test_nested_short_circuit_eval(void) {
    int true_value = 1;
    int false_value = 0;

    printf("nested: %d %d %d %d %d\n",
           true_value && true_value && false_value,
           false_value || false_value || true_value,
           true_value && (false_value || true_value),
           false_value || (true_value && true_value),
           false_value || (true_value && true_value && (false_value || true_value)));
}

int main(void) {
    test_short_circuit_eval();
    test_nested_short_circuit_eval();
    return 0;
}
