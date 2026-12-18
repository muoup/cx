#include <stdio.h>

static int missing_return(void) {
}

static _Noreturn void stop_forever(void) {
    while (1) {
    }
}

static int value_after_stop(void) {
    stop_forever();
}

static int for_loop(int n) {
    for (int i = n; i > 0; i--) {
        putchar('0' + i);
    }
    return 0;
}

static void while_loop(int n) {
    while (n > 0) {
        putchar('0' + n);
        n = n - 1;
    }
}

static void test_loops(void) {
    printf("for: ");
    for_loop(5);
    printf("\nwhile: ");
    while_loop(5);
    printf("\n");
}

static void test_break_before_else(void) {
    int until_six = 0;
    int evens = 0;

    for (int i = 0; i < 10; i++) {
        if (i == 6)
            break;
        else {
            until_six += i;
        }
    }

    for (int i = 0; i < 10; i++) {
        if (i % 2)
            continue;
        else
            evens += i;
    }

    printf("break_else: %d %d\n", until_six, evens);
}

static void test_goto_backward(void) {
    int count = 0;
loop:
    count = count + 1;
    if (count < 3) {
        goto loop;
    }
    printf("goto_backward: %d\n", count);
}

static void test_goto_forward(void) {
    printf("goto_forward: before");
    goto done;
    printf(" skipped");
done:
    printf(" after\n");
}

static int goto_nested_helper(void) {
    goto inside;
    return 1;
    if (0) {
    inside:
        return 0;
    }
    return 1;
}

static void test_goto_nested_label(void) {
    printf("goto_nested: %d\n", goto_nested_helper());
}

static void test_single_statement_control(void) {
    printf("single_stmt:");
    if (1)
        printf(" if");
    else
        printf(" bad");

    int i = 0;
    while (i < 1)
        i++;

    for (int j = 0; j < 1; j++)
        printf(" for");

    if (1)
        if (0)
            printf(" bad");
        else
            printf(" else");

    printf(" %d\n", i);
}

static void test_switch(void) {
    int value = 2;
    int result = 0;
    switch (value) {
        case 1:
            result = 10;
            break;
        case 2:
            result = 20;
            break;
        default:
            result = 30;
            break;
    }

    int body_result = 0;
    switch (value) {
        case 1:
            body_result = 10;
            body_result = body_result + 1;
            break;
        case 2:
            body_result = 20;
            body_result = body_result + 1;
            break;
        default:
            body_result = 30;
            body_result = body_result + 1;
            break;
    }

    printf("switch: %d %d\n", result, body_result);
}

static void test_unbraced_if_branches(void) {
    int values[4] = {0};
    int *p = values;
    int b = 2;
    if (b != 0)
        p = values + b;
    else
        b = (int)(p - values);
    printf("unbraced_if_1: %d %d\n", (int)(p - values), b);

    b = 0;
    if (b != 0)
        p = values + 1;
    else
        b = (int)(p - values) - 1;
    if (b)
        p = values;
    printf("unbraced_if_2: %d %d\n", (int)(p - values), b);
}

int main(void) {
    test_loops();
    test_break_before_else();
    test_goto_backward();
    test_goto_forward();
    test_goto_nested_label();
    test_single_statement_control();
    test_switch();
    test_unbraced_if_branches();
    return 0;
}
