#include <stdio.h>

static int basic_x;

static void set_basic_x(void) {
    basic_x = 10;
}

static void test_basic_global(void) {
    set_basic_x();
    printf("basic_global: %d\n", basic_x);
}

struct Point {
    int x;
    int y;
};

static struct Point points[] = {
    { 1, 2 },
    { 3, 4 },
    { .y = 6, .x = 5 }
};

static struct Point nested = { .x = 7 };

static void test_global_aggregate(void) {
    printf("global_agg: %d %d %d %d\n", points[0].x, points[1].y, points[2].y, nested.y);
}

static int alias_values[] = { 1, 2, 3 };
static int *alias_ptr = alias_values;

static void test_global_pointer_alias(void) {
    printf("ptr_alias: %d\n", alias_ptr[1]);
}

static int offset_values[3];
static int *offset_middle = &offset_values[1];

static void test_global_pointer_offset(void) {
    offset_values[1] = 7;
    printf("ptr_offset: %d\n", *offset_middle);
}

static char *empty_message = "";

static void test_global_string_pointer(void) {
    printf("str_ptr: %d\n", empty_message != 0);
}

static int *mixed_pointer, mixed_scalar;
static int *mixed_initialized = &mixed_scalar, mixed_value = 7, mixed_values[2] = {11, 13}, *mixed_other = &mixed_value;

struct mixed_pair {
    int *pointer, scalar;
};

static void test_mixed_declarator_lists(void) {
    int *local = &mixed_scalar, selected = 1 ? 2, 3 : 4, *chosen = &selected;
    struct mixed_pair p = {local, 5};
    mixed_scalar = p.scalar;
    mixed_pointer = p.pointer;
    printf("mixed_decl: %d\n", *mixed_pointer + *mixed_initialized + *mixed_other + mixed_values[1] + *chosen);
}

struct item {
    int data;
};

static void drop_item(struct item value) {
    printf("drop: %d\n", value.data);
}

static void shadow_parameter(int value) {
    if (value > 0) {
        int value = 30;
        printf("inner_param: %d\n", value);
    }
    printf("outer_param: %d\n", value);
}

static void test_local_binding_ids(void) {
    int value = 10;
    if (value > 0) {
        int value = 20;
        printf("inner_local: %d\n", value);
    }
    printf("outer_local: %d\n", value);
    shadow_parameter(value);

    struct item outer = (struct item) { .data = 40 };
    if (value > 0) {
        struct item outer = (struct item) { .data = 50 };
        drop_item(outer);
    }
    drop_item(outer);
}

int main(void) {
    test_basic_global();
    test_global_aggregate();
    test_global_pointer_alias();
    test_global_pointer_offset();
    test_global_string_pointer();
    test_mixed_declarator_lists();
    test_local_binding_ids();
    return 0;
}
