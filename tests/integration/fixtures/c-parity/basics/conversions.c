#include <stdio.h>

struct Counts {
    int signed_count;
    unsigned int unsigned_count;
};

static int seven(void) {
    return 7;
}

typedef int (*int_fn)(void);
typedef void (*void_fn)(void);

static void test_bitcast_conversions(void) {
    struct Counts counts = { -1, 4294967295u };
    unsigned int as_unsigned = counts.signed_count;
    int as_signed = counts.unsigned_count;

    int values[4] = { 0, 1, 2, 3 };
    void *erased = &values[3];
    int *restored = (int *)erased;

    void_fn erased_fn = (void_fn)seven;
    int_fn restored_fn = (int_fn)erased_fn;

    printf("bitcast: %u %d %d %d\n", as_unsigned, as_signed, *restored, restored_fn());
}

struct BoolPair {
    int first;
    int second;
};

static void test_c99_bool(void) {
    _Bool enabled = 1;
    struct BoolPair values = { .second = 9, .first = 3 };
    int total = 0;

    for (int i = 0; i < 2; i++) {
        total += values.first + values.second;
    }

    printf("c99_bool: %d %d %d\n", enabled, values.first, total);
}

static void test_integer_truthiness(void) {
    unsigned char value = 66;
    int if_result = 0;
    int while_result = 0;
    int for_result = 0;

    if (value) {
        if_result = 1;
    }

    while (value) {
        while_result = 1;
        value = 0;
    }

    value = 66;
    for (; value; value = 0) {
        for_result = 1;
    }

    printf("int_truthiness: %d %d %d\n", if_result, while_result, for_result);
}

static void test_pointer_truthiness(void) {
    int values[1] = { 0 };
    printf("ptr_truthiness: %d\n", values ? 1 : 0);
}

static int *ptr_identity(int *value) {
    return value;
}

static void test_null_pointer_constant(void) {
    printf("null_ptr_const: %d\n", ptr_identity(0) == 0);
}

static void inspect_null(char *value) {
    printf("null_ptr_param: %d\n", value == 0);
}

static void test_null_pointer_parameter(void) {
    inspect_null(0);
}

static int void_cast_calls = 0;

static int bump_void_cast(void) {
    return ++void_cast_calls;
}

static void test_void_cast(void) {
    const char *a = "ab", *b = "cd";
    int unused = 3;

    (void)unused;
    (void)bump_void_cast();
    for (; *a; (void)a++, b++) {
    }

    printf("void_cast: %d %c\n", void_cast_calls, b[-1]);
}

static void test_void_pointer_cast_access(void) {
    int value = 7;
    void *location = &value;
    int before = *((int *)location);
    *((int *)location) = 9;
    printf("void_ptr_cast: %d %d\n", before, value);
}

int main(void) {
    test_bitcast_conversions();
    test_c99_bool();
    test_integer_truthiness();
    test_pointer_truthiness();
    test_null_pointer_constant();
    test_null_pointer_parameter();
    test_void_cast();
    test_void_pointer_cast_access();
    return 0;
}
