#include <stdio.h>

struct holder {
    int *p;
};

static void test_qualified_pointer_comparison(void) {
    int values[2] = { 1, 2 };
    int *mutable_ptr = &values[0];
    const int *const_ptr = &values[0];
    const int *other = &values[1];
    volatile int *volatile_ptr = &values[0];
    void *untyped = &values[0];
    struct holder h = { &values[0] };

    printf("qual_cmp_1: %d %d %d %d\n", mutable_ptr == const_ptr, const_ptr == mutable_ptr,
           mutable_ptr == other, other < mutable_ptr);
    printf("qual_cmp_2: %d %d %d\n", h.p == const_ptr, const_ptr == volatile_ptr, untyped == const_ptr);

    const int *left = values[0] ? mutable_ptr : other;
    const int *right = values[0] ? other : mutable_ptr;
    const void *fallback = values[0] ? (void *)0 : const_ptr;
    printf("qual_cmp_3: %d %d %d\n", *left, *right, fallback == (void *)0);
}

static void add_scaled(int *restrict dst, const int *restrict src, int n, int scale) {
    for (int i = 0; i < n; i++) {
        dst[i] += src[i] * scale;
    }
}

static void test_restrict_pointer(void) {
    int dst[4] = { 1, 2, 3, 4 };
    int src[4] = { 10, 20, 30, 40 };
    add_scaled(dst, src, 4, 2);
    printf("restrict: %d %d %d %d\n", dst[0], dst[1], dst[2], dst[3]);
}

static const unsigned short int short_table[4] = {10, 20, 30, 40};

static void test_short_int_spellings(void) {
    const unsigned short int *entries = short_table;
    unsigned short int wrapped = 0;

    printf("short_sizes: %d %d %d %d\n", (int)sizeof(short), (int)sizeof(short int),
           (int)sizeof(unsigned short), (int)sizeof(unsigned short int));
    printf("short_entries: %d %d\n", entries[2], *(entries + 3));

    wrapped--;
    printf("short_wrap: %d\n", wrapped);
}

static void test_short_types(void) {
    short signed_value = -7;
    unsigned short unsigned_value = 9;
    printf("short_types: %d %d\n", signed_value, unsigned_value);
}

static void test_valid_const_assignment(void) {
    const int i = 5;
    printf("const_init: %d\n", i);
}

int main(void) {
    test_qualified_pointer_comparison();
    test_restrict_pointer();
    test_short_int_spellings();
    test_short_types();
    test_valid_const_assignment();
    return 0;
}
