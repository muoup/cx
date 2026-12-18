#include <stddef.h>
#include <stdio.h>

static void test_pointer_cast_type_punning(void) {
    unsigned endian = 1;
    printf("endian: %s\n", *(unsigned char *)&endian ? "little" : "big");

    unsigned x = 0x11223344u;
    unsigned char c = *(unsigned char *)&x;
    printf("punning_1: %x %x\n", c, *(unsigned char *)&x);

    unsigned char *bytes = (unsigned char *)&x;
    printf("punning_2: %x %x %x\n", bytes[0], bytes[1], ((unsigned char *)&x)[2]);

    *(unsigned char *)&x = 0xff;
    printf("punning_3: %x\n", x);
}

static int comp_values[3];

static void test_pointer_compound_assignment(void) {
    int *current = comp_values;
    current += 2;
    printf("compound_assign: %d\n", (int)(current - comp_values));
}

static int diff_values[3];
static int initial_difference = &diff_values[2] - &diff_values[0];

struct Wide {
    int first;
    int second;
    int third;
};

static struct Wide wide_values[4];

static void test_pointer_difference(void) {
    int *first = &diff_values[0];
    int *last = &diff_values[2];

    struct Wide *wide_first = &wide_values[0];
    struct Wide *wide_last = &wide_values[3];

    char bytes[8];
    char *byte_first = &bytes[1];
    char *byte_last = &bytes[6];

    printf("diff: %d %d %d %d %d %d %d\n",
           initial_difference,
           (int)(last - first), (int)(first - last),
           (int)(wide_last - wide_first), (int)(wide_first - wide_last),
           (int)(byte_last - byte_first), (int)(byte_first - byte_last));
}

static void test_pointer_integer_addition(void) {
    int values[2] = {10, 20};
    int *middle = 1 + values;
    printf("int_add: %d %d\n", middle == &values[1], *middle);
}

static int *null_global_value = NULL;

static void test_null_global(void) {
    printf("null_global: %d\n", null_global_value == NULL);
}

int main(void) {
    test_pointer_cast_type_punning();
    test_pointer_compound_assignment();
    test_pointer_difference();
    test_pointer_integer_addition();
    test_null_global();
    return 0;
}
