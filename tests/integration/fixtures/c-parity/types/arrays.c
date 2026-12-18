#include <stdio.h>

static char exact[2] = "cx";
static char padded[4] = "cx";
static char inferred[] = "xyz";
static int *null_ptr = { 0 };

static void test_initializer_boundaries(void) {
    int local[] = { 7, 8 };
    printf("boundaries: %d %d %d %d %d %d %d %d %d %d %d %d\n",
           exact[0], exact[1],
           padded[0], padded[1], padded[2], padded[3],
           inferred[0], inferred[2], inferred[3], (int)sizeof(inferred),
           local[0] + local[1], (int)(sizeof(local) / sizeof(int)) + (null_ptr == 0));
}

typedef struct {
    int value;
} item_t;

static item_t items[1];

static void test_array_member_access(void) {
    items->value = 7;
    printf("member_access: %d\n", items[0].value);
}

static void print_all(int arr[], int size) {
    printf("passing:");
    for (int i = 0; i < size; i++) {
        printf(" %d", arr[i]);
    }
    printf("\n");
}

static void test_array_passing(void) {
    int numbers[5];
    numbers[0] = 10;
    numbers[1] = 20;
    numbers[2] = 30;
    numbers[3] = 40;
    numbers[4] = 50;
    print_all(numbers, 5);
}

static char names[2][4] = { "one", "two" };

static void test_multidimensional_initializer(void) {
    printf("multidim: %s %s\n", names[0], names[1]);
}

struct UnpackedType {
    long a;
    int b;
};

static void test_padded_array(void) {
    struct UnpackedType arr[3];
    int ok = 1;
    for (int i = 0; i < 3; i = i + 1) {
        char *expected_pointer = (char *)(&arr) + i * 16;
        char *actual_pointer = (char *)(&arr[i]);
        if (expected_pointer != actual_pointer) {
            ok = 0;
        }
    }
    printf("padded_array: %d\n", ok);
}

typedef struct node {
    const char *name;
    struct node *link;
    int value;
} node;

static node table[] = {
    { "a", 0, 1 },
    { "b", &table[0], 2 },
    { "c", &table[1], 3 },
};

static node self = { "s", &self, 3 };

static void test_self_referencing_unsized_array(void) {
    printf("self_ref: %s %d %s %d %s\n",
           table[1].link->name, table[1].link->value, table[2].link->name,
           (int)(sizeof(table) / sizeof(table[0])), self.link->name);
}

struct Banner {
    char text[4];
};

static struct Banner banner = { "cx" };

static void test_string_array_initializer(void) {
    printf("str_array: %s %d %d\n", banner.text, banner.text[2], banner.text[3]);
}

static const char *messages[] = { "first", "second" };

static void test_string_pointer_array_initializer(void) {
    printf("str_ptr_array: %s %s\n", messages[0], messages[1]);
}

static void test_inferred_static_array(void) {
    static int values[] = { 1, 2, 3 };
    printf("inferred_static: %d %d\n", (int)(sizeof(values) / sizeof(int)), values[2]);
}

int main(void) {
    test_initializer_boundaries();
    test_array_member_access();
    test_array_passing();
    test_multidimensional_initializer();
    test_padded_array();
    test_self_referencing_unsized_array();
    test_string_array_initializer();
    test_string_pointer_array_initializer();
    test_inferred_static_array();
    return 0;
}
