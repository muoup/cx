#include <stddef.h>
#include <stdio.h>

struct Padded {
    char tag;
    union {
        double number;
        void *pointer;
    } payload;
    int trailing;
};

struct Anonymous {
    char prefix;
    struct {
        short marker;
        union {
            int items[4];
            long full;
        };
    };
    unsigned char trailing;
};

struct Named {
    char prefix;
    struct {
        int values[3];
    } inner;
};

static void test_offsetof(void) {
    const size_t payload = offsetof(struct Padded, payload);

    printf("offsetof: %d %d %d %d %d %d %d %d\n",
           (int)offsetof(struct Padded, tag),
           (int)payload,
           (int)__builtin_offsetof(struct Padded, trailing),
           (int)offsetof(struct Anonymous, marker),
           (int)offsetof(struct Anonymous, full),
           (int)offsetof(struct Anonymous, items[1 + 1]),
           (int)offsetof(struct Anonymous, trailing),
           (int)offsetof(struct Named, inner.values[2]));
}

struct item {
    int value;
};

static struct item fixed_items[3];
static int fixed_count = sizeof(fixed_items) / sizeof(*fixed_items);

static struct item inferred_items[] = {
    { 0 },
    { 0 },
    { 0 },
};
static int inferred_count = sizeof(inferred_items) / sizeof(*inferred_items);

static void test_sizeof_arrays(void) {
    printf("sizeof_array: %d %d\n", fixed_count, inferred_count);
}

#define KEYWORD "self"
#define LITERAL_LENGTH(literal) (sizeof(literal) / sizeof(char) - 1)

static void test_sizeof_string_literal(void) {
    printf("sizeof_str: %d %d %d %d %d %d\n",
           (int)sizeof("self"),
           (int)sizeof(KEYWORD),
           (int)sizeof(""),
           (int)sizeof("a\n"),
           (int)sizeof(KEYWORD "\0" "method"),
           (int)LITERAL_LENGTH(KEYWORD));
}

int main(void) {
    test_offsetof();
    test_sizeof_arrays();
    test_sizeof_string_literal();
    return 0;
}
