#include <stdio.h>

struct tagged {
    int kind;
    union {
        int as_int;
        double as_double;
        struct {
            short lo;
            short hi;
        };
    };
};

static void test_anonymous_members(void) {
    struct tagged value;
    struct tagged *pointer = &value;

    value.kind = 1;
    value.as_int = 0x00020001;

    printf("anon_members: %d %d %d\n", pointer->lo, value.hi, (int)sizeof(value));
}

static const struct {
    unsigned char left;
    unsigned char right;
} anon_priority[] = {
    {10, 10},
    {14, 13},
};

static struct {
    int first;
    int second;
} anon_pair = {1, 2};

static void test_anonymous_struct_initializers(void) {
    struct {
        unsigned char left;
        unsigned char right;
    } local = {10, 12};
    static struct {
        int value;
    } counter = {7};

    printf("anon_init: %d %d %d %d %d\n", anon_priority[1].left, anon_priority[1].right,
           anon_pair.second, local.right, counter.value);
}

struct CompoundPoint {
    int x;
    int y;
};

static void test_c99_compound_literal(void) {
    struct CompoundPoint point = (struct CompoundPoint){ .y = 8, .x = 4 };
    printf("compound_lit: %d\n", point.x + point.y);
}

struct Large {
    int a;
    int b;
    int c;
    int d;
    int e;
    int f;
};

struct PaddedParam {
    int a;
    int b;
    int c;
    int d;
    int e;
};

static void inspect_large(struct Large large, struct PaddedParam padded) {
    printf("large: %d %d %d %d %d %d\n", large.a, large.b, large.c, large.d, large.e, large.f);
    printf("padded: %d %d %d %d %d\n", padded.a, padded.b, padded.c, padded.d, padded.e);
}

static void test_large_struct_parameter(void) {
    struct Large large = {1, 2, 3, 4, 5, 6};
    struct PaddedParam padded = {7, 8, 9, 10, 11};
    inspect_large(large, padded);
}

typedef struct Thread Thread;

struct Thread {
    int status;
    struct Global *global;
};

typedef struct Extended {
    char extra[8];
    Thread thread;
} Extended;

typedef struct Global {
    int seed;
    Extended main_thread;
} Global;

typedef struct CycleNode CycleNode;

struct CycleNode {
    int value;
    CycleNode *next;
};

static int thread_status(Thread *thread) {
    return thread->status + thread->global->seed;
}

static void test_mutually_referential_structs(void) {
    Global global;
    global.seed = 9;
    global.main_thread.thread.status = 2;
    global.main_thread.thread.global = &global;

    Thread standalone;
    standalone.status = 3;
    standalone.global = &global;

    struct CycleNode node;
    node.value = 5;
    node.next = &node;

    printf("mutual_structs: %d %d %d\n", thread_status(&global.main_thread.thread),
           thread_status(&standalone), node.next->next->value);
}

struct RecNode {
    int value;
    struct RecNode *next;
};

static int pair_sum(struct RecNode *head) {
    return head->value + head->next->value;
}

static void test_recursive_struct(void) {
    struct RecNode first;
    struct RecNode second;

    first.value = 1;
    first.next = &second;

    second.value = 2;
    second.next = &first;

    printf("recursive_struct: %d %d %d %d\n", pair_sum(&first), first.value,
           first.next->value, first.next->next->value);
}

struct Point {
    int x;
    int y;
};

static void print_point(struct Point *p) {
    printf("point: %d %d\n", p->x, p->y);
}

static void test_struct_and_pointers(void) {
    struct Point p1;
    p1.x = 10;
    p1.y = 20;
    print_point(&p1);

    struct Point *p2 = &p1;
    p2->x = 30;
    print_point(&p1);
    print_point(p2);
}

struct Inner {
    int a;
    int b;
};

struct TestParam {
    struct Inner inner;
    int c;
    int d;
};

static struct TestParam struct_return(void) {
    return (struct TestParam) {
        .inner = {
            .a = 1,
            .b = 2
        },
        .c = 3,
        .d = 4
    };
}

static void pass_by_reference(struct TestParam *t) {
    printf("by_ref: %d %d %d %d\n", t->inner.a, t->inner.b, t->c, t->d);
}

static void pass_by_value(struct TestParam t, int c) {
    printf("by_val: %d %d %d %d %d\n", t.inner.a, t.inner.b, t.c, t.d, c);
}

static void test_struct_parameter(void) {
    struct TestParam t = struct_return();
    pass_by_reference(&t);
    pass_by_value(t, 1);
}

struct ForwardNode *forward_head;

struct ForwardNode {
    int value;
    struct ForwardNode *next;
};

static void test_forward_tag_definition(void) {
    struct ForwardNode value = { 1, 0 };
    forward_head = &value;
    printf("forward_tag: %d\n", forward_head->value);
}

struct opaque;
struct opaque;
struct opaque *incomplete_ptr;

static void test_incomplete_tag(void) {
    printf("incomplete_tag: %d\n", incomplete_ptr == 0);
}

struct stat {
    int value;
};

static int stat(struct stat *value) {
    return value->value;
}

static void test_tag_and_ordinary_namespace(void) {
    struct stat value = { 1 };
    printf("tag_ns: %d\n", stat(&value));
}

int main(void) {
    test_anonymous_members();
    test_anonymous_struct_initializers();
    test_c99_compound_literal();
    test_large_struct_parameter();
    test_mutually_referential_structs();
    test_recursive_struct();
    test_struct_and_pointers();
    test_struct_parameter();
    test_forward_tag_definition();
    test_incomplete_tag();
    test_tag_and_ordinary_namespace();
    return 0;
}
