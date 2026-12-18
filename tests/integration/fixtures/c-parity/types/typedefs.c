#include <stdio.h>

typedef struct CallbackValue (*CallbackFactory)(void);
struct CallbackValue { CallbackFactory callbacks[1]; int value; };

typedef struct list_s *list_ptr;
struct list_s {
    int value;
    list_ptr next;
};

typedef struct a_s a_t;
typedef struct b_s b_t;
struct a_s { b_t *other; int x; };
struct b_s { a_t *other; int y; };

typedef struct thinker_s {
    struct thinker_s *prev;
    void (*function)(struct thinker_s *);
} thinker_t;

static int ticked;
static void tick(thinker_t *t) { ticked = t->prev == NULL; }

static void test_recursive_typedef(void) {
    CallbackFactory factory = NULL;
    list_ptr head = NULL;
    struct list_s n2 = { 2, head };
    struct list_s n1 = { 1, &n2 };
    a_t a;
    b_t b;
    a.other = &b;
    b.other = &a;
    a.x = 3;
    b.y = 4;
    thinker_t t = { NULL, tick };
    t.function(&t);
    printf("recursive: %d %d %d %d %d %d\n", factory == NULL, n1.value, n1.next->value,
           a.other->y, b.other->x, ticked);
}

typedef char T;

static int multiply(int T, int n) {
    T * n;
    return T * n;
}

static int increment(int n) {
    return n + 1;
}

static int apply_shadow(int (*T)(int)) {
    return (T)(2);
}

static void test_typedef_shadowing(void) {
    int sum = 0;
    {
        int T = sizeof(T);
        sum += T;
    }
    for (int T = 0; T < 3; ++T) {
        sum += T;
    }
    T character = 0;
    printf("shadowing: %d %d %d %d\n", multiply(3, 2), apply_shadow(increment),
           sum == (int)sizeof(int) + 3, (int)sizeof(character));
}

typedef void (*fn_ptr_t)(int);

static int fp_seen = 0;

static void fp_target(int value) {
    fp_seen = value;
}

static void use_fn_ptr(fn_ptr_t value) {
    value = (fn_ptr_t)fp_target;
    value(12);
}

static void test_function_pointer_typedef(void) {
    use_fn_ptr(0);
    printf("fn_ptr_typedef: %d\n", fp_seen);
}

typedef int callback_t(int x);
typedef int triple_t[3];
typedef const char label_t[4];

struct fn_node;
typedef void visit_t(struct fn_node, struct fn_node *[]);
struct fn_node {
    struct fn_node *next;
    void (*visit)(struct fn_node *, int[]);
    void (*copy)(struct fn_node, visit_t *);
};

static int accepts_callback(callback_t callback) {
    return callback(5);
}

static int plus_two(int x) {
    return x + 2;
}

static void fill(int *values) {
    values[0] = 4;
}

static void fill_row(triple_t *row) {
    (*row)[1] = 8;
}

static int label_first = 0;
static void read_label(const char *text) {
    label_first = text[0];
}

static void visit_node(struct fn_node *node, int *values) {
    values[0] = node == 0 ? 1 : 2;
}

static void test_function_typedef_parameter(void) {
    void (*from_array)(int[]) = fill;
    void (*from_typedef)(triple_t) = fill;
    void (*to_row)(triple_t *) = fill_row;
    void (*to_label)(label_t) = read_label;
    int (*to_callback)(int (*)(int)) = accepts_callback;
    int (*to_function)(callback_t) = accepts_callback;
    struct fn_node node;
    node.visit = visit_node;

    triple_t row = {0, 0, 0};
    from_array(row);
    int a = row[0];
    from_typedef(row);
    to_row(&row);
    to_label("abc");
    node.visit(&node, row);
    printf("fn_typedef_param: %d %d %d %d %d %d\n",
           a, row[0], row[1], label_first, to_callback(plus_two), to_function(plus_two));
}

typedef struct opaque_td opaque_td;
static opaque_td *opaque_td_ptr;

static void test_incomplete_typedef(void) {
    printf("incomplete_typedef: %d\n", opaque_td_ptr == 0);
}

typedef int rep_int;
typedef int rep_int;

static void test_repeated_typedef(void) {
    rep_int result = 9;
    printf("repeated_typedef: %d\n", result);
}

typedef struct Item { int member; } Item;
static struct Item *item_pointer;
static Item item_value = { 17 };

static int read_item(Item item) {
    return item.member;
}

static void test_typedef_survives_tag_use(void) {
    item_pointer = &item_value;
    printf("survives_tag: %d %d\n", item_pointer->member, read_item(item_value));
}

struct td_point {
    int value;
};

typedef struct td_point td_point;

static void test_typedef_tag_alias(void) {
    td_point value = { 3 };
    printf("tag_alias: %d\n", value.value);
}

int main(void) {
    test_recursive_typedef();
    test_typedef_shadowing();
    test_function_pointer_typedef();
    test_function_typedef_parameter();
    test_incomplete_typedef();
    test_repeated_typedef();
    test_typedef_survives_tag_use();
    test_typedef_tag_alias();
    return 0;
}
