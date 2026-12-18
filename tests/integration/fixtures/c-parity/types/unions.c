#include <stdio.h>

typedef void (*handler_t)(void);

typedef union {
    handler_t handler;
    int value;
} handler_or_value_t;

static handler_or_value_t handlers[] = {{0}};

static void test_union_null_initializer(void) {
    printf("null_init: %d\n", handlers[0].handler == 0);
}

typedef void (*actionf_v)(void);
typedef void (*actionf_p2)(void *, void *);

typedef union {
    actionf_p2 acp2;
    actionf_v acv;
} actionf_t;

typedef struct {
    int sprite;
    int frame;
    int tics;
    actionf_t action;
    int nextstate;
} state_t;

static int called;

static void action(void *first, void *second) {
    called = first == 0 && second == 0;
}

static state_t states[1] = {
    {0, 0, 1, {action}, 0}
};

static void test_function_pointer_union_initializer(void) {
    states[0].action.acp2(0, 0);
    printf("fn_ptr_union: %d\n", called);
}

union Overlay {
    int as_int;
    unsigned char bytes[4];
};

static void test_union_overlap(void) {
    union Overlay overlay;
    overlay.as_int = 0x11223344;
    printf("overlap: %x %x\n", overlay.bytes[0], overlay.bytes[3]);
}

int main(void) {
    test_union_null_initializer();
    test_function_pointer_union_initializer();
    test_union_overlap();
    return 0;
}
