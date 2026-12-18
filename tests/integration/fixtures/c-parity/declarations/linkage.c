#include <stdio.h>

#define INTERNAL static
#include "_inherited_function_linkage.h"

extern int inherited_plain(int value);

int inherited_plain(int value) {
    return value + 1;
}

extern int inherited_extern(int value) {
    return value + 2;
}

static int inherited_recursive(int value) {
    extern int inherited_recursive(int value);
    if (value == 0) {
        return 0;
    }
    return 1 + inherited_recursive(value - 1);
}

static void test_inherited_function_linkage(void) {
    int inherited_plain(int value);
    extern int inherited_extern(int value);
    int (*plain_pointer)(int) = inherited_plain;
    int (*extern_pointer)(int) = inherited_extern;
    printf("inherited: %d %d %d\n", plain_pointer(6), extern_pointer(7), inherited_recursive(4));
}

typedef struct State State;
typedef int (*Callback)(State *state, int *value);

struct State {
    int base;
    Callback callback;
};

extern int (scale)(int value, int factor);
static int *(pick)(int *first, int *second, int which);

int (scale)(int value, int factor) { return value * factor; }

static int *(pick)(int *first, int *second, int which) { return which ? second : first; }

static int add_base(State *state, int *value) { return state->base + *value; }

static void test_parenthesized_declarators(void) {
    int low = 4;
    int high = 9;
    State state;
    state.base = 21;
    state.callback = add_base;

    printf("paren_decl: %d %d %d\n", scale(low, 3), *pick(&low, &high, 1), state.callback(&state, &high));
}

int main(void) {
    test_inherited_function_linkage();
    test_parenthesized_declarators();
    return 0;
}
