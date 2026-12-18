#include <stdio.h>

enum Test {
    a,
    b = 2,
    c
};

static void test_enum_type(void) {
    printf("enum_type: %d %d %d\n", a, b, c);
}

enum {
    A,
    B,
    C = 10,
    D,
    E,
    F = C + 2,
    G
};

#define T10(p) p##0, p##1, p##2, p##3, p##4, p##5, p##6, p##7, p##8, p##9
#define T100(p) T10(p##0), T10(p##1), T10(p##2), T10(p##3), T10(p##4), \
                T10(p##5), T10(p##6), T10(p##7), T10(p##8), T10(p##9)
#define T1000(p) T100(p##0), T100(p##1), T100(p##2), T100(p##3), T100(p##4), \
                 T100(p##5), T100(p##6), T100(p##7), T100(p##8), T100(p##9)

enum { T1000(S_), S_LAST };

static void test_enum_implicit_values(void) {
    printf("implicit_1: %d %d %d %d %d %d %d\n", A, B, C, D, E, F, G);
    printf("implicit_2: %d %d\n", S_999, S_LAST);
}

#define _ISbit(bit) ((bit) < 8 ? ((1 << (bit)) << 8) : ((1 << (bit)) >> 8))

enum {
    _ISupper = _ISbit(0),
    _ISlower = _ISbit(1),
    _ISnext
};

static int expr_arr[_ISupper == 256 ? 1 : -1];

static void test_enum_expr_values(void) {
    expr_arr[0] = 42;
    printf("expr_values: %d %d %d %d\n", _ISupper, _ISlower, _ISnext, expr_arr[0]);
}

enum {
    First = 2 + 3,
    Second
};

static int deferred_values[First + Second];

static void test_deferred_integer_expressions(void) {
    int selected = 0;
    switch (First) {
        case 1 + 4:
            selected = 1;
            break;
        default:
            selected = 2;
            break;
    }
    deferred_values[0] = 9;
    printf("deferred_expr: %d %d %d %d\n", selected, Second, (int)(sizeof(deferred_values) / sizeof(int)), deferred_values[0]);
}

int main(void) {
    test_enum_type();
    test_enum_implicit_values();
    test_enum_expr_values();
    test_deferred_integer_expressions();
    return 0;
}
