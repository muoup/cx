#include <stdint.h>
#include <stdio.h>

struct Flags {
    uint32_t low : 3;
    uint32_t high : 5;
    int value;
};

union Bits {
    uint32_t low : 3;
    uint32_t all;
};

static void test_basic_bitfields(void) {
    struct Flags flags;
    flags.low = 13;
    flags.high = 17;
    flags.value = 99;

    printf("basic_struct: %d %d %d\n", flags.low, flags.high, flags.value);

    union Bits bits;
    bits.all = 0;
    bits.low = 15;

    printf("basic_union: %d %d\n", bits.low, bits.all);
}

struct Mixed {
    unsigned int a : 3;
    int b : 4;
    unsigned int c : 5;
};

static struct Mixed global_mixed = { 6, -8, 31 };

static void test_mixed_signedness(void) {
    printf("mixed_size: %d\n", (int)sizeof(struct Mixed));

    struct Mixed local;
    local.a = 13;
    local.b = -3;
    local.c = 17;
    printf("mixed_local: %d %d %d\n", local.a, local.b, local.c);
    printf("mixed_global: %d %d %d\n", global_mixed.a, global_mixed.b, global_mixed.c);
}

struct A { _Bool x : 1; unsigned int y : 3; };
struct B { unsigned char x : 3; unsigned int y : 4; };
struct C { int x : 1; char c; };
struct X { char a; unsigned int y : 30; };
struct L { unsigned int a : 20; unsigned long long b : 40; };
struct Z { char c; int : 0; char d; };
struct S { signed char s : 3; int t : 7; short u : 9; };

static struct B gb = { 5, 9 };
static struct L gl = { 1000000, 1099511627775ULL };
static struct S gs = { -3, -50, 200 };

static void test_mixed_types(void) {
    struct A a = { .x = 1, .y = 5 };
    struct B b = { .x = 6, .y = 9 };
    struct C c = { .x = -1, .c = 'q' };
    struct X x = { .a = 7, .y = 123456789 };
    struct L l = { .a = 777777, .b = 555555555555ULL };
    struct S s = { .s = -4, .t = 60, .u = -200 };

    s.t = s.t + 1;

    printf("mixed_types_1: %d %d %d | %d %d %d | %d %d %c | %d %d %u\n",
           (int)sizeof(struct A), (int)a.x, (int)a.y,
           (int)sizeof(struct B), (int)b.x, (int)b.y,
           (int)sizeof(struct C), (int)c.x, c.c,
           (int)sizeof(struct X), (int)x.a, (unsigned)x.y);
    printf("mixed_types_2: %d %u %llu | %d | %d %d %d %d\n",
           (int)sizeof(struct L), (unsigned)l.a, (unsigned long long)l.b,
           (int)sizeof(struct Z), (int)sizeof(struct S), (int)s.s, (int)s.t, (int)s.u);
    printf("mixed_types_3: %d %d | %u %llu | %d %d %d\n",
           (int)gb.x, (int)gb.y, (unsigned)gl.a, (unsigned long long)gl.b,
           (int)gs.s, (int)gs.t, (int)gs.u);
}

struct Packed {
    uint32_t a : 3;
    uint32_t b : 2;
    uint32_t c : 4;
    uint32_t d : 1;
};

struct Split {
    uint32_t a : 3;
    uint32_t : 0;
    uint32_t b : 4;
};

struct Signed {
    int32_t x : 4;
    int32_t y : 4;
};

static struct Packed global_packed = { 7, 2, 5, 0 };

static int identity(int value) {
    return value;
}

static void test_packing(void) {
    printf("packing_size: %d %d\n", (int)sizeof(struct Split), (int)sizeof(struct Packed));

    struct Packed packed = { 5, 3, 9, 1 };
    printf("packing_init: %d %d %d %d\n", packed.a, packed.b, packed.c, packed.d);

    packed.a = 6;
    printf("packing_neighbours: %d %d %d %d\n", packed.a, packed.b, packed.c, packed.d);

    struct Signed s;
    s.x = -3;
    s.y = 7;
    int first = s.x;
    int second = s.y;
    s.x = 8;
    s.y = -1;
    printf("packing_signed: %d %d %d %d\n", first, second, s.x, s.y);

    struct Packed counter = { 7, 0, 3, 0 };
    counter.a += 1;
    counter.b++;
    counter.c += counter.b;
    printf("packing_compound: %d %d %d\n", counter.a, counter.b, counter.c);

    struct Split split;
    split.a = 0;
    split.b = 3;
    split.a = split.b;
    printf("packing_chained: %d %d\n", split.a, split.b);

    struct Packed copy = packed;
    printf("packing_copy: %d %d %d\n", copy.a, copy.b, copy.c);

    struct Packed *pointer = &packed;
    pointer->a = 2;
    printf("packing_pointer: %d %d %d\n", pointer->a, pointer->b, pointer->c);

    printf("packing_global: %d %d %d\n", global_packed.a, global_packed.b, global_packed.c);
    printf("packing_arg: %d\n", identity(packed.c) + packed.a);
}

int main(void) {
    test_basic_bitfields();
    test_mixed_signedness();
    test_mixed_types();
    test_packing();
    return 0;
}
