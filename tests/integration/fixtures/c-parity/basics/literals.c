#include <stdio.h>

#define CHARACTER_ADDRESS &'a'

static void test_c99_hex_float(void) {
    double value = 0x1.8p1 + 0x1p-1;
    printf("hex_float: %.1f\n", value);
}

static void test_character_escapes(void) {
    char slash = '\\';
    char quote = '\'';
    char double_quote = '"';
    printf("char_escapes: %d %d %d\n", slash, quote, double_quote);
}

static void test_escape_sequences(void) {
    printf("escapes_int: %d %d %d %d %d %d\n", '\"', '\\', '\x41', '\101', '\a', '\0');
    printf("escapes_str: a\\n\x41\101 \"q\"\n");
}

static void test_float_literals(void) {
    float a = 1.0f;
    float b = .5f;
    float c = 1e-1f;
    double d = 1.0e+3;
    double e = 2.;

    printf(
        "float_literals: %d %d %d %d %d\n",
        a == 1.0f,
        b == 0.5f,
        c > 0.09f && c < 0.11f,
        d == 1000.0,
        e == 2.0
    );
}

static void test_literal_types(void) {
    unsigned long long wide = 0x8410afb240a3d8bbull;

    printf(
        "literal_types: %d %d %d %d %d %d %d %d %d %d %d %d %d %d %d\n",
        sizeof(2147483647) == 4,
        sizeof(2147483648) == 8,
        sizeof(4294967295) == 8,
        sizeof(0xffffffff) == 4,
        sizeof(0x100000000) == 8,
        sizeof(037777777777) == 4,
        sizeof(1u) == 4,
        sizeof(1l) == 8,
        sizeof(1ll) == 8,
        sizeof(1ul) == 8,
        sizeof(1llu) == 8,
        wide == 0x8410afb240a3d8bbULL,
        sizeof(1.0f) == 4,
        sizeof(1.0) == 8,
        16777217.0f == 16777216.0f
    );
}

static void test_c_identifier_forms(void) {
    int i16 = 7;
    long unsigned wide = 4096;
    __SIZE_TYPE__ size = sizeof(long long unsigned int);
    i16 += 16;
    printf("ident_forms: %d %d %lu\n", i16, (int)size, wide);
}

int main(void) {
    test_c99_hex_float();
    test_character_escapes();
    test_escape_sequences();
    test_float_literals();
    test_literal_types();
    test_c_identifier_forms();
    return 0;
}
