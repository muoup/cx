#include <stdio.h>

int shared_value = 0;

static void test_block_scope_extern(void) {
    extern int shared_value;
    shared_value = 7;
    printf("block_extern: %d\n", shared_value);
}

typedef struct {
    int value;
} ext_item;

ext_item block_items[] = {{1}, {2}};

static int declarations_only(void) {
    extern int unrelated[];
    extern int unrelated[3];
    return 0;
}

static void test_extern_block_array_declarations(void) {
    extern ext_item block_items[];
    extern ext_item block_items[2];
    printf("block_array_ext: %d\n", block_items[1].value + declarations_only());
}

extern char *environ[];
static volatile char first_env_char;

static void touch_first(char **values) {
    if (values[0] != 0) {
        first_env_char = values[0][0];
    }
}

static void test_incomplete_array_decay(void) {
    touch_first(environ);
    printf("incomplete_decay: ok\n");
}

void declaration_only(void) {
}

static void test_local_extern(void) {
    extern void declaration_only(void);
    declaration_only();
    printf("local_extern: ok\n");
}

int tentative_value;
int tentative_value = 3;

static void test_tentative_global_definition(void) {
    printf("tentative: %d\n", tentative_value);
}

static void test_unresolved_block_extern(void) {
    extern int configuration_only;
    printf("unresolved_block_extern: ok\n");
}

extern ext_item ext_incomplete_items[];
ext_item ext_incomplete_items[] = { { 11 } };

extern ext_item ext_sized_items[1];
ext_item ext_sized_items[1] = { { 22 } };

extern int ext_then_def_value;
int ext_then_def_value = 33;

int rep_tentative_value;
int rep_tentative_value;

static void test_compile_only_externs(void) {
    rep_tentative_value = 44;
    printf("compile_externs: %d %d %d %d\n",
           ext_incomplete_items[0].value,
           ext_sized_items[0].value,
           ext_then_def_value,
           rep_tentative_value);
}

int main(void) {
    test_block_scope_extern();
    test_extern_block_array_declarations();
    test_incomplete_array_decay();
    test_local_extern();
    test_tentative_global_definition();
    test_unresolved_block_extern();
    test_compile_only_externs();
    return 0;
}
