#include <stdio.h>

struct AddrPair { int first; int second; };
static struct AddrPair addr_pair = { 7, 11 };
static int *addr_second = &addr_pair.second;
static void *addr_object = &addr_pair;

static int plus_one(int value) { return value + 1; }
static int (*addr_callback)(int) = &plus_one;

static void test_address_relocations(void) {
    int local;
    int *address = &local;
    *address = *addr_second;
    printf("addr_reloc: %d %d %d\n", local, ((struct AddrPair *)addr_object)->first, addr_callback(local));
}

static int reloc_values[4] = {3, 5, 7, 11};
static int *reloc_element = &reloc_values[2];
static char *reloc_suffix = "abcd" + 2;
static char *reloc_empty = 0;
static char reloc_letters[] = "xyz";

static int *select_element(int take) {
    return take ? reloc_element : 0;
}

static void test_global_relocation_values(void) {
    printf("reloc_values: %d %d %c %c %d %d %c %c\n",
           *reloc_element, (int)(reloc_element - reloc_values),
           reloc_suffix[0], reloc_suffix[1],
           reloc_empty == 0 && select_element(0) == 0,
           select_element(1) == &reloc_values[2],
           reloc_letters[0], reloc_letters[2]);
}

struct ComptimePair {
    int left;
    int right;
};

static struct ComptimePair comptime_pairs[] = {
    { 1, 2 },
    { 3, 4 },
    { 5, 6 }
};
static struct ComptimePair *comptime_selected = comptime_pairs + 1;

static void test_comptime_global_relocation(void) {
    printf("comptime_reloc: %d %d\n", comptime_selected->left, comptime_selected->right);
}

int main(void) {
    test_address_relocations();
    test_global_relocation_values();
    test_comptime_global_relocation();
    return 0;
}
