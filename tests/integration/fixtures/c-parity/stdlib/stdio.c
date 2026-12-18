#include <stdio.h>

static void test_ftell(void) {
    FILE *stream = fopen("/dev/null", "r");
    if (stream == 0) {
        printf("ftell: open_failed\n");
        return;
    }
    int result = ftell(stream) == 0;
    fclose(stream);
    printf("ftell: %d\n", result);
}

static void test_remove(void) {
    printf("remove: %d\n", remove("/dev/null/chl-parity-nonexistent") != 0);
}

static void test_rename(void) {
    printf("rename: %d\n", rename("/dev/null/chl-parity-old", "/dev/null/chl-parity-new") != 0);
}

int main(void) {
    test_ftell();
    test_remove();
    test_rename();
    return 0;
}
