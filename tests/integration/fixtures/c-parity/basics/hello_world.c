int puts(char *s);

static void test_hello_world(void) {
    puts("Hello, World!");
}

int main(void) {
    test_hello_world();
    return 0;
}
