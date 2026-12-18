#include <ctype.h>
#include <stdio.h>

static void test_ctype_classification(void) {
    const char *characters = "a7%";

    for (; *characters != '\0'; characters++) {
        unsigned char character = (unsigned char)*characters;
        printf("ctype: %c alpha=%d digit=%d punct=%d\n",
               character,
               isalpha(character) != 0,
               isdigit(character) != 0,
               ispunct(character) != 0);
    }
}

int main(void) {
    test_ctype_classification();
    return 0;
}
