#include <stdio.h>

static void add_scaled(int *restrict dst, const int *restrict src, int n, int scale) {
    for (int i = 0; i < n; i++) {
        dst[i] += src[i] * scale;
    }
}

int main(void) {
    int dst[4] = { 1, 2, 3, 4 };
    int src[4] = { 10, 20, 30, 40 };
    add_scaled(dst, src, 4, 2);
    printf("%d %d %d %d\n", dst[0], dst[1], dst[2], dst[3]);
    return 0;
}
