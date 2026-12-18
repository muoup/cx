#include <stdio.h>

struct __attribute__((packed)) Node {
    unsigned char tag;
    short bbox[2][4];
    unsigned short children[2];
};

static int update(struct Node *node, int i, int j) {
    node->children[i] = 0xfffe;
    node->bbox[i][j] = (signed short)node->children[i];
    node->bbox[i][j] += 5;
    return j[node->bbox[i]];
}

int main(void) {
    struct Node node;
    int result = update(&node, 1, 3);
    unsigned short *first = node.children;
    printf("%d %d %d\n", result, node.bbox[1][3], first == &node.children[0]);
    return 0;
}
