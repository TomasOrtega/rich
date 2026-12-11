#include <stdio.h>
#include "local.h"
#define MAX(a, b) ((a) > (b) ? (a) : (b))
/* A tiny C program */
typedef struct point { int x, y; } point_t;
static const char *names[] = { "zero", "one", NULL };
int32_t counter = 0;
size_t length(const char *s) {
    size_t n = 0;
    while (*s++) n++;
    return n;
}
int main(int argc, char **argv) {
    unsigned long big = 0xFFUL;
    float f = 1.5e-3f;
    char c = '\n';
    point_t p = { .x = 1, .y = -2 };
    for (int i = 0; i < argc; ++i) {
        printf("arg %d: %s (%zu)\n", i, argv[i], length(argv[i]));
    }
    // done
    if (p.x >= MAX(1, 2)) goto end;
end:
    return big > 0 ? 0 : 1;
}
