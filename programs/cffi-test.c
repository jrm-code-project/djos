/* Freestanding ELF fixture: no host headers or runtime. */
extern void *malloc(unsigned long);
extern void free(void *);
extern void *memcpy(void *, const void *, unsigned long);
extern unsigned long strlen(const char *);

int counter;
static int initial = 40;
static int *volatile seed = &initial;

int tick(void) { return *seed + ++counter; }
long sum(long a, long b, long c, long d, long e, long f, long g, long h) {
    return a + b + c + d + e + f + g + h;
}
double mixed(int n, double x, float y) { return n + x + y; }
double ninth(double a, double b, double c, double d, double e,
             double f, double g, double h, double i) { return a + h + i; }
int copy_string(char *out, const char *in) {
    unsigned long n = strlen(in);
    char *tmp = malloc(n + 1);
    if (!tmp) return -1;
    memcpy(tmp, in, n + 1);
    memcpy(out, tmp, n + 1);
    free(tmp);
    return n;
}
int peek(const unsigned char *p) { return *p; }
void illegal(void) { __builtin_trap(); }
