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
/* A serialized call cannot reach the barrier. Check both stacks while they are live. */
static unsigned long stacks[2];
static int arrived;
int rendezvous(int id, const char *text) {
    volatile int local = id;
    stacks[id] = (unsigned long)&local;
    __atomic_add_fetch(&arrived, 1, __ATOMIC_SEQ_CST);
    while (__atomic_load_n(&arrived, __ATOMIC_SEQ_CST) < 2)
        __asm__ volatile("pause");
    if (stacks[0] == stacks[1] || local != id || text[0] != 'A' + id) return -1;
    return id + 10;
}
void illegal(void) { __builtin_trap(); }
/* Callbacks into Lisp (D153): SysV arguments, the seventh integer on the stack. */
int apply_twice(int (*f)(int), int x) { return f(f(x)); }
double combine(double (*f)(double, int, double, int, double)) { return f(1.5, 2, 2.5, 3, 4.0); }
long seventh(long (*f)(long, long, long, long, long, long, long)) { return f(1, 2, 3, 4, 5, 6, 7); }
void each_word(void (*f)(const char *)) { f("one"); f("two"); }
