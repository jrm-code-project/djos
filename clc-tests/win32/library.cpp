// A DLL that Lisp on DJOS calls through CFFI (D153, clc/clc-programs-win32-libraries.lisp test win32-library): it runs in
// ring 3 in a Win32 process of its own, and its functions take and give integers, floating-point numbers, strings
// and buffers, start threads, raise and catch C++ and structured exceptions, keep thread-local state and one of
// them crashes.  Built by build.bat as library.dll.
#include <windows.h>
#include <stdexcept>
#include <cstring>
#include <cstdlib>

#define EXPORT extern "C" __declspec(dllexport)

static LONG attaches = 0;        // DLL_PROCESS_ATTACH and DLL_THREAD_ATTACH seen
static thread_local int calls = 0;

BOOL WINAPI DllMain(HINSTANCE, DWORD reason, LPVOID) {
    if (reason == DLL_PROCESS_ATTACH || reason == DLL_THREAD_ATTACH) InterlockedIncrement(&attaches);
    return TRUE;
}

EXPORT int add(int a, int b) { return a + b; }

EXPORT long long sum8(long long a, long long b, long long c, long long d, long long e, long long f, long long g, long long h) {
    return a + 10 * b + 100 * c + 1000 * d + 10000 * e + 100000 * f + 1000000 * g + 10000000 * h;
}

EXPORT double scale(double x, int n) { return x * n; }

// the fifth argument, a double, on the stack
EXPORT double mix(int a, double b, float c, double d, double e) { return a + b + c + d * e; }

EXPORT float half(float x) { return x / 2.0f; }

EXPORT size_t length(const char *s) { return strlen(s); }

EXPORT const char *greeting() { return "hello from a DLL"; }

EXPORT char *repeat(const char *s, int n) {
    size_t k = strlen(s);
    char *out = (char *)malloc(k * n + 1);
    for (int i = 0; i < n; i++) memcpy(out + k * i, s, k);
    out[k * n] = 0;
    return out;
}

EXPORT void release(void *p) { free(p); }

EXPORT int fill(unsigned char *buffer, int n) {
    int sum = 0;
    for (int i = 0; i < n; i++) { buffer[i] = (unsigned char)(i * 3); sum += buffer[i]; }
    return sum;
}

EXPORT int attached() { return attaches; }

EXPORT int counter() { return ++calls; }

static DWORD WINAPI square(LPVOID p) { return (DWORD)((INT_PTR)p * (INT_PTR)p); }

// a thread of the DLL's own
EXPORT int threaded(int n) {
    HANDLE h = CreateThread(nullptr, 0, square, (LPVOID)(INT_PTR)n, 0, nullptr);
    if (!h) return -1;
    WaitForSingleObject(h, INFINITE);
    DWORD code = 0;
    GetExitCodeThread(h, &code);
    CloseHandle(h);
    return (int)code;
}

EXPORT int caught(int n) {
    try {
        if (n > 0) throw std::runtime_error("thrown in a DLL");
        return 0;
    } catch (const std::exception &e) {
        return (int)strlen(e.what()) + n;
    }
}

EXPORT int seh() {
    __try {
        *(volatile int *)nullptr = 1;
        return 0;
    } __except (GetExceptionCode() == EXCEPTION_ACCESS_VIOLATION ? EXCEPTION_EXECUTE_HANDLER : EXCEPTION_CONTINUE_SEARCH) {
        return 7;
    }
}

EXPORT int crash() { return *(volatile int *)16; }

EXPORT void pause(int ms) { Sleep(ms); }

EXPORT DWORD thread_id() { return GetCurrentThreadId(); }

EXPORT long long file_size(const char *path) {
    HANDLE h = CreateFileA(path, GENERIC_READ, FILE_SHARE_READ, nullptr, OPEN_EXISTING, 0, nullptr);
    if (h == INVALID_HANDLE_VALUE) return -(long long)GetLastError();
    LARGE_INTEGER size;
    BOOL ok = GetFileSizeEx(h, &size);
    CloseHandle(h);
    return ok ? size.QuadPart : -1;
}

// callbacks into Lisp (D153): function pointers the DLL is given
typedef int (*int_fn)(int);
typedef double (*mix_fn)(double, int, double, int, double);
typedef void (*text_fn)(const char *);

EXPORT int apply_twice(int_fn f, int x) { return f(f(x)); }

// the fifth argument goes on the stack
EXPORT double combine(mix_fn f) { return f(1.5, 2, 2.5, 3, 4.0); }

EXPORT void each_word(text_fn f) { f("one"); f("two"); }

struct job { int_fn f; int x; int result; };
static DWORD WINAPI run_job(LPVOID p) { job *j = (job *)p; j->result = j->f(j->x); return 0; }

// a thread of the DLL's own calls back
EXPORT int on_thread(int_fn f, int x) {
    job j = { f, x, -1 };
    HANDLE h = CreateThread(nullptr, 0, run_job, &j, 0, nullptr);
    if (!h) return -2;
    WaitForSingleObject(h, INFINITE);
    CloseHandle(h);
    return j.result;
}
