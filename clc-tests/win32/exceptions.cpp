// D151: structured and C++ exceptions.
#include <windows.h>
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <float.h>
#include <exception>
#include <memory>
#include <string>
#include <stdexcept>
#include <typeinfo>
struct Trace { const char *n; Trace(const char *n) : n(n) {} ~Trace() { printf("  ~%s\n", n); } };
static int filter(EXCEPTION_POINTERS *p, DWORD want) {
    EXCEPTION_RECORD *r = p->ExceptionRecord;
    printf("  filter %08lx", r->ExceptionCode); if (r->ExceptionCode == EXCEPTION_ACCESS_VIOLATION) printf(" %llu %llx", r->ExceptionInformation[0], r->ExceptionInformation[1]);
    puts(""); return r->ExceptionCode == want ? EXCEPTION_EXECUTE_HANDLER : EXCEPTION_CONTINUE_SEARCH;
}
static volatile int zero; static volatile int sink;
__declspec(noinline) static void inner() { __try { *(volatile int *)16 = 1; } __finally { printf("  finally, abnormal %d\n", AbnormalTermination()); } }
static void seh() {
    __try { inner(); } __except (filter(GetExceptionInformation(), EXCEPTION_ACCESS_VIOLATION)) { puts("access violation handled"); }
    __try { __try { sink = 1 / zero; } __except (filter(GetExceptionInformation(), 1)) { puts("wrong"); } }
    __except (EXCEPTION_EXECUTE_HANDLER) { printf("divide %08lx\n", GetExceptionCode()); }
    __try { ULONG_PTR a[2] = {7, 8}; RaiseException(0xE0000001, 0, 2, a); } __except (GetExceptionInformation()->ExceptionRecord->ExceptionInformation[1] == 8) { puts("raised"); }
    __try { __debugbreak(); } __except (EXCEPTION_EXECUTE_HANDLER) { printf("breakpoint %08lx\n", GetExceptionCode()); }
    __try { __ud2(); } __except (EXCEPTION_EXECUTE_HANDLER) { printf("illegal %08lx\n", GetExceptionCode()); }
}
static char *page;
static int fix(EXCEPTION_POINTERS *p) { DWORD o; VirtualProtect(page, 4096, PAGE_READWRITE, &o); return EXCEPTION_CONTINUE_EXECUTION; }
static void again() { page = (char *)VirtualAlloc(NULL, 4096, MEM_COMMIT | MEM_RESERVE, PAGE_READONLY); __try { page[5] = 9; printf("continued %d\n", page[5]); } __except (fix(GetExceptionInformation())) {} }
static LONG CALLBACK vectored(EXCEPTION_POINTERS *p) { if (p->ExceptionRecord->ExceptionCode != 0xE0000002) return 0; puts("  vectored"); return EXCEPTION_CONTINUE_EXECUTION; }
struct Error : std::runtime_error { int code; Error(int c) : std::runtime_error("error " + std::to_string(c)), code(c) {} };
__declspec(noinline) static void thrower(int n, double keep) { Trace t("thrower"); std::string s(40, 'x'); if (n == 1) throw 42; if (n == 2) throw Error(7); if (n == 3) throw std::make_unique<int>(3); printf("%f", keep); }
static double kept(int n) { double d = n * 1.5; Trace t("kept"); try { thrower(n, d); } catch (int i) { printf("int %d\n", i); d += i; } catch (const std::exception &e) { printf("%s: %s\n", typeid(e).name(), e.what()); d *= 2; } catch (...) { puts("something"); throw; } return d; }
static int compare(const void *a, const void *b) { if (*(int *)a == 3) throw std::string("from qsort"); return *(int *)a - *(int *)b; }
static jmp_buf jump; static void leaper() { Trace t("leaper"); longjmp(jump, 4); }
static LONG WINAPI last(EXCEPTION_POINTERS *p) { printf("unhandled %08lx\n", p->ExceptionRecord->ExceptionCode); return EXCEPTION_EXECUTE_HANDLER; }
int main(int argc, char **argv) {
    setvbuf(stdout, NULL, _IONBF, 0);
    if (argc > 1) switch (*argv[1]) {
        case 'c': throw Error(1);
        case 'a': *(volatile int *)32 = 1;
        case 'f': SetUnhandledExceptionFilter(last); *(volatile int *)32 = 1;
        case 't': std::set_terminate([] { try { throw; } catch (std::exception &e) { printf("terminate: %s\n", e.what()); } exit(5); }); throw Error(2);
    }
    seh(); again();
    void *v = AddVectoredExceptionHandler(1, vectored); RaiseException(0xE0000002, 0, 0, NULL); puts("went on"); RemoveVectoredExceptionHandler(v);
    printf("kept %g\n", kept(1)); printf("kept %g\n", kept(2));
    try { kept(3); } catch (std::unique_ptr<int> &p) { printf("rethrown %d\n", *p); }
    try { try { throw Error(8); } catch (Error &e) { Trace t("handler"); throw std::logic_error("nested in " + std::to_string(e.code)); } } catch (std::logic_error &e) { puts(e.what()); }
    int a[] = {5, 3, 9, 1}; try { qsort(a, 4, sizeof *a, compare); } catch (std::string &s) { puts(s.c_str()); }
    int r = setjmp(jump); if (!r) leaper(); printf("longjmp %d\n", r);
    int n = 0; for (int i = 0; i < 200; i++) try { throw i; } catch (int k) { n += k; } printf("many %d\n", n);
    try { std::string("abc").at(9); } catch (std::out_of_range &) { puts("out of range"); }
    std::exception_ptr p; try { throw Error(9); } catch (...) { p = std::current_exception(); } try { std::rethrow_exception(p); } catch (Error &e) { printf("pointer %d\n", e.code); }
    return 22;
}
