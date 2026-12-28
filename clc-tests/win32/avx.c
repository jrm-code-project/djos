/* D226: AVX: what the system says of it, and the YMM registers across a fault whose handler uses them. */
#include <windows.h>
#include <immintrin.h>
#include <intrin.h>
#include <stdio.h>
static char *page;
static LONG CALLBACK fix(EXCEPTION_POINTERS *p) {
    DWORD o;
    if (p->ExceptionRecord->ExceptionCode != EXCEPTION_ACCESS_VIOLATION) return EXCEPTION_CONTINUE_SEARCH;
    VirtualProtect(page, 4096, PAGE_READWRITE, &o);
    _mm256_zeroall();
    return EXCEPTION_CONTINUE_EXECUTION;
}
int main(void) {
    int r[4], os;
    char want[32];
    __cpuid(r, 1);
    os = (r[2] >> 27 & 1) && (r[2] >> 28 & 1) && (_xgetbv(0) & 6) == 6;
    printf("AVX %d, features %d %d\n", os, IsProcessorFeaturePresent(PF_AVX_INSTRUCTIONS_AVAILABLE), IsProcessorFeaturePresent(PF_XSAVE_ENABLED));
    if (!os) return 0;
    for (int i = 0; i < 32; i++) want[i] = (char)(i + 1);
    page = (char *)VirtualAlloc(NULL, 4096, MEM_COMMIT | MEM_RESERVE, PAGE_READONLY);
    AddVectoredExceptionHandler(1, fix);
    _mm256_storeu_si256((__m256i *)page, _mm256_loadu_si256((__m256i *)want));   /* faults, then stores the register again */
    printf("kept %d\n", memcmp(page, want, 32) == 0);
    return 0;
}
