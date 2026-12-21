// D151: what a threaded Windows program uses: std::thread and friends, and KERNEL32's own objects.
#include <windows.h>
#include <process.h>
#include <stdio.h>
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <future>
#include <mutex>
#include <shared_mutex>
#include <thread>
#include <vector>
static CRITICAL_SECTION section; static long guarded; static std::atomic<long> atomics;
struct Noisy { std::atomic<int> *gone; ~Noisy() { if (gone) ++*gone; } };
static std::atomic<int> gone; static thread_local Noisy noisy; static thread_local int mine = 5;
static DWORD WINAPI count(void *p) {
    for (int i = 0; i < 500; i++) { EnterCriticalSection(&section); guarded++; LeaveCriticalSection(&section); atomics++; }
    return (DWORD)(size_t)p;
}
static unsigned __stdcall crt_thread(void *p) { *(int *)p = 11; _endthreadex(12); return 0; }
static HANDLE turn[2];
static DWORD WINAPI pong(void *) { for (int i = 0; i < 50; i++) { WaitForSingleObject(turn[1], INFINITE); guarded++; SetEvent(turn[0]); } return 0; }
int main() {
    setvbuf(stdout, NULL, _IONBF, 0);
    InitializeCriticalSection(&section);
    HANDLE h[4]; DWORD code, sum = 0;
    for (int i = 0; i < 4; i++) h[i] = CreateThread(NULL, 0, count, (void *)(size_t)(i + 1), i == 3 ? CREATE_SUSPENDED : 0, NULL);
    printf("suspended waits %lu\n", WaitForSingleObject(h[3], 50)); ResumeThread(h[3]);
    WaitForMultipleObjects(4, h, TRUE, INFINITE);
    for (int i = 0; i < 4; i++) { GetExitCodeThread(h[i], &code); sum += code; CloseHandle(h[i]); }
    printf("critical section %ld, atomics %ld, codes %lu\n", guarded, atomics.load(), sum);
    int v = 0; h[0] = (HANDLE)_beginthreadex(NULL, 0, crt_thread, &v, 0, NULL); WaitForSingleObject(h[0], INFINITE); GetExitCodeThread(h[0], &code);
    printf("_beginthreadex %d %lu\n", v, code);
    guarded = 0; turn[0] = CreateEventW(NULL, FALSE, FALSE, NULL); turn[1] = CreateEventW(NULL, FALSE, FALSE, NULL);
    h[0] = CreateThread(NULL, 0, pong, NULL, 0, NULL);
    for (int i = 0; i < 50; i++) { SetEvent(turn[1]); WaitForSingleObject(turn[0], INFINITE); }
    WaitForSingleObject(h[0], INFINITE); printf("events %ld\n", guarded);
    HANDLE semaphore = CreateSemaphoreW(NULL, 1, 2, NULL); LONG before;
    DWORD a = WaitForSingleObject(semaphore, 0), b = WaitForSingleObject(semaphore, 10); ReleaseSemaphore(semaphore, 2, &before);
    printf("semaphore %lu %lu %ld full %d\n", a, b, before, !ReleaseSemaphore(semaphore, 1, NULL));
    HANDLE mutex = CreateMutexW(NULL, TRUE, NULL); DWORD other = 0;
    std::thread([&] { other = WaitForSingleObject(mutex, 20); }).join(); ReleaseMutex(mutex);
    std::thread([&] { WaitForSingleObject(mutex, INFINITE); }).join();
    printf("mutex %lu then abandoned %lu\n", other, WaitForSingleObject(mutex, INFINITE));
    std::mutex m; std::condition_variable cv; int stage = 0; long total = 0; std::vector<std::thread> pool;
    for (int i = 0; i < 8; i++) pool.emplace_back([&, i] {
        noisy.gone = &gone; mine += i; std::unique_lock<std::mutex> l(m); cv.wait(l, [&] { return stage == i; }); total = total * 10 + mine - 5; stage++; cv.notify_all(); });
    for (auto &t : pool) t.join();
    printf("ordered %ld, thread locals gone %d, mine %d\n", total, gone.load(), mine);
    std::shared_mutex rw; int readers = 0; std::atomic<int> most{0}, now{0}; pool.clear();
    for (int i = 0; i < 4; i++) pool.emplace_back([&] { std::shared_lock<std::shared_mutex> l(rw); int n = ++now; int o = most; while (n > o && !most.compare_exchange_weak(o, n)); Sleep(100); --now; });
    for (auto &t : pool) t.join(); { std::unique_lock<std::shared_mutex> l(rw); readers = now; }
    printf("readers together %d, left %d\n", most.load() > 1, readers);
    auto f = std::async(std::launch::async, [](int n) { long s = 0; for (int i = 1; i <= n; i++) s += i; return s; }, 100);
    printf("future %ld\n", f.get());
    std::future<int> thrown = std::async(std::launch::async, []() -> int { throw std::runtime_error("across threads"); });
    try { thrown.get(); } catch (std::exception &e) { printf("caught %s\n", e.what()); }
    std::unique_lock<std::mutex> l(m); auto t0 = std::chrono::steady_clock::now(); auto r = cv.wait_for(l, std::chrono::milliseconds(60)); l.unlock();
    auto ms = std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now() - t0).count();
    printf("timed out %d, in time %d\n", r == std::cv_status::timeout, ms >= 55 && ms < 1000);
    long word = 0, same = 0; std::thread w([&] { while (word == same) WaitOnAddress(&word, &same, 4, INFINITE); puts("address woke"); });
    Sleep(20); InterlockedExchange(&word, 1); WakeByAddressAll(&word); w.join();
    printf("processors %d\n", std::thread::hardware_concurrency() > 0);
    std::thread([] { for (;;) Sleep(1000); }).detach();
    return 21;
}
