// D151: a program whose main thread ends it, or that is interrupted, while others run, wait, fault and map memory.
#include <winsock2.h>
#include <stdio.h>
#include <thread>
#include <mutex>
int main(int argc, char**) {
    WSADATA d; WSAStartup(0x202, &d);
    static volatile long n = 0; static std::mutex m; m.lock();
    std::thread([] { for (;;) n++; }).detach();
    std::thread([] { Sleep(INFINITE); }).detach();
    std::thread([] { m.lock(); }).detach();
    std::thread([] { char c; SOCKET s = socket(AF_INET, SOCK_DGRAM, 0); sockaddr_in a{}; a.sin_family = AF_INET; a.sin_port = htons(5000); printf("b %d\n", bind(s, (sockaddr*)&a, sizeof a)); recv(s, &c, 1, 0); }).detach();
    std::thread([] { __try { Sleep(100); *(volatile int*)0 = 0; } __except (1) { puts("caught"); } }).detach();
    std::thread([] { for (;;) VirtualFree(VirtualAlloc(0, 65536, MEM_COMMIT|MEM_RESERVE, PAGE_READWRITE), 0, MEM_RELEASE); }).detach();
    Sleep(300); printf("spun %d\n", n > 0); fflush(stdout);
    if (argc > 1) Sleep(INFINITE);
    ExitProcess(4);
}
