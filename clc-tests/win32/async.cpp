// D152: asynchronous I/O (completion ports, overlapped sockets, pipes and files, AcceptEx, ConnectEx), APCs, the
// thread pool (work, timers, waits, I/O, cleanup groups), timer queues, registered waits, and named events and
// mutexes shared with a child process.
#define _WINSOCK_DEPRECATED_NO_WARNINGS
#include <winsock2.h>
#include <mswsock.h>
#include <ws2tcpip.h>
#include <windows.h>
#include <stdio.h>
#include <string.h>
#include <atomic>
#include <string>
static void check(const char *what, bool ok) { printf("%s %s\n", what, ok ? "ok" : "FAILED"); if (!ok) printf("  error %lu\n", GetLastError()); }

static int child() {
    HANDLE ev = OpenEventW(EVENT_MODIFY_STATE | SYNCHRONIZE, FALSE, L"Local\\djos-async-event");
    HANDLE mx = OpenMutexW(SYNCHRONIZE, FALSE, L"djos-async-mutex");
    HANDLE again = CreateEventW(NULL, TRUE, FALSE, L"djos-async-event"); DWORD e = GetLastError();
    if (!ev || !mx || !again || e != ERROR_ALREADY_EXISTS) return 1;
    if (OpenEventW(SYNCHRONIZE, FALSE, L"djos-async-nothing") || GetLastError() != ERROR_FILE_NOT_FOUND) return 2;
    if (WaitForSingleObject(mx, 5000) != WAIT_OBJECT_0) return 3;   // the parent let it go
    SetEvent(ev);
    return 7;                                                       // ends holding the mutex: abandoned
}

static std::atomic<int> apcs, ticks, works, waits, ios, queued, registered;
static void CALLBACK apc(ULONG_PTR value) { apcs += (int)value; }
static void CALLBACK done(DWORD error, DWORD bytes, LPOVERLAPPED) { if (!error) apcs += bytes; }
static void CALLBACK alarm(LPVOID, DWORD, DWORD) { apcs += 100; }
static void CALLBACK work(PTP_CALLBACK_INSTANCE, PVOID context, PTP_WORK) { works += (int)(INT_PTR)context; }
static void CALLBACK tick(PTP_CALLBACK_INSTANCE i, PVOID context, PTP_TIMER) { if (++ticks == 3) SetEventWhenCallbackReturns(i, (HANDLE)context); }
static void CALLBACK waited(PTP_CALLBACK_INSTANCE, PVOID, PTP_WAIT, TP_WAIT_RESULT result) { waits += result == WAIT_OBJECT_0 ? 1 : 10; }
static void CALLBACK io(PTP_CALLBACK_INSTANCE, PVOID context, PVOID, ULONG result, ULONG_PTR bytes, PTP_IO) { if (!result) ios += (int)bytes; SetEvent((HANDLE)context); }
static void CALLBACK queue_timer(PVOID context, BOOLEAN fired) { if (fired && ++queued == 2) SetEvent((HANDLE)context); }
static void CALLBACK registered_wait(PVOID, BOOLEAN timed_out) { registered += timed_out ? 10 : 1; }

int main(int argc, char **argv) {
    setvbuf(stdout, NULL, _IONBF, 0);
    if (argc > 1 && !strcmp(argv[1], "child")) return child();
    WSADATA d; WSAStartup(MAKEWORD(2, 2), &d);

    // completion ports alone
    HANDLE port = CreateIoCompletionPort(INVALID_HANDLE_VALUE, NULL, 0, 0); DWORD bytes; ULONG_PTR key; LPOVERLAPPED ov;
    check("port", port != NULL);
    check("empty port times out", !GetQueuedCompletionStatus(port, &bytes, &key, &ov, 20) && GetLastError() == WAIT_TIMEOUT && ov == NULL);
    PostQueuedCompletionStatus(port, 5, 77, (LPOVERLAPPED)0x1234); PostQueuedCompletionStatus(port, 6, 78, NULL);
    check("posted", GetQueuedCompletionStatus(port, &bytes, &key, &ov, 0) && bytes == 5 && key == 77 && ov == (LPOVERLAPPED)0x1234);
    OVERLAPPED_ENTRY entries[4]; ULONG removed;
    check("posted ex", GetQueuedCompletionStatusEx(port, entries, 4, &removed, 0, FALSE) && removed == 1 && entries[0].lpCompletionKey == 78);

    // AcceptEx, ConnectEx and overlapped WSARecv and WSASend through the port
    SOCKET l = WSASocketW(AF_INET, SOCK_STREAM, 0, NULL, 0, WSA_FLAG_OVERLAPPED); sockaddr_in a = {}; a.sin_family = AF_INET; a.sin_addr.s_addr = htonl(INADDR_LOOPBACK); int n = sizeof a;
    bind(l, (sockaddr *)&a, sizeof a); listen(l, 5); getsockname(l, (sockaddr *)&a, &n);
    GUID ga = WSAID_ACCEPTEX, gc = WSAID_CONNECTEX, gs = WSAID_GETACCEPTEXSOCKADDRS; LPFN_ACCEPTEX acceptEx; LPFN_CONNECTEX connectEx; LPFN_GETACCEPTEXSOCKADDRS addresses; DWORD got;
    check("extensions", !WSAIoctl(l, SIO_GET_EXTENSION_FUNCTION_POINTER, &ga, sizeof ga, &acceptEx, sizeof acceptEx, &got, NULL, NULL)
                        && !WSAIoctl(l, SIO_GET_EXTENSION_FUNCTION_POINTER, &gc, sizeof gc, &connectEx, sizeof connectEx, &got, NULL, NULL)
                        && !WSAIoctl(l, SIO_GET_EXTENSION_FUNCTION_POINTER, &gs, sizeof gs, &addresses, sizeof addresses, &got, NULL, NULL));
    CreateIoCompletionPort((HANDLE)l, port, 1, 0);
    SOCKET s = WSASocketW(AF_INET, SOCK_STREAM, 0, NULL, 0, WSA_FLAG_OVERLAPPED), c = WSASocketW(AF_INET, SOCK_STREAM, 0, NULL, 0, WSA_FLAG_OVERLAPPED);
    char buffer[64 + 2 * (sizeof(sockaddr_in) + 16)]; OVERLAPPED oa = {}, oc = {};
    BOOL accepted = acceptEx(l, s, buffer, 5, sizeof(sockaddr_in) + 16, sizeof(sockaddr_in) + 16, &got, &oa);
    check("accept pending", !accepted && WSAGetLastError() == ERROR_IO_PENDING);
    sockaddr_in here = {}; here.sin_family = AF_INET; bind(c, (sockaddr *)&here, sizeof here); CreateIoCompletionPort((HANDLE)c, port, 2, 0);
    BOOL connected = connectEx(c, (sockaddr *)&a, sizeof a, (void *)"hello", 5, &got, &oc);
    check("connect", connected || WSAGetLastError() == ERROR_IO_PENDING);
    int seen = 0;
    for (int i = 0; i < 2; i++) if (GetQueuedCompletionStatus(port, &bytes, &key, &ov, 5000)) seen |= key == 1 && ov == &oa && bytes == 5 ? 1 : key == 2 && ov == &oc && bytes == 5 ? 2 : 4;
    check("accepted and connected", seen == 3 && !memcmp(buffer, "hello", 5));
    sockaddr *local, *remote; int ll, rl; addresses(buffer, 5, sizeof(sockaddr_in) + 16, sizeof(sockaddr_in) + 16, &local, &ll, &remote, &rl);
    check("addresses", ((sockaddr_in *)local)->sin_port == a.sin_port && ((sockaddr_in *)remote)->sin_addr.s_addr == htonl(INADDR_LOOPBACK));
    setsockopt(s, SOL_SOCKET, SO_UPDATE_ACCEPT_CONTEXT, (char *)&l, sizeof l); CreateIoCompletionPort((HANDLE)s, port, 3, 0);
    char in[16] = {}; WSABUF rb = {sizeof in, in}; DWORD flags = 0; OVERLAPPED orv = {};
    int r = WSARecv(s, &rb, 1, NULL, &flags, &orv, NULL); check("receive pending", r != 0 && WSAGetLastError() == WSA_IO_PENDING);
    check("not yet", !GetQueuedCompletionStatus(port, &bytes, &key, &ov, 30) && GetLastError() == WAIT_TIMEOUT);
    check("not done", !HasOverlappedIoCompleted(&orv));
    WSABUF sb = {6, (char *)"world!"}; OVERLAPPED osd = {}; WSASend(c, &sb, 1, NULL, 0, &osd, NULL);
    seen = 0;
    for (int i = 0; i < 2; i++) if (GetQueuedCompletionStatus(port, &bytes, &key, &ov, 5000)) seen |= key == 3 && ov == &orv && bytes == 6 ? 1 : key == 2 && ov == &osd && bytes == 6 ? 2 : 4;
    check("received and sent", seen == 3 && !memcmp(in, "world!", 6) && HasOverlappedIoCompleted(&orv));
    check("overlapped result", WSAGetOverlappedResult(s, &orv, &bytes, FALSE, &flags) && bytes == 6);
    SetFileCompletionNotificationModes((HANDLE)c, FILE_SKIP_COMPLETION_PORT_ON_SUCCESS);
    OVERLAPPED os2 = {}; r = WSASend(c, &sb, 1, &got, 0, &os2, NULL); check("sent at once", r == 0 && got == 6);
    check("no packet", !GetQueuedCompletionStatus(port, &bytes, &key, &ov, 30) && GetLastError() == WAIT_TIMEOUT);
    OVERLAPPED orc = {}; WSARecv(c, &rb, 1, NULL, &flags, &orc, NULL);
    check("cancel", CancelIoEx((HANDLE)c, &orc) && GetQueuedCompletionStatus(port, &bytes, &key, &ov, 5000) == FALSE && GetLastError() == ERROR_OPERATION_ABORTED && ov == &orc);
    closesocket(c); r = WSARecv(s, &rb, 1, NULL, &flags, &orv, NULL);
    check("end", (r == 0 || WSAGetLastError() == WSA_IO_PENDING) && GetQueuedCompletionStatus(port, &bytes, &key, &ov, 5000) && bytes == 6);
    r = WSARecv(s, &rb, 1, NULL, &flags, &orv, NULL);
    check("end of stream", (r == 0 || WSAGetLastError() == WSA_IO_PENDING) && GetQueuedCompletionStatus(port, &bytes, &key, &ov, 5000) && bytes == 0);
    closesocket(s); closesocket(l);

    // an overlapped named pipe, with an event
    HANDLE pipe = CreateNamedPipeW(L"\\\\.\\pipe\\djos-async", PIPE_ACCESS_DUPLEX | FILE_FLAG_OVERLAPPED, PIPE_TYPE_BYTE | PIPE_WAIT, 4, 4096, 4096, 0, NULL);
    OVERLAPPED op = {}; op.hEvent = CreateEventW(NULL, TRUE, FALSE, NULL);
    check("pipe connect pending", !ConnectNamedPipe(pipe, &op) && GetLastError() == ERROR_IO_PENDING);
    HANDLE client = CreateFileW(L"\\\\.\\pipe\\djos-async", GENERIC_READ | GENERIC_WRITE, 0, NULL, OPEN_EXISTING, FILE_FLAG_OVERLAPPED, NULL);
    check("pipe connected", client != INVALID_HANDLE_VALUE && WaitForSingleObject(op.hEvent, 5000) == WAIT_OBJECT_0 && GetOverlappedResult(pipe, &op, &bytes, FALSE));
    char pb[16] = {}; ResetEvent(op.hEvent);
    check("pipe read pending", !ReadFile(pipe, pb, sizeof pb, NULL, &op) && GetLastError() == ERROR_IO_PENDING);
    check("incomplete", !GetOverlappedResult(pipe, &op, &bytes, FALSE) && GetLastError() == ERROR_IO_INCOMPLETE);
    OVERLAPPED ow = {}; ow.hEvent = CreateEventW(NULL, TRUE, FALSE, NULL); WriteFile(client, "through", 7, NULL, &ow);
    check("pipe read", GetOverlappedResult(pipe, &op, &bytes, TRUE) && bytes == 7 && !memcmp(pb, "through", 7));
    // ReadFileEx: its routine runs in an alertable wait
    OVERLAPPED ox = {}; check("read ex", ReadFileEx(pipe, pb, sizeof pb, &ox, done));
    WriteFile(client, "abc", 3, NULL, &ow); GetOverlappedResult(client, &ow, &bytes, TRUE);
    check("alertable", SleepEx(5000, TRUE) == WAIT_IO_COMPLETION && apcs == 3);
    CloseHandle(client); ResetEvent(op.hEvent); BOOL br = ReadFile(pipe, pb, sizeof pb, NULL, &op); DWORD be = GetLastError();
    check("broken pipe", !br && (be == ERROR_BROKEN_PIPE || (be == ERROR_IO_PENDING && !GetOverlappedResult(pipe, &op, &bytes, TRUE) && GetLastError() == ERROR_BROKEN_PIPE)));
    CloseHandle(pipe);

    // APCs, and a waitable timer's routine
    QueueUserAPC(apc, GetCurrentThread(), 20);
    check("apc", WaitForSingleObjectEx(op.hEvent, 5000, TRUE) == WAIT_IO_COMPLETION && apcs == 23);
    HANDLE timer = CreateWaitableTimerW(NULL, FALSE, NULL); LARGE_INTEGER due; due.QuadPart = -200000; // 20 ms
    SetWaitableTimer(timer, &due, 0, alarm, NULL, FALSE);
    check("timer routine", SleepEx(5000, TRUE) == WAIT_IO_COMPLETION && apcs == 123);

    // an overlapped file at offsets
    HANDLE file = CreateFileW(L"async.tmp", GENERIC_READ | GENERIC_WRITE, 0, NULL, CREATE_ALWAYS, FILE_FLAG_OVERLAPPED, NULL);
    OVERLAPPED of = {}; of.Offset = 4; of.hEvent = CreateEventW(NULL, TRUE, FALSE, NULL);
    BOOL w = WriteFile(file, "tail", 4, NULL, &of); check("file write", (w || GetLastError() == ERROR_IO_PENDING) && GetOverlappedResult(file, &of, &bytes, TRUE) && bytes == 4);
    of.Offset = 0; WriteFile(file, "head", 4, NULL, &of); GetOverlappedResult(file, &of, &bytes, TRUE);
    char fb[16] = {}; of.Offset = 2; BOOL rd = ReadFile(file, fb, 4, NULL, &of);
    check("file read", (rd || GetLastError() == ERROR_IO_PENDING) && GetOverlappedResult(file, &of, &bytes, TRUE) && bytes == 4 && !memcmp(fb, "adta", 4));
    of.Offset = 100; rd = ReadFile(file, fb, 4, NULL, &of);
    check("file end", !rd && (GetLastError() == ERROR_HANDLE_EOF || (GetLastError() == ERROR_IO_PENDING && !GetOverlappedResult(file, &of, &bytes, TRUE) && GetLastError() == ERROR_HANDLE_EOF)));
    CloseHandle(file); DeleteFileW(L"async.tmp");

    // the thread pool
    TP_CALLBACK_ENVIRON environment; InitializeThreadpoolEnvironment(&environment);
    PTP_CLEANUP_GROUP group = CreateThreadpoolCleanupGroup(); SetThreadpoolCallbackCleanupGroup(&environment, group, NULL);
    PTP_WORK pw = CreateThreadpoolWork(work, (PVOID)5, &environment);
    for (int i = 0; i < 4; i++) SubmitThreadpoolWork(pw);
    WaitForThreadpoolWorkCallbacks(pw, FALSE); check("work", works == 20);
    HANDLE third = CreateEventW(NULL, TRUE, FALSE, NULL);
    PTP_TIMER pt = CreateThreadpoolTimer(tick, third, &environment); FILETIME ft; ULARGE_INTEGER rel; rel.QuadPart = (ULONGLONG)-100000; // 10 ms
    ft.dwLowDateTime = rel.LowPart; ft.dwHighDateTime = rel.HighPart;
    check("timer not set", !IsThreadpoolTimerSet(pt)); SetThreadpoolTimer(pt, &ft, 10, 0); check("timer set", IsThreadpoolTimerSet(pt));
    check("timer ticks", WaitForSingleObject(third, 5000) == WAIT_OBJECT_0 && ticks >= 3);
    SetThreadpoolTimer(pt, NULL, 0, 0); WaitForThreadpoolTimerCallbacks(pt, TRUE); int now = ticks; Sleep(50); check("timer stopped", ticks == now && !IsThreadpoolTimerSet(pt));
    HANDLE signal = CreateEventW(NULL, FALSE, FALSE, NULL);
    PTP_WAIT pwt = CreateThreadpoolWait(waited, NULL, &environment); SetThreadpoolWait(pwt, signal, NULL); SetEvent(signal);
    Sleep(10); WaitForThreadpoolWaitCallbacks(pwt, FALSE); check("wait", waits == 1);
    rel.QuadPart = (ULONGLONG)-200000; ft.dwLowDateTime = rel.LowPart; ft.dwHighDateTime = rel.HighPart; SetThreadpoolWait(pwt, signal, &ft);
    Sleep(100); WaitForThreadpoolWaitCallbacks(pwt, FALSE); check("wait times out", waits == 11);
    // pool I/O on a pipe
    HANDLE pp = CreateNamedPipeW(L"\\\\.\\pipe\\djos-pool", PIPE_ACCESS_INBOUND | FILE_FLAG_OVERLAPPED, PIPE_TYPE_BYTE, 1, 4096, 4096, 0, NULL);
    HANDLE pc = CreateFileW(L"\\\\.\\pipe\\djos-pool", GENERIC_WRITE, 0, NULL, OPEN_EXISTING, 0, NULL);
    HANDLE iodone = CreateEventW(NULL, FALSE, FALSE, NULL); PTP_IO pio = CreateThreadpoolIo(pp, io, iodone, &environment);
    OVERLAPPED opi = {}; StartThreadpoolIo(pio); BOOL ok = ReadFile(pp, pb, sizeof pb, NULL, &opi);
    check("pool io pending", !ok && GetLastError() == ERROR_IO_PENDING);
    WriteFile(pc, "pooled", 6, &bytes, NULL);
    check("pool io", WaitForSingleObject(iodone, 5000) == WAIT_OBJECT_0 && ios == 6);
    WaitForThreadpoolIoCallbacks(pio, FALSE); CloseHandle(pc);
    CloseThreadpoolCleanupGroupMembers(group, FALSE, NULL); CloseThreadpoolCleanupGroup(group); CloseHandle(pp);
    check("callback", TrySubmitThreadpoolCallback([](PTP_CALLBACK_INSTANCE, PVOID e) { SetEvent((HANDLE)e); }, signal, NULL) && WaitForSingleObject(signal, 5000) == WAIT_OBJECT_0);

    // timer queues and registered waits
    HANDLE twice = CreateEventW(NULL, TRUE, FALSE, NULL), qt;
    check("queue timer", CreateTimerQueueTimer(&qt, NULL, queue_timer, twice, 10, 10, 0) && WaitForSingleObject(twice, 5000) == WAIT_OBJECT_0);
    DeleteTimerQueueTimer(NULL, qt, INVALID_HANDLE_VALUE); now = queued; Sleep(50); check("queue timer deleted", queued == now);
    HANDLE rw; check("register", RegisterWaitForSingleObject(&rw, signal, registered_wait, NULL, INFINITE, WT_EXECUTEONLYONCE));
    SetEvent(signal); Sleep(50); check("registered", registered == 1); UnregisterWaitEx(rw, INVALID_HANDLE_VALUE);
    RegisterWaitForSingleObject(&rw, signal, registered_wait, NULL, 20, 0); Sleep(150); UnregisterWaitEx(rw, INVALID_HANDLE_VALUE);
    check("registered times out", registered >= 21);

    // named objects shared with a child
    HANDLE ev = CreateEventW(NULL, TRUE, FALSE, L"djos-async-event"); check("named event", ev && GetLastError() == 0);
    HANDLE mx = CreateMutexW(NULL, TRUE, L"Local\\djos-async-mutex");
    check("wrong kind", !CreateSemaphoreW(NULL, 0, 1, L"djos-async-event") && GetLastError() == ERROR_INVALID_HANDLE);
    wchar_t self[MAX_PATH]; GetModuleFileNameW(NULL, self, MAX_PATH); std::wstring line = L"\""; line += self; line += L"\" child";
    STARTUPINFOW si = {sizeof si}; PROCESS_INFORMATION pi;
    check("child", CreateProcessW(NULL, line.data(), NULL, NULL, FALSE, 0, NULL, NULL, &si, &pi));
    Sleep(50); check("not yet signalled", WaitForSingleObject(ev, 0) == WAIT_TIMEOUT); ReleaseMutex(mx);
    check("child signalled", WaitForSingleObject(ev, 5000) == WAIT_OBJECT_0);
    DWORD code; WaitForSingleObject(pi.hProcess, 5000); GetExitCodeProcess(pi.hProcess, &code); printf("child %lu\n", code);
    check("abandoned", WaitForSingleObject(mx, 5000) == WAIT_ABANDONED); ReleaseMutex(mx);
    CloseHandle(ev); CloseHandle(mx); CloseHandle(pi.hProcess); CloseHandle(pi.hThread);
    check("name gone", !OpenEventW(SYNCHRONIZE, FALSE, L"djos-async-event") && GetLastError() == ERROR_FILE_NOT_FOUND);
    WSACleanup(); return 31;
}
