/* msgwait.c: MsgWaitForMultipleObjects and its Ex form, GetQueueStatus and WaitMessage: which messages end the wait,
   that messages already looked at do not until new ones come, and how each kind is reported.  Prints one line for each
   case; DJOS must print what Windows does.  "msgwait input" waits for a key, a click and a message sent by another
   program, which "msgwait send" is; its title says which it waits for next, and the test on DJOS types and clicks then.
   "msgwait leave" ends with its window open.

   cl:   cl /nologo /W4 /O2 /MT msgwait.c /link user32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>
#include <string.h>

static int apcs;
static HWND window;
static HANDLE event;

static VOID CALLBACK apc(ULONG_PTR p) { apcs += (int)p; }
static LRESULT CALLBACK Proc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    if (m == WM_USER + 1) printf("  sent %d\n", (int)w);
    if (m == WM_PAINT) puts("  paint");
    return DefWindowProcW(h, m, w, l);
}
static DWORD WINAPI poster(LPVOID p) { Sleep(100); PostMessageW(window, WM_USER, (WPARAM)p, 0); return 0; }
static DWORD WINAPI setter(LPVOID p) { (void)p; Sleep(100); SetEvent(event); return 0; }
static DWORD WINAPI sender(LPVOID p) { Sleep(100); return (DWORD)SendMessageW(window, WM_USER + 1, (WPARAM)p, 0); }

static void drain(void)
{
    MSG msg; int n = 0;
    while (PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE)) { n++; DispatchMessageW(&msg); }
    (void)n;
}

static void queue(const char *what, UINT flags)
{
    DWORD s = GetQueueStatus(flags);
    printf("%s queue now %lx new %lx\n", what, s >> 16, s & 0xFFFF);
}

static DWORD now(const char *what, DWORD count, const HANDLE *handles, BOOL all, DWORD limit, DWORD mask)
{
    DWORD r = MsgWaitForMultipleObjects(count, handles, all, limit, mask);
    printf("%s %lu\n", what, r);
    return r;
}

static int input(void)
{
    MSG msg; DWORD r; int k;
    ShowWindow(window, SW_SHOW); drain(); puts("INPUT"); SetWindowTextW(window, L"key");
    r = MsgWaitForMultipleObjects(1, &event, FALSE, 20000, QS_KEY); k = PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE);
    printf("key %lu %d %x %d\n", r, k, msg.message, (int)msg.wParam); drain(); SetWindowTextW(window, L"button");
    r = MsgWaitForMultipleObjects(1, &event, FALSE, 20000, QS_MOUSEBUTTON);
    while ((k = PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE)) != 0 && msg.message != WM_LBUTTONDOWN) ;
    printf("button %lu %d %x\n", r, k, msg.message); drain(); SetWindowTextW(window, L"send");
    r = MsgWaitForMultipleObjects(1, &event, FALSE, 20000, QS_SENDMESSAGE); printf("other program %lu\n", r);
    drain(); DestroyWindow(window); puts("INPUT-END");
    return 0;
}

int main(int argc, char **argv)
{
    WNDCLASSW w; MSG msg; HANDLE h[2], thread; DWORD r, t, code; int k;
    HINSTANCE instance = GetModuleHandleW(NULL);
    setvbuf(stdout, NULL, _IONBF, 0);
    if (argc > 1 && strcmp(argv[1], "send") == 0) {
        printf("send %d\n", (int)SendMessageW(FindWindowW(L"MsgWait", NULL), WM_USER + 1, 5, 0));
        return 0;
    }
    ZeroMemory(&w, sizeof w); w.lpfnWndProc = Proc; w.hInstance = instance; w.lpszClassName = L"MsgWait"; RegisterClassW(&w);
    window = CreateWindowExW(0, L"MsgWait", L"", WS_POPUP, 0, 0, 50, 50, NULL, NULL, instance, NULL);
    event = h[0] = CreateEventW(NULL, FALSE, FALSE, NULL); h[1] = CreateEventW(NULL, TRUE, FALSE, NULL);
    drain(); GetQueueStatus(QS_ALLINPUT);
    if (argc > 1 && strcmp(argv[1], "leave") == 0) { ShowWindow(window, SW_SHOW); return 0; }
    if (argc > 1) return input();

    puts("objects");
    now("nothing", 2, h, FALSE, 20, QS_ALLINPUT);
    now("no handles", 0, NULL, FALSE, 20, QS_ALLINPUT);
    SetEvent(h[1]); now("second", 2, h, FALSE, 1000, QS_ALLINPUT); ResetEvent(h[1]);
    SetEvent(h[0]); now("first", 2, h, FALSE, 1000, QS_ALLINPUT); now("taken", 2, h, FALSE, 0, QS_ALLINPUT);

    puts("posted");
    PostMessageW(window, WM_USER, 1, 0);
    now("other mask", 2, h, FALSE, 0, QS_PAINT);
    now("posted", 2, h, FALSE, 1000, QS_POSTMESSAGE);
    now("still there", 2, h, FALSE, 0, QS_POSTMESSAGE);
    PeekMessageW(&msg, NULL, 0, 0, PM_NOREMOVE);
    now("looked at", 2, h, FALSE, 0, QS_ALLINPUT);
    r = MsgWaitForMultipleObjectsEx(2, h, 0, QS_ALLINPUT, MWMO_INPUTAVAILABLE); printf("available %lu\n", r);
    PostMessageW(window, WM_USER, 2, 0);
    now("new one", 2, h, FALSE, 0, QS_ALLINPUT);
    SetEvent(h[0]); now("both", 2, h, FALSE, 0, QS_ALLINPUT);
    drain(); now("drained", 2, h, FALSE, 0, QS_ALLINPUT);

    puts("looking");
    PostMessageW(window, WM_USER, 1, 0); PostMessageW(window, WM_USER, 2, 0);
    PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE); now("one of two", 0, NULL, FALSE, 0, QS_ALLINPUT); drain();
    PostMessageW(window, WM_USER, 1, 0);
    k = PeekMessageW(&msg, NULL, WM_CHAR, WM_CHAR, PM_REMOVE); printf("filtered %d\n", k);
    now("after filtered", 0, NULL, FALSE, 0, QS_ALLINPUT); drain();
    ShowWindow(window, SW_SHOWNA); drain(); GetQueueStatus(QS_ALLINPUT);
    InvalidateRect(window, NULL, TRUE); now("invalid", 0, NULL, FALSE, 0, QS_PAINT);
    k = PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE); printf("paint message %d %d\n", k, msg.message == WM_PAINT);
    DispatchMessageW(&msg); now("painted", 0, NULL, FALSE, 0, QS_PAINT);
    InvalidateRect(window, NULL, TRUE); now("invalid again", 0, NULL, FALSE, 0, QS_PAINT);
    drain(); ShowWindow(window, SW_HIDE); drain(); GetQueueStatus(QS_ALLINPUT);

    puts("status");
    queue("empty", QS_ALLINPUT);
    PostMessageW(window, WM_USER, 1, 0); queue("posted", QS_ALLINPUT); queue("again", QS_ALLINPUT);
    now("after status", 0, NULL, FALSE, 0, QS_ALLINPUT);
    queue("masked", QS_PAINT); drain(); queue("drained", QS_ALLINPUT);
    SetTimer(window, 1, 10, NULL);
    r = MsgWaitForMultipleObjects(0, NULL, FALSE, 5000, QS_TIMER); printf("timer %lu\n", r);
    KillTimer(window, 1); drain(); GetQueueStatus(QS_ALLINPUT);
    PostQuitMessage(3); now("quit", 0, NULL, FALSE, 1000, QS_ALLINPUT);
    k = PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE); printf("quit message %d %d\n", k, msg.message == WM_QUIT);

    puts("all");
    SetEvent(h[0]); SetEvent(h[1]); now("no message", 2, h, TRUE, 20, QS_ALLINPUT);
    PostMessageW(window, WM_USER, 1, 0); now("all", 2, h, TRUE, 1000, QS_ALLINPUT); ResetEvent(h[1]);
    now("first taken", 1, h, FALSE, 0, 0); drain();

    puts("threads");
    thread = CreateThread(NULL, 0, poster, (LPVOID)7, 0, NULL);
    r = MsgWaitForMultipleObjects(2, h, FALSE, 5000, QS_ALLINPUT); k = PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE);
    printf("message %lu %d %d\n", r, k, (int)msg.wParam); WaitForSingleObject(thread, 5000); CloseHandle(thread);
    thread = CreateThread(NULL, 0, setter, NULL, 0, NULL);
    now("event", 2, h, FALSE, 5000, QS_ALLINPUT); WaitForSingleObject(thread, 5000); CloseHandle(thread);
    thread = CreateThread(NULL, 0, sender, (LPVOID)9, 0, NULL);
    while ((r = MsgWaitForMultipleObjects(1, &thread, FALSE, 5000, QS_ALLINPUT)) == WAIT_OBJECT_0 + 1) drain();
    GetExitCodeThread(thread, &code); printf("sender %lu %lu\n", r, code); CloseHandle(thread);

    puts("extended");
    QueueUserAPC(apc, GetCurrentThread(), 1);
    r = MsgWaitForMultipleObjectsEx(0, NULL, 0, QS_ALLINPUT, 0); printf("not alertable %lu %d\n", r, apcs);
    r = MsgWaitForMultipleObjectsEx(0, NULL, 1000, QS_ALLINPUT, MWMO_ALERTABLE); printf("alertable %lu %d\n", r, apcs);
    SetEvent(h[0]); r = MsgWaitForMultipleObjectsEx(2, h, 0, QS_ALLINPUT, MWMO_WAITALL); printf("wait all %lu\n", r);
    SetLastError(0); h[1] = (HANDLE)(LONG_PTR)0x7654; r = MsgWaitForMultipleObjects(2, h, FALSE, 0, QS_ALLINPUT);
    printf("bad handle %lx %lu\n", r, GetLastError());
    SetLastError(0); r = MsgWaitForMultipleObjects(64, h, FALSE, 0, QS_ALLINPUT); printf("too many %lx %lu\n", r, GetLastError());

    puts("wait message");
    thread = CreateThread(NULL, 0, poster, (LPVOID)8, 0, NULL);
    k = WaitMessage(); r = PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE); printf("waited %d %lu %d\n", k, r, (int)msg.wParam);
    WaitForSingleObject(thread, 5000); CloseHandle(thread);
    t = GetTickCount(); r = MsgWaitForMultipleObjects(0, NULL, FALSE, 200, QS_ALLINPUT); t = GetTickCount() - t;
    printf("time %lu %d\n", r, t >= 180 && t < 2000);
    DestroyWindow(window);
    puts("MSGWAIT-END");
    return 0;
}
