/* queues.c: each thread has its own message queue.  Which thread runs a window's procedure, where posted messages,
   timers, WM_QUIT and paints go, what a thread may do to another's window, and what is left when a thread ends.
   Prints one line for each case; DJOS must print what Windows does.

   cl:   cl /nologo /W4 /O2 /MT queues.c /link user32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>

static DWORD ids[2];
static HANDLE ready, handled;
static HWND own, theirs, edit;
static int destroyed;
static volatile LONG paints;             /* how many paints to report: a system may paint more often */

static int me(void) { return GetCurrentThreadId() == ids[0] ? 0 : GetCurrentThreadId() == ids[1] ? 1 : 2; }

static LRESULT CALLBACK Proc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    const char *who = h == own ? "main's" : "worker's";
    switch (m) {
    case WM_SETTEXT: printf("  %s settext on %d\n", who, me()); break;
    case WM_GETTEXT: printf("  %s gettext on %d\n", who, me()); break;
    case WM_SHOWWINDOW: printf("  %s show %d on %d\n", who, (int)w, me()); break;
    case WM_ENABLE: printf("  %s enable %d on %d\n", who, (int)w, me()); break;
    case WM_DESTROY: destroyed++; break;
    case WM_COMMAND: printf("  %s command %d %d on %d\n", who, LOWORD(w), HIWORD(w), me()); return 0;
    case WM_PAINT: { PAINTSTRUCT ps; BeginPaint(h, &ps); EndPaint(h, &ps);
        if (h == theirs && InterlockedExchange(&paints, 0)) { printf("  %s paint on %d\n", who, me()); SetEvent(handled); }
        return 0; }
    case WM_TIMER: KillTimer(h, w); printf("  %s timer %d on %d\n", who, (int)w, me()); SetEvent(handled); return 0;
    case WM_USER: printf("  %s sent %d on %d, across %d\n", who, (int)w, me(), InSendMessage()); return w * 2;
    case WM_USER + 1: printf("  %s posted %d on %d, across %d\n", who, (int)w, me(), InSendMessage()); SetEvent(handled); return 0;
    case WM_USER + 2: printf("  %s asks\n", who); return SendMessageW(own, WM_USER, w + 1, 0);
    case WM_USER + 3: SetCapture(h); printf("  worker captures %d\n", GetCapture() == h); return 0;
    case WM_USER + 4: PostQuitMessage((int)w); return 0;
    case WM_USER + 5: return DestroyWindow(h);
    }
    return DefWindowProcW(h, m, w, l);
}

static DWORD WINAPI worker(LPVOID leave)
{
    MSG msg;
    ids[1] = GetCurrentThreadId();
    theirs = CreateWindowExW(0, L"Queues", L"worker", WS_POPUP, 60, 0, 50, 50, NULL, NULL, GetModuleHandleW(NULL), NULL);
    edit = CreateWindowExW(0, L"EDIT", L"", WS_CHILD, 0, 0, 40, 20, theirs, (HMENU)5, GetModuleHandleW(NULL), NULL);
    SetEvent(ready);
    if (leave) return 5;
    while (GetMessageW(&msg, NULL, 0, 0) > 0) {
        if (msg.hwnd == NULL) { printf("  thread message %d on %d\n", (int)msg.wParam, me()); SetEvent(handled); }
        DispatchMessageW(&msg);
    }
    printf("  worker quits %d\n", (int)msg.wParam);
    return (DWORD)msg.wParam;
}

static void queue(const char *what)
{
    MSG msg; int n = 0;
    while (PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE)) { n++; DispatchMessageW(&msg); }
    printf("%s: %d in main's queue\n", what, n);
}

int main(void)
{
    WNDCLASSW w; MSG msg; WCHAR b[20]; HANDLE thread; DWORD r, process, code; int k;
    HINSTANCE instance = GetModuleHandleW(NULL);
    setvbuf(stdout, NULL, _IONBF, 0);
    ids[0] = GetCurrentThreadId();
    ZeroMemory(&w, sizeof w); w.lpfnWndProc = Proc; w.hInstance = instance; w.lpszClassName = L"Queues"; RegisterClassW(&w);
    ready = CreateEventW(NULL, FALSE, FALSE, NULL); handled = CreateEventW(NULL, FALSE, FALSE, NULL);
    own = CreateWindowExW(0, L"Queues", L"main", WS_POPUP, 0, 0, 50, 50, NULL, NULL, instance, NULL);
    while (PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE)) DispatchMessageW(&msg);
    thread = CreateThread(NULL, 0, worker, NULL, 0, NULL); WaitForSingleObject(ready, 5000);

    puts("owners");
    r = GetWindowThreadProcessId(own, &process); printf("own %d %d\n", r == ids[0], process == GetCurrentProcessId());
    printf("theirs %d edit %d\n", GetWindowThreadProcessId(theirs, NULL) == ids[1], GetWindowThreadProcessId(edit, NULL) == ids[1]);
    SetLastError(0); r = GetWindowThreadProcessId((HWND)(LONG_PTR)0x7654, NULL); printf("none %lu %lu\n", r, GetLastError());

    puts("sent");
    printf("to own %d\n", (int)SendMessageW(own, WM_USER, 1, 0));
    printf("to theirs %d\n", (int)SendMessageW(theirs, WM_USER, 2, 0));
    printf("and back %d\n", (int)SendMessageW(theirs, WM_USER + 2, 3, 0));
    k = SetWindowTextW(theirs, L"new"); printf("set %d\n", k);
    k = GetWindowTextW(theirs, b, 20); printf("get %d %04x\n", k, b[0]);
    k = SetWindowTextW(edit, L"x"); printf("edit %d\n", k);
    paints = 1; k = ShowWindow(theirs, SW_SHOWNA); WaitForSingleObject(handled, 5000); printf("shown %d\n", k);
    k = EnableWindow(theirs, FALSE); printf("enable %d\n", k); k = EnableWindow(theirs, TRUE); printf("enable %d\n", k);

    puts("posted");
    PostMessageW(theirs, WM_USER + 1, 4, 0); WaitForSingleObject(handled, 5000); queue("theirs");
    PostMessageW(own, WM_USER + 1, 5, 0); queue("own"); ResetEvent(handled);
    PostMessageW(NULL, WM_USER, 6, 0); k = PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE); printf("null %d %d\n", k, (int)msg.wParam);
    k = PostThreadMessageW(ids[1], WM_USER, 7, 0); WaitForSingleObject(handled, 5000); printf("thread %d\n", k); queue("thread");
    k = PostThreadMessageW(ids[0], WM_USER, 8, 0); PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE); printf("self %d %d\n", k, (int)msg.wParam);
    SetLastError(0); k = PostThreadMessageW(0x7654321, WM_USER, 8, 0); printf("no thread %d %lu\n", k, GetLastError());
    PostMessageW(theirs, WM_USER + 1, 9, 0);
    r = MsgWaitForMultipleObjects(0, NULL, FALSE, 100, QS_ALLINPUT); WaitForSingleObject(handled, 5000); printf("wait %lu\n", r);
    k = PeekMessageW(&msg, theirs, 0, 0, PM_REMOVE); printf("peek theirs %d\n", k);

    puts("others");
    SetTimer(theirs, 11, 20, NULL); WaitForSingleObject(handled, 5000); queue("timer");
    paints = 1; InvalidateRect(theirs, NULL, TRUE); WaitForSingleObject(handled, 5000); queue("paint");
    SendMessageW(theirs, WM_USER + 3, 0, 0); printf("main's capture %d\n", GetCapture() != NULL);
    SetLastError(0); k = DestroyWindow(theirs); printf("destroy %d %lu %d\n", k, GetLastError(), IsWindow(theirs));

    puts("quit");
    SendMessageW(theirs, WM_USER + 4, 12, 0); WaitForSingleObject(thread, 5000); GetExitCodeThread(thread, &code);
    printf("ended %lu\n", code); queue("quit"); CloseHandle(thread);
    printf("left %d %d destroyed %d\n", IsWindow(theirs), IsWindow(edit), destroyed);
    SetLastError(0); k = (int)SendMessageW(theirs, WM_USER, 1, 0); printf("send %d %lu\n", k, GetLastError());
    SetLastError(0); k = PostThreadMessageW(ids[1], WM_USER, 1, 0); printf("post %d %lu\n", k, GetLastError());
    thread = CreateThread(NULL, 0, worker, (LPVOID)1, 0, NULL); WaitForSingleObject(thread, 5000); CloseHandle(thread);
    printf("again %d %d destroyed %d\n", IsWindow(theirs), IsWindow(edit), destroyed);
    k = (int)SendMessageW(own, WM_USER + 5, 0, 0); printf("own gone %d %d destroyed %d\n", k, IsWindow(own), destroyed);
    puts("QUEUES-END");
    return 0;
}
