/* owned.c: what goes with a window that is destroyed: the windows it owns, theirs, and its child windows, and the messages
   each gets, in order.  Prints one line for each step; DJOS must print what Windows 11 does.

   cl:   cl /nologo /W4 /O2 /MT owned.c /link user32.lib gdi32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>

static HWND w[16];
static const char *names[16];
static int count, refuse;

static const char *name(HWND h)
{
    int k;
    if (h == NULL) return "none";
    for (k = 0; k < count; k++) if (w[k] == h) return names[k];
    return "other";
}

static LRESULT CALLBACK Proc(HWND h, UINT m, WPARAM wp, LPARAM l)
{
    if (m == WM_CLOSE) { printf(" %s:close", name(h)); if (refuse) return 0; }
    if (m == WM_DESTROY) {
        int k, alive = 0;
        for (k = 0; k < count; k++) if (IsWindow(w[k])) alive++;
        printf(" %s:destroy(%d,%s,first %s)", name(h), alive, IsWindowVisible(h) ? "shown" : "hidden", IsWindowVisible(w[0]) ? "shown" : "hidden");
        if (refuse == 2) { refuse = 0; DestroyWindow(w[1]); }
    }
    if (m == WM_NCDESTROY) printf(" %s:ncdestroy", name(h));
    return DefWindowProcW(h, m, wp, l);
}

static INT_PTR CALLBACK DialogProc(HWND h, UINT m, WPARAM wp, LPARAM l)
{
    (void)wp; (void)l;
    if (m == WM_DESTROY) printf(" %s:destroy", name(h));
    return FALSE;
}

/* a modal dialog that destroys its owner */
static INT_PTR CALLBACK ModalProc(HWND h, UINT m, WPARAM wp, LPARAM l)
{
    (void)wp; (void)l;
    if (m == WM_INITDIALOG) { names[count] = "modal"; w[count++] = h; PostMessageW(h, WM_APP, 0, 0); }
    if (m == WM_APP) DestroyWindow(w[0]);
    if (m == WM_DESTROY) printf(" %s:destroy", name(h));
    return FALSE;
}

static HWND make(const char *what, DWORD style, HWND parent)
{
    names[count] = what;
    w[count] = CreateWindowExW(0, L"Owned", L"", style, 100 + 20 * count, 100 + 20 * count, 120, 80, parent, NULL, GetModuleHandleW(NULL), NULL);
    return w[count++];
}

/* a window of another thread's, owned by the first: whether it is there and shown once its owner is gone */
static DWORD WINAPI Other(LPVOID arg)
{
    MSG msg; int k;
    HWND mine = CreateWindowExW(0, L"Owned", L"", WS_POPUP, 300, 300, 50, 50, w[0], NULL, GetModuleHandleW(NULL), NULL);
    ShowWindow(mine, SW_SHOWNOACTIVATE);
    SetEvent((HANDLE)arg);
    for (k = 0; k < 50; k++) { while (PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE)) DispatchMessageW(&msg); Sleep(10); }
    return (IsWindow(mine) ? 1 : 0) + (IsWindowVisible(mine) ? 2 : 0);
}

static void drain(void) { MSG msg; while (PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE)) DispatchMessageW(&msg); }

static void start(const char *what) { drain(); printf("%s:", what); }

static void finish(void)
{
    int k;
    drain();
    printf(" | left");
    for (k = 0; k < count; k++) if (IsWindow(w[k])) printf(" %s", names[k]);
    printf(", focus %s\n", name(GetFocus()));
    refuse = 0;
    for (k = 0; k < count; k++) if (IsWindow(w[k])) { printf("  cleanup:"); DestroyWindow(w[k]); puts(""); }
    drain(); count = 0;
}

int main(void)
{
    const DWORD popup = WS_POPUP | WS_VISIBLE;
    static struct { DLGTEMPLATE t; WORD menu, klass, title, pad; } box = {{ WS_POPUP | WS_VISIBLE, 0, 0, 10, 10, 60, 40 }, 0, 0, 0, 0};
    WNDCLASSW wc = {0};
    HWND a, b, c;
    HANDLE ready, thread; DWORD left = 9;
    setvbuf(stdout, NULL, _IONBF, 0);
    wc.lpfnWndProc = Proc; wc.hInstance = GetModuleHandleW(NULL); wc.lpszClassName = L"Owned";
    RegisterClassW(&wc);

    a = make("a", popup, NULL); make("b", popup, a);
    start("one owned"); DestroyWindow(a); finish();

    a = make("a", popup, NULL); b = make("b", popup, a); make("c", popup, b); make("d", popup, a); make("other", popup, NULL);
    start("chain"); DestroyWindow(a); finish();

    a = make("a", popup, NULL); c = make("x", popup, NULL); b = make("b", popup, a); make("c", popup, b); SetFocus(c);
    start("middle"); DestroyWindow(b); finish();

    a = make("a", popup, NULL); make("kid", WS_CHILD | WS_VISIBLE, a); b = make("b", popup, a); make("bkid", WS_CHILD | WS_VISIBLE, b);
    start("children"); DestroyWindow(a); finish();

    a = make("a", popup, NULL); c = make("kid", WS_CHILD | WS_VISIBLE, a); make("b", popup, c);
    start("owner is a child's top"); DestroyWindow(c); finish();

    a = make("a", popup, NULL); make("b", WS_POPUP, a);
    start("hidden owned"); DestroyWindow(a); finish();

    a = make("a", popup, NULL); make("b", popup, a);
    start("WM_CLOSE"); SendMessageW(a, WM_CLOSE, 0, 0); finish();

    a = make("a", popup, NULL); make("b", popup, a); refuse = 1;
    start("owned refuses to close"); DestroyWindow(a); finish();

    a = make("a", popup, NULL); make("b", popup, a); make("c", popup, a); refuse = 2;
    start("destroyed while destroying"); DestroyWindow(a); finish();

    a = make("a", popup, NULL); make("b", popup, NULL);
    start("not owned"); DestroyWindow(a); finish();

    a = make("a", popup, NULL); names[count] = "dialog"; w[count] = CreateDialogIndirectParamW(wc.hInstance, &box.t, a, DialogProc, 0); count++;
    start("dialog"); DestroyWindow(a); finish();

    a = make("a", popup, NULL); b = make("b", popup, a); make("other", popup, NULL); SetFocus(b);
    start("only what is owned"); DestroyWindow(b); finish();

    a = make("a", popup, NULL);
    start("modal"); printf(" result %d", (int)DialogBoxIndirectParamW(wc.hInstance, &box.t, a, ModalProc, 0)); finish();

    a = make("a", popup, NULL); drain();
    ready = CreateEventW(NULL, FALSE, FALSE, NULL); thread = CreateThread(NULL, 0, Other, ready, 0, NULL);
    while (MsgWaitForMultipleObjects(1, &ready, FALSE, 5000, QS_ALLINPUT) == WAIT_OBJECT_0 + 1) drain();
    start("another thread's"); DestroyWindow(a); finish();
    WaitForSingleObject(thread, 5000); GetExitCodeThread(thread, &left);
    printf("  its window: %s, %s\n", left & 1 ? "there" : "gone", left & 2 ? "shown" : "hidden");
    return 0;
}
