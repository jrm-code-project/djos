/* attach.c: AttachThreadInput, by which threads share the focus, the capture and the key state.  Prints one line for each
   case; DJOS must print what Windows does.

   cl:   cl /nologo /W4 /O2 /MT attach.c /link user32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>

static DWORD ids[2];
static HANDLE ready;
static HWND own, theirs, edit;
static BOOL told;

static const char *name(HWND h) { return h == NULL ? "none" : h == own ? "own" : h == theirs ? "theirs" : h == edit ? "edit" : "other"; }

static LRESULT CALLBACK Proc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    BYTE keys[256];
    if (told && m == WM_SETFOCUS) printf("  %s setfocus from %s\n", name(h), name((HWND)w));
    if (told && m == WM_KILLFOCUS) printf("  %s killfocus to %s\n", name(h), name((HWND)w));
    if (m == WM_USER) return (LRESULT)GetFocus();
    if (m == WM_USER + 1) return (LRESULT)SetFocus((HWND)w);
    if (m == WM_USER + 2) return (LRESULT)GetCapture();
    if (m == WM_USER + 3) return (LRESULT)SetCapture((HWND)w);
    if (m == WM_USER + 4) return ReleaseCapture();
    if (m == WM_USER + 5) { GetKeyboardState(keys); keys[VK_F9] = (BYTE)w; return SetKeyboardState(keys); }
    if (m == WM_USER + 6) return GetKeyState(VK_F9) < 0;
    return DefWindowProcW(h, m, w, l);
}

static DWORD WINAPI worker(LPVOID p)
{
    MSG msg;
    (void)p;
    ids[1] = GetCurrentThreadId();
    theirs = CreateWindowExW(0, L"Attach", L"", WS_POPUP | WS_VISIBLE, 60, 0, 50, 50, NULL, NULL, GetModuleHandleW(NULL), NULL);
    edit = CreateWindowExW(0, L"EDIT", L"", WS_CHILD | WS_VISIBLE, 0, 0, 40, 20, theirs, NULL, GetModuleHandleW(NULL), NULL);
    SetFocus(theirs); SetEvent(ready);
    while (GetMessageW(&msg, NULL, 0, 0) > 0) DispatchMessageW(&msg);
    return 0;
}

static LRESULT ask(int k, HWND h) { return SendMessageW(theirs, WM_USER + k, (WPARAM)h, 0); }
static void show(const char *what)
{
    printf("%s: main %s %s, worker %s %s\n", what, name(GetFocus()), name(GetCapture()), name((HWND)ask(0, NULL)), name((HWND)ask(2, NULL)));
}

int main(void)
{
    WNDCLASSW w; HANDLE thread; HWND before; int k;
    setvbuf(stdout, NULL, _IONBF, 0);
    ids[0] = GetCurrentThreadId();
    ZeroMemory(&w, sizeof w); w.lpfnWndProc = Proc; w.hInstance = GetModuleHandleW(NULL); w.lpszClassName = L"Attach"; RegisterClassW(&w);
    ready = CreateEventW(NULL, FALSE, FALSE, NULL);
    own = CreateWindowExW(0, L"Attach", L"", WS_POPUP | WS_VISIBLE, 0, 0, 50, 50, NULL, NULL, w.hInstance, NULL);
    SetFocus(own);
    thread = CreateThread(NULL, 0, worker, NULL, 0, NULL); WaitForSingleObject(ready, 5000);

    puts("apart"); show("start");
    SetLastError(0); before = SetFocus(theirs); printf("focus theirs %s %lu\n", name(before), GetLastError()); show("after");
    SetLastError(0); before = SetCapture(theirs); printf("capture theirs %s %lu\n", name(before), GetLastError()); show("after");

    puts("errors");
    SetLastError(0); k = AttachThreadInput(ids[0], ids[0], TRUE); printf("self %d %lu\n", k, GetLastError());
    SetLastError(0); k = AttachThreadInput(ids[0], 0x7654321, TRUE); printf("nobody %d %lu\n", k, GetLastError());
    SetLastError(0); k = AttachThreadInput(ids[0], ids[1], FALSE); printf("not attached %d %lu\n", k, GetLastError());

    puts("attached"); told = TRUE;
    k = AttachThreadInput(ids[0], ids[1], TRUE); printf("attach %d\n", k); show("shared");
    before = SetFocus(own); printf("focus own %s\n", name(before)); show("after");
    before = SetFocus(theirs); printf("focus theirs %s\n", name(before)); show("after");
    before = SetFocus(edit); printf("focus edit %s\n", name(before)); show("after");
    before = SetCapture(own); printf("capture own %s\n", name(before)); show("after");
    before = SetCapture(theirs); printf("capture theirs %s\n", name(before)); show("after");
    ReleaseCapture(); show("released");
    ask(5, (HWND)0x80); printf("key %d %d\n", GetKeyState(VK_F9) < 0, (int)ask(6, NULL)); ask(5, NULL);

    puts("again");
    k = AttachThreadInput(ids[0], ids[1], TRUE); printf("twice %d\n", k);
    k = AttachThreadInput(ids[0], ids[1], FALSE); printf("detach %d\n", k); show("once");
    SetLastError(0); k = AttachThreadInput(ids[0], ids[1], FALSE); printf("detach %d %lu\n", k, GetLastError()); show("apart");
    SetLastError(0); k = AttachThreadInput(ids[0], ids[1], FALSE); printf("detach %d %lu\n", k, GetLastError());
    ask(5, (HWND)0x80); printf("key %d %d\n", GetKeyState(VK_F9) < 0, (int)ask(6, NULL));
    puts("the other way");
    SetFocus(own); show("apart");
    k = AttachThreadInput(ids[1], ids[0], TRUE); printf("attach %d\n", k); show("shared");
    before = SetFocus(edit); printf("focus edit %s\n", name(before)); show("after");
    k = AttachThreadInput(ids[1], ids[0], FALSE); printf("detach %d\n", k); show("apart");
    k = AttachThreadInput(ids[0], ids[1], TRUE); printf("attach %d\n", k); show("shared");
    told = FALSE;
    PostThreadMessageW(ids[1], WM_QUIT, 0, 0); WaitForSingleObject(thread, 5000);
    SetLastError(0); k = AttachThreadInput(ids[0], ids[1], FALSE); printf("ended %d %lu\n", k, GetLastError());
    before = SetFocus(own); printf("focus own %s\n", name(before)); printf("main %s\n", name(GetFocus()));
    puts("ATTACH-END");
    return 0;
}
