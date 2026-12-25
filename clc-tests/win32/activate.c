/* activate.c: what a program's top-level windows hear when another of them becomes active: WM_NCACTIVATE and WM_ACTIVATE,
   with the other window, and WM_KILLFOCUS and WM_SETFOCUS, each with the active window and the focus at that time.
   Prints one line for each step; DJOS must print what Windows 11 does.

   cl:   cl /nologo /W4 /O2 /MT activate.c /link user32.lib gdi32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>

static HWND a, b, c, owned, edit, dialog, button, refocus;
static char heard[4000];
static WNDPROC edits;
static int refuse, gone;

static const char *name(HWND h)
{
    return h == NULL ? "none" : h == a ? "a" : h == b ? "b" : h == c ? "c" : h == owned ? "owned" : h == edit ? "edit"
        : h == dialog ? "dialog" : h == button ? "button" : "other";
}

static void hear(HWND h, UINT m, WPARAM w, LPARAM l)
{
    size_t n = strlen(heard);
    char what[60];
    if (m == WM_NCACTIVATE) sprintf_s(what, sizeof what, "frame%d", (int)w);
    else if (m == WM_ACTIVATE) sprintf_s(what, sizeof what, "active%d(%s)", LOWORD(w), name((HWND)l));
    else if (m == WM_SETFOCUS) sprintf_s(what, sizeof what, "focus(%s)", name((HWND)w));
    else if (m == WM_KILLFOCUS) sprintf_s(what, sizeof what, "unfocus(%s)", name((HWND)w));
    else return;
    sprintf_s(heard + n, sizeof heard - n, "\n  %s %s: %s %s", name(h), what, name(GetActiveWindow()), name(GetFocus()));
}

static LRESULT CALLBACK EditProc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    hear(h, m, w, l);
    return CallWindowProcW(edits, h, m, w, l);
}

static LRESULT CALLBACK Proc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    hear(h, m, w, l);
    if (m == WM_NCACTIVATE && w == 0 && refuse) return FALSE;
    if (m == WM_ACTIVATE && LOWORD(w) != WA_INACTIVE && refocus != NULL) { SetFocus(refocus); return 0; }
    if (m == WM_DESTROY) gone++;
    return DefWindowProcW(h, m, w, l);
}

static INT_PTR CALLBACK DialogProc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    if (m == WM_INITDIALOG) { dialog = h; button = GetDlgItem(h, 5); PostMessageW(h, WM_APP, 0, 0); return TRUE; }
    if (m == WM_APP) { EndDialog(h, 7); return TRUE; }
    hear(h, m, w, l);
    return FALSE;
}

/* A modal dialog over PARENT with one button, which ends by itself. */
static void modal(HWND parent)
{
    static const __declspec(align(4)) WORD t[] = {
        0, 0x9080, 0, 0, 1, 20, 20, 80, 40, 0, 0, 0,                     /* WS_POPUP | WS_VISIBLE | DS_MODALFRAME; one item */
        0, 0x5001, 0, 0, 10, 10, 40, 14, 5, 0xFFFF, 0x80, 'O', 0, 0, 0 };
    printf("result %d\n", (int)DialogBoxIndirectParamW(GetModuleHandleW(NULL), (LPCDLGTEMPLATEW)t, parent, DialogProc, 0));
    dialog = button = NULL;
}

static void step(const char *what)
{
    MSG msg; int quiet = 0;
    while (quiet < 3) {
        if (PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE)) { DispatchMessageW(&msg); quiet = 0; }
        else { Sleep(10); quiet++; }
    }
    printf("%s: active %s focus %s%s\n", what, name(GetActiveWindow()), name(GetFocus()), heard);
    heard[0] = 0;
}

static HWND make(const WCHAR *klass, DWORD style, int x, int y, int w, int h, HWND parent)
{
    return CreateWindowExW(0, klass, L"", style, x, y, w, h, parent, NULL, GetModuleHandleW(NULL), NULL);
}

/* Two windows with captions for DJOS's test to click on. */
static int clicked(void)
{
    MSG msg;
    a = make(L"Activate", WS_OVERLAPPEDWINDOW | WS_VISIBLE, 60, 80, 200, 100, NULL);
    b = make(L"Activate", WS_OVERLAPPEDWINDOW | WS_VISIBLE, 300, 80, 200, 100, NULL);
    step("two"); SetWindowTextW(a, L"click");
    while (GetActiveWindow() != a)
        if (PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE)) DispatchMessageW(&msg); else Sleep(10);
    step("clicked");
    DestroyWindow(a); DestroyWindow(b);
    return 0;
}

int main(int argc, char **argv)
{
    WNDCLASSW w; HWND before;
    setvbuf(stdout, NULL, _IONBF, 0);
    ZeroMemory(&w, sizeof w); w.lpfnWndProc = Proc; w.hInstance = GetModuleHandleW(NULL); w.lpszClassName = L"Activate";
    w.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1); RegisterClassW(&w);
    if (argc > 1) return (void)argv, clicked();
    a = make(L"Activate", WS_POPUP, 100, 100, 200, 160, NULL);
    b = make(L"Activate", WS_POPUP, 120, 120, 200, 160, NULL);
    c = make(L"Activate", WS_POPUP, 140, 140, 200, 160, NULL);
    edit = make(L"EDIT", WS_CHILD | WS_VISIBLE, 10, 10, 50, 20, b);
    edits = (WNDPROC)SetWindowLongPtrW(edit, GWLP_WNDPROC, (LONG_PTR)EditProc);
    ShowWindow(a, SW_SHOW); step("start");
    heard[0] = 0;
    puts("ACTIVATE");
    ShowWindow(b, SW_SHOW); step("b shown");
    ShowWindow(c, SW_SHOW); step("c shown");
    before = SetActiveWindow(a); printf("was %s\n", name(before)); step("a active");
    SetActiveWindow(a); step("a again");
    SetFocus(b); step("focus b");
    SetFocus(edit); step("focus edit");
    SetFocus(c); step("focus c");
    SetFocus(edit); step("focus edit from c");
    BringWindowToTop(a); step("a to the top");
    SetForegroundWindow(b); step("b foreground");
    SetWindowPos(c, HWND_TOP, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE); step("c by SetWindowPos");
    SetWindowPos(a, HWND_TOP, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE | SWP_NOACTIVATE); step("a on top only");
    refocus = edit; SetActiveWindow(b); step("b, which moves the focus"); refocus = NULL;
    refuse = 1; before = SetActiveWindow(a); printf("was %s\n", name(before)); step("b refuses"); refuse = 0;
    SetActiveWindow(b); SetActiveWindow(a); step("b and a");
    ShowWindow(a, SW_HIDE); step("a hidden");
    ShowWindow(a, SW_SHOWNA); step("a shown inactive");
    ShowWindow(a, SW_SHOW); step("a shown again");
    owned = make(L"Activate", WS_POPUP | WS_VISIBLE, 160, 160, 100, 80, a); step("owned made");
    SetActiveWindow(a); step("owner active");
    SetActiveWindow(owned); step("owned active");
    EnableWindow(a, FALSE); step("owner disabled");
    EnableWindow(a, TRUE); DestroyWindow(owned); owned = NULL; step("owned gone");
    SetFocus(edit); step("focus edit again");
    modal(b); step("dialog over b");
    SetActiveWindow(c); step("c active");
    DestroyWindow(c); c = NULL; step("c gone");
    SetActiveWindow(b); step("b active");
    DestroyWindow(a); a = NULL; step("a gone");
    DestroyWindow(b); b = NULL; edit = NULL; step("b gone");
    printf("ACTIVATE-END %d\n", gone);
    return 0;
}
