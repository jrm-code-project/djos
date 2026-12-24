/* title.c: SetWindowText, GetWindowText and GetWindowTextLength go through a window's own procedure as WM_SETTEXT,
   WM_GETTEXT and WM_GETTEXTLENGTH, and DefWindowProc does the work.  Prints one line for each case; DJOS must print
   what Windows does.

   cl:   cl /nologo /W4 /O2 /MT title.c /link /MANIFEST:EMBED /MANIFESTINPUT:codepage.manifest user32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>

enum { ALL, SWALLOW, REFUSE, INVENT } mode = ALL;
static WNDPROC before;

static void see(const char *who, UINT message)
{
    if (message == WM_SETTEXT) printf("  %s settext\n", who);
    if (message == WM_GETTEXT) printf("  %s gettext\n", who);
    if (message == WM_GETTEXTLENGTH) printf("  %s gettextlength\n", who);
}

static LRESULT CALLBACK Wide(HWND h, UINT m, WPARAM w, LPARAM l)
{
    see("wide", m);
    if (m == WM_SETTEXT && mode == SWALLOW) return 7;
    if (m == WM_SETTEXT && mode == REFUSE) return 0;
    if (m == WM_GETTEXT && mode == INVENT) { lstrcpynW((WCHAR *)l, L"invented", (int)w); return lstrlenW((WCHAR *)l); }
    if (m == WM_GETTEXTLENGTH && mode == INVENT) return 8;
    return DefWindowProcW(h, m, w, l);
}

static LRESULT CALLBACK Narrow(HWND h, UINT m, WPARAM w, LPARAM l) { see("narrow", m); return DefWindowProcA(h, m, w, l); }
static LRESULT CALLBACK Sub(HWND h, UINT m, WPARAM w, LPARAM l) { see("sub", m); return CallWindowProcW(before, h, m, w, l); }

static INT_PTR CALLBACK DialogA(HWND h, UINT m, WPARAM w, LPARAM l)
{
    (void)h; (void)w; see("dialog A", m);
    if (m == WM_SETTEXT) printf("  bytes %02x %02x\n", ((unsigned char *)l)[0], ((unsigned char *)l)[1]);
    return FALSE;
}

static INT_PTR CALLBACK DialogW(HWND h, UINT m, WPARAM w, LPARAM l)
{
    (void)h; (void)w; see("dialog W", m);
    if (m == WM_SETTEXT) printf("  unit %04x\n", ((WCHAR *)l)[0]);
    return FALSE;
}

static struct { DLGTEMPLATE t; WORD menu, klass, title; } template = { { WS_POPUP | WS_CAPTION, 0, 0, 0, 0, 100, 50 }, 0, 0, 0 };

static void get(HWND h)
{
    WCHAR t[40]; int n, k;
    memset(t, 0, sizeof t);
    n = GetWindowTextW(h, t, 40);
    printf("got %d:", n);
    for (k = 0; t[k]; k++) printf(" %04x", t[k]);
    puts("");
}

static DWORD WINAPI other(LPVOID p)      /* another thread of the program: the message goes to the window's thread */
{
    printf("other set %d\n", SetWindowTextW((HWND)p, L"from there"));
    return 0;
}

int main(void)
{
    WNDCLASSA a; WNDCLASSW w; HWND wide, narrow, edit, dialog; WCHAR t[8]; char c[40]; int n; HANDLE thread; MSG msg;
    HINSTANCE instance = GetModuleHandleW(NULL);
    setvbuf(stdout, NULL, _IONBF, 0);
    ZeroMemory(&a, sizeof a); a.lpfnWndProc = Narrow; a.hInstance = instance; a.lpszClassName = "TNarrow"; RegisterClassA(&a);
    ZeroMemory(&w, sizeof w); w.lpfnWndProc = Wide; w.hInstance = instance; w.lpszClassName = L"TWide"; RegisterClassW(&w);
    wide = CreateWindowExW(0, L"TWide", L"first", WS_OVERLAPPED, 0, 0, 300, 200, NULL, NULL, instance, NULL);
    narrow = CreateWindowExA(0, "TNarrow", "first", WS_OVERLAPPED, 0, 0, 300, 200, NULL, NULL, instance, NULL);
    edit = CreateWindowExW(0, L"EDIT", L"first", WS_CHILD, 0, 0, 200, 20, wide, (HMENU)5, instance, NULL);
    puts("wide"); get(wide);
    n = SetWindowTextW(wide, L"\xE9\x4E2D"); printf("set %d\n", n); get(wide);
    n = SetWindowTextA(wide, "\xC3\xA9"); printf("set A %d\n", n); get(wide);
    printf("length %d\n", GetWindowTextLengthW(wide));
    n = GetWindowTextA(wide, c, 40); printf("got A %d %02x %02x\n", n, (unsigned char)c[0], (unsigned char)c[1]);
    n = SetWindowTextW(wide, NULL); printf("set NULL %d\n", n); get(wide);
    printf("length %d\n", GetWindowTextLengthW(wide));
    SetWindowTextW(wide, L"0123456789");
    n = GetWindowTextW(wide, t, 8); printf("short %d %d\n", n, lstrlenW(t));
    t[0] = 'x'; n = GetWindowTextW(wide, t, 0); printf("none %d %x\n", n, t[0]);
    puts("sent");
    n = (int)SendMessageW(wide, WM_SETTEXT, 0, (LPARAM)L"sent"); printf("set %d\n", n);
    n = (int)SendMessageW(wide, WM_GETTEXTLENGTH, 0, 0); printf("length %d\n", n);
    n = (int)SendMessageW(wide, WM_GETTEXT, 8, (LPARAM)t); printf("got %d %d\n", n, lstrcmpW(t, L"sent"));
    puts("default");
    n = (int)DefWindowProcW(wide, WM_SETTEXT, 0, (LPARAM)L"direct"); printf("set %d\n", n); get(wide);
    n = (int)DefWindowProcA(wide, WM_GETTEXTLENGTH, 0, 0); printf("length %d\n", n);
    puts("swallow"); mode = SWALLOW;
    n = SetWindowTextW(wide, L"lost"); printf("set %d\n", n); get(wide);
    puts("refuse"); mode = REFUSE;
    n = SetWindowTextW(wide, L"lost"); printf("set %d\n", n);
    puts("invent"); mode = INVENT; get(wide); printf("length %d\n", GetWindowTextLengthW(wide)); mode = ALL; get(wide);
    puts("narrow"); get(narrow);
    n = SetWindowTextA(narrow, "abc"); printf("set %d\n", n); get(narrow);
    puts("edit");
    before = (WNDPROC)SetWindowLongPtrW(edit, GWLP_WNDPROC, (LONG_PTR)Sub);
    n = SetWindowTextW(edit, L"field"); printf("set %d\n", n); get(edit);
    printf("length %d\n", GetWindowTextLengthW(edit));
    puts("dialog item");
    n = SetDlgItemTextW(wide, 5, L"item"); printf("set %d\n", n);
    n = (int)GetDlgItemTextW(wide, 5, t, 8); printf("got %d %d\n", n, lstrcmpW(t, L"item"));
    puts("dialogs");
    dialog = CreateDialogIndirectParamA(instance, &template.t, NULL, DialogA, 0);
    printf("unicode %d\n", IsWindowUnicode(dialog));
    n = SetWindowTextA(dialog, "\xC3\xA9"); printf("set %d\n", n); get(dialog);
    n = (int)SendMessageA(dialog, WM_GETTEXT, 40, (LPARAM)c); printf("sent %d %02x\n", n, (unsigned char)c[0]);
    DestroyWindow(dialog);
    dialog = CreateDialogIndirectParamW(instance, &template.t, NULL, DialogW, 0);
    printf("unicode %d\n", IsWindowUnicode(dialog));
    n = SetWindowTextA(dialog, "\xC3\xA9"); printf("set %d\n", n); get(dialog);
    before = (WNDPROC)SetWindowLongPtrW(dialog, GWLP_WNDPROC, (LONG_PTR)Sub);
    n = SetWindowTextW(dialog, L"\xE9"); printf("set %d\n", n);
    DestroyWindow(dialog);
    puts("thread");
    thread = CreateThread(NULL, 0, other, wide, 0, NULL);
    while (WaitForSingleObject(thread, 10) == WAIT_TIMEOUT)
        while (PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE)) DispatchMessageW(&msg);
    CloseHandle(thread); get(wide);
    SetLastError(0); n = SetWindowTextW((HWND)(LONG_PTR)0x7654, L"x"); printf("nobody %d %lu\n", n, GetLastError());
    DestroyWindow(narrow); DestroyWindow(wide);
    puts("TITLE-END");
    return 0;
}
