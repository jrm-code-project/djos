/* codepage.c: narrow window text in UTF-8, the program's code page by its manifest, and controls whose procedure a
   program replaced by SetWindowLongPtrA or W.  Prints one line for each case; DJOS must print what Windows does.
   GDI is left out: on Windows it takes the system's code page, not the manifest's; DJOS's is UTF-8 for both.

   cl:   cl /nologo /W4 /O2 /MT codepage.c /link /MANIFEST:EMBED /MANIFESTINPUT:codepage.manifest user32.lib gdi32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>

#define MIXED "\xC3\xA9\xE4\xB8\xAD\xF0\x9F\x98\x80!"      /* e acute, U+4E2D, U+1F600, ! */
static const WCHAR mixed[] = { 0xE9, 0x4E2D, 0xD83D, 0xDE00, '!', 0 };

static WNDPROC before;
static int quiet = 1;

static void bytes(const char *what, const char *s, int n)
{
    printf("%s %d:", what, n);
    for (; *s; s++) printf(" %02x", (unsigned char)*s);
    puts("");
}

static void units(const char *what, const WCHAR *s, int n)
{
    printf("%s %d:", what, n);
    for (; *s; s++) printf(" %04x", *s);
    puts("");
}

/* What a procedure gets.  How WM_GETTEXT and its length reach a procedure of the other kind (buffer sizes, extra
   messages) is Windows' own business; only the results are compared. */
static void see(const char *who, int wide, UINT message, WPARAM wParam, LPARAM lParam)
{
    if (quiet) return;
    if (message == WM_CHAR) printf("  %s char %x\n", who, (unsigned)wParam);
    if (message == WM_SETTEXT && who[0] == 's') {
        printf("  %s", who);
        if (wide) units(" settext", (const WCHAR *)lParam, 0); else bytes(" settext", (const char *)lParam, 0);
    }
}

static LRESULT CALLBACK OwnA(HWND h, UINT m, WPARAM w, LPARAM l) { see("own A", 0, m, w, l); return DefWindowProcA(h, m, w, l); }
static LRESULT CALLBACK OwnW(HWND h, UINT m, WPARAM w, LPARAM l) { see("own W", 1, m, w, l); return DefWindowProcW(h, m, w, l); }
static LRESULT CALLBACK SubA(HWND h, UINT m, WPARAM w, LPARAM l) { see("sub A", 0, m, w, l); return CallWindowProcA(before, h, m, w, l); }
static LRESULT CALLBACK SubW(HWND h, UINT m, WPARAM w, LPARAM l) { see("sub W", 1, m, w, l); return CallWindowProcW(before, h, m, w, l); }

static void text(const char *what, HWND h)
{
    char a[40]; WCHAR w[40]; int n;
    printf("%s, unicode %d\n", what, IsWindowUnicode(h));
    n = (int)SendMessageA(h, WM_SETTEXT, 0, (LPARAM)MIXED); printf("WM_SETTEXT A %d\n", n);
    n = GetWindowTextW(h, w, 40);               units("GetWindowTextW", w, n);
    n = GetWindowTextA(h, a, 40);               bytes("GetWindowTextA", a, n);
    /* wide text for a narrow procedure: Windows gives as many bytes as there were characters, so only ASCII is whole */
    n = (int)SendMessageW(h, WM_SETTEXT, 0, (LPARAM)(IsWindowUnicode(h) ? mixed : L"plain")); printf("WM_SETTEXT W %d\n", n);
    n = (int)SendMessageA(h, WM_GETTEXT, 40, (LPARAM)a);    bytes("WM_GETTEXT A", a, n);
    n = (int)SendMessageW(h, WM_GETTEXT, 40, (LPARAM)w);    units("WM_GETTEXT W", w, n);
    quiet = 1; SetWindowTextA(h, MIXED); quiet = 0;
    printf("LENGTH A %d W %d\n", GetWindowTextLengthA(h), GetWindowTextLengthW(h));
    printf("WM_GETTEXTLENGTH A %d W %d\n", (int)SendMessageA(h, WM_GETTEXTLENGTH, 0, 0), (int)SendMessageW(h, WM_GETTEXTLENGTH, 0, 0));
}

static void typed(const char *what, HWND h, int show)
{
    WCHAR w[40]; int n;
    printf("%s\n", what);
    quiet = 1; SetWindowTextW(h, L""); quiet = 0;
    SendMessageW(h, WM_CHAR, 0xE9, 1);
    SendMessageW(h, WM_CHAR, 0x4E2D, 1);
    puts(" by A");
    SendMessageA(h, WM_CHAR, 'x', 1);
    SendMessageA(h, WM_CHAR, 0xC3, 1);
    SendMessageA(h, WM_CHAR, 0xA9, 1);
    if (show) { quiet = 1; n = GetWindowTextW(h, w, 40); units("typed", w, n); quiet = 0; }
}

static void posted(const char *what, HWND h)
{
    MSG msg;
    printf("%s\n", what);
    PostMessageW(h, WM_CHAR, 0x4E2D, 1);
    while (PeekMessageA(&msg, h, WM_CHAR, WM_CHAR, PM_REMOVE)) { printf(" got %x\n", (unsigned)msg.wParam); DispatchMessageA(&msg); }
    PostMessageW(h, WM_CHAR, 0xE9, 1);
    while (PeekMessageW(&msg, h, WM_CHAR, WM_CHAR, PM_REMOVE)) { printf(" got %x\n", (unsigned)msg.wParam); DispatchMessageW(&msg); }
}

static void procedures(const char *what, HWND h)
{
    ULONG_PTR a = GetClassLongPtrA(h, GCLP_WNDPROC), w = GetClassLongPtrW(h, GCLP_WNDPROC);
    printf("%s class A %s W %s\n", what, a >> 16 == 0xFFFF ? "handle" : a == (ULONG_PTR)OwnA || a == (ULONG_PTR)OwnW ? "own" : "address",
           w >> 16 == 0xFFFF ? "handle" : w == (ULONG_PTR)OwnA || w == (ULONG_PTR)OwnW ? "own" : "address");
    a = GetWindowLongPtrA(h, GWLP_WNDPROC); w = GetWindowLongPtrW(h, GWLP_WNDPROC);
    printf("%s window A %s W %s\n", what, a >> 16 == 0xFFFF ? "handle" : "address", w >> 16 == 0xFFFF ? "handle" : "address");
}

int main(void)
{
    WNDCLASSA a; WNDCLASSW w; HWND narrow, wide, edit, edita, list; char b[40]; int n;
    HINSTANCE instance = GetModuleHandleW(NULL);
    printf("ACP %u\n", GetACP());
    ZeroMemory(&a, sizeof a); a.lpfnWndProc = OwnA; a.hInstance = instance; a.lpszClassName = "OwnA"; RegisterClassA(&a);
    ZeroMemory(&w, sizeof w); w.lpfnWndProc = OwnW; w.hInstance = instance; w.lpszClassName = L"OwnW"; RegisterClassW(&w);
    narrow = CreateWindowExA(0, "OwnA", MIXED, WS_OVERLAPPED, 0, 0, 300, 200, NULL, NULL, instance, NULL);
    wide = CreateWindowExA(0, "OwnW", MIXED, WS_OVERLAPPED, 0, 0, 300, 200, NULL, NULL, instance, NULL);
    edit = CreateWindowExW(0, L"EDIT", L"", WS_CHILD, 0, 0, 200, 20, wide, NULL, instance, NULL);
    edita = CreateWindowExA(0, "EDIT", "", WS_CHILD, 0, 30, 200, 20, wide, NULL, instance, NULL);
    list = CreateWindowExA(0, "LISTBOX", "", WS_CHILD, 0, 60, 200, 60, wide, NULL, instance, NULL);
    procedures("OwnA", narrow); procedures("OwnW", wide); procedures("edit W", edit); procedures("edit A", edita);
    quiet = 0;
    text("own A", narrow); text("own W", wide); text("edit W", edit); text("edit A", edita);
    quiet = 1; SetWindowTextW(edit, mixed); quiet = 0;
    /* the sizes at which Windows leaves room for the NUL */
    for (n = 3; n <= 11; n++)
        if (n != 5 && n != 9 && n != 10) { memset(b, 0, sizeof b); SendMessageA(edit, WM_GETTEXT, n, (LPARAM)b); printf("size %d", n); bytes("", b, 0); }
    n = (int)SendMessageA(list, LB_ADDSTRING, 0, (LPARAM)MIXED); printf("LB_ADDSTRING %d\n", n);
    n = (int)SendMessageA(list, LB_GETTEXTLEN, 0, 0); printf("LB_GETTEXTLEN A %d W %d\n", n, (int)SendMessageW(list, LB_GETTEXTLEN, 0, 0));
    n = (int)SendMessageA(list, LB_GETTEXT, 0, (LPARAM)b); bytes("LB_GETTEXT", b, n);
    n = (int)SendMessageA(list, LB_FINDSTRINGEXACT, (WPARAM)-1, (LPARAM)MIXED); printf("LB_FINDSTRINGEXACT %d\n", n);

    typed("type own A", narrow, 0); typed("type own W", wide, 0); typed("type edit W", edit, 1);
    posted("post own A", narrow); posted("post own W", wide);

    before = (WNDPROC)SetWindowLongPtrA(edit, GWLP_WNDPROC, (LONG_PTR)SubA);
    printf("SUBCLASS edit by A, unicode %d\n", IsWindowUnicode(edit));
    procedures("edit sub A", edit);
    text("edit sub A", edit); typed("type edit sub A", edit, 1); posted("post edit sub A", edit);
    SetWindowLongPtrA(edit, GWLP_WNDPROC, (LONG_PTR)before);
    printf("RESTORED by A, unicode %d\n", IsWindowUnicode(edit));
    SetWindowLongPtrW(edit, GWLP_WNDPROC, GetClassLongPtrW(edit, GCLP_WNDPROC));
    printf("RESTORED by W, unicode %d\n", IsWindowUnicode(edit));
    ((WNDPROC)GetWindowLongPtrA(edita, GWLP_WNDPROC))(edita, WM_SETTEXT, 0, (LPARAM)MIXED);
    { WCHAR u[40]; n = GetWindowTextW(edita, u, 40); units("CALLED narrow", u, n); }
    ((WNDPROC)GetWindowLongPtrW(edit, GWLP_WNDPROC))(edit, WM_SETTEXT, 0, (LPARAM)mixed);
    { WCHAR u[40]; n = GetWindowTextW(edit, u, 40); units("CALLED wide", u, n); }
    before = (WNDPROC)SetWindowLongPtrW(edita, GWLP_WNDPROC, (LONG_PTR)SubW);
    printf("SUBCLASS edit by W, unicode %d\n", IsWindowUnicode(edita));
    SendMessageA(edita, WM_SETTEXT, 0, (LPARAM)MIXED); typed("type edit sub W", edita, 0); posted("post edit sub W", edita);
    quiet = 1;
    DestroyWindow(narrow); DestroyWindow(wide);
    puts("CODEPAGE-END");
    return 0;
}
