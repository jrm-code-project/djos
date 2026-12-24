/* othertext.c: the text of another program's window and control, and changing a control's ID.  The program starts
   itself as "othertext child", whose window and edit control report the text messages they get.  Prints one line for
   each case; DJOS must print what Windows does.

   cl:   cl /nologo /W4 /O2 /MT othertext.c /link /MANIFEST:EMBED /MANIFESTINPUT:codepage.manifest user32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>
#include <string.h>

static WNDPROC before;
static int invent, noisy;

static void see(const char *who, UINT m)
{
    if (m == WM_SETTEXT) printf("  %s settext\n", who);
    if (m == WM_GETTEXT) printf("  %s gettext\n", who);
    if (m == WM_GETTEXTLENGTH) printf("  %s gettextlength\n", who);
}

static LRESULT CALLBACK Proc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    see("window", m);
    if (m == WM_GETTEXT && invent && w > 8) { lstrcpyW((WCHAR *)l, L"invented"); return 8; }
    if (m == WM_USER) { invent = (int)w; return 1; }
    if (m == WM_COMMAND) { if (noisy) printf("  command %d %d\n", LOWORD(w), HIWORD(w)); return 0; }
    if (m == WM_CLOSE) { PostQuitMessage(0); return 0; }
    return DefWindowProcW(h, m, w, l);
}

static LRESULT CALLBACK Sub(HWND h, UINT m, WPARAM w, LPARAM l)
{
    see("edit", m);
    return CallWindowProcW(before, h, m, w, l);
}

static void wide(const char *what, LRESULT n, const WCHAR *s)
{
    printf("%s %d:", what, (int)n);
    while (*s) printf(" %04x", *s++);
    puts("");
}

static void get(HWND h)
{
    WCHAR b[40] = L"";
    char c[40] = "", *s;
    LRESULT n = GetWindowTextW(h, b, 40);
    wide("get", n, b);
    printf("length %d\n", GetWindowTextLengthW(h));
    b[0] = 0; n = SendMessageW(h, WM_GETTEXT, 40, (LPARAM)b); wide("sent get", n, b);
    n = SendMessageA(h, WM_GETTEXT, 40, (LPARAM)c); printf("sent get A %d", (int)n); for (s = c; *s; s++) printf(" %02x", (unsigned char)*s); puts("");
    memset(b, 0, sizeof b); n = SendMessageW(h, WM_GETTEXT, 3, (LPARAM)b); wide("short", n, b);
    printf("sent length %d\n", (int)SendMessageW(h, WM_GETTEXTLENGTH, 0, 0));
}

static HWND make(HINSTANCE instance, const WCHAR *title, HWND *edit)
{
    WNDCLASSW w;
    HWND h;
    ZeroMemory(&w, sizeof w); w.lpfnWndProc = Proc; w.hInstance = instance; w.lpszClassName = title; RegisterClassW(&w);
    h = CreateWindowExW(0, title, L"first", WS_POPUP, 0, 0, 200, 100, NULL, NULL, instance, NULL);
    *edit = CreateWindowExW(0, L"EDIT", L"typed", WS_CHILD | WS_VISIBLE, 0, 0, 100, 20, h, (HMENU)5, instance, NULL);
    return h;
}

static int child(HINSTANCE instance)
{
    MSG msg;
    HWND edit, h = make(instance, L"OtherText", &edit);
    HANDLE ready = OpenEventW(EVENT_MODIFY_STATE, FALSE, L"OtherTextReady");
    before = (WNDPROC)SetWindowLongPtrW(edit, GWLP_WNDPROC, (LONG_PTR)Sub);
    (void)h; noisy = 1; SetEvent(ready);
    while (GetMessageW(&msg, NULL, 0, 0) > 0) DispatchMessageW(&msg);
    return 0;
}

int main(int argc, char **argv)
{
    HINSTANCE instance = GetModuleHandleW(NULL);
    STARTUPINFOW si = { sizeof si };
    PROCESS_INFORMATION pi;
    WCHAR path[MAX_PATH + 10], b[40];
    HANDLE ready;
    HWND h, edit;
    LONG_PTR old;
    (void)argv;
    setvbuf(stdout, NULL, _IONBF, 0);
    if (argc > 1) return child(instance);

    ready = CreateEventW(NULL, FALSE, FALSE, L"OtherTextReady");
    GetModuleFileNameW(NULL, path, MAX_PATH); lstrcatW(path, L" child");
    if (!CreateProcessW(NULL, path, NULL, NULL, TRUE, 0, NULL, NULL, &si, &pi)) { puts("no child"); return 1; }
    WaitForSingleObject(ready, 10000);
    h = FindWindowW(L"OtherText", NULL); edit = GetDlgItem(h, 5);
    printf("found %d %d\n", h != NULL, edit != NULL);

    puts("window"); get(h);
    printf("set %d\n", SetWindowTextW(h, L"\xE9\x4E2D")); get(h);
    printf("sent set %d\n", (int)SendMessageW(h, WM_SETTEXT, 0, (LPARAM)L"second")); get(h);
    printf("sent set A %d\n", (int)SendMessageA(h, WM_SETTEXT, 0, (LPARAM)"third")); get(h);
    puts("invented"); SendMessageW(h, WM_USER, 1, 0); get(h); SendMessageW(h, WM_USER, 0, 0);
    puts("edit"); get(edit);
    printf("set %d\n", SetWindowTextW(edit, L"changed")); get(edit);
    printf("sent set %d\n", (int)SendMessageW(edit, WM_SETTEXT, 0, (LPARAM)L"again")); get(edit);
    puts("item");
    b[0] = 0; wide("item", GetDlgItemTextW(h, 5, b, 40), b);
    printf("set item %d\n", SetDlgItemTextW(h, 5, L"item")); get(edit);
    SendMessageW(h, WM_CLOSE, 0, 0);
    printf("ended %lu\n", WaitForSingleObject(pi.hProcess, 10000));

    puts("id");
    h = make(instance, L"Mine", &edit);
    printf("id %d %d\n", GetDlgCtrlID(edit), (int)GetWindowLongPtrW(edit, GWLP_ID));
    SetLastError(0); old = SetWindowLongPtrW(edit, GWLP_ID, 77);
    printf("changed %d %lu\n", (int)old, GetLastError());
    printf("id %d %d\n", GetDlgCtrlID(edit), (int)GetWindowLongPtrW(edit, GWLP_ID));
    printf("item %d %d\n", GetDlgItem(h, 77) == edit, GetDlgItem(h, 5) == NULL);
    puts("notify"); noisy = 1; SendMessageW(edit, EM_REPLACESEL, 0, (LPARAM)L"x");
    old = SetWindowLongW(edit, GWL_ID, -3); printf("changed %d id %d\n", (int)old, GetDlgCtrlID(edit));
    printf("item %d\n", GetDlgItem(h, -3) == edit);
    old = SetWindowLongPtrA(edit, GWLP_ID, 8); printf("changed %d id %d\n", (int)old, GetDlgCtrlID(edit));
    puts("lines");
    edit = CreateWindowExW(0, L"EDIT", L"", WS_CHILD | ES_MULTILINE, 0, 30, 100, 40, h, (HMENU)6, instance, NULL);
    SetWindowTextW(edit, L"a"); puts("replace"); SendMessageW(edit, EM_REPLACESEL, 0, (LPARAM)L"b");
    puts("nothing"); SendMessageW(edit, EM_REPLACESEL, 0, (LPARAM)L"");
    DestroyWindow(h);
    puts("OTHERTEXT-END");
    return 0;
}
