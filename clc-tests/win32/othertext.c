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
    if (m == EM_GETSEL) printf("  %s getsel\n", who);
    if (m == EM_GETRECT) printf("  %s getrect\n", who);
    if (m == EM_GETLINE) printf("  %s getline\n", who);
    if (m == LB_GETITEMRECT) printf("  %s getitemrect\n", who);
    if (m == LB_GETSELITEMS) printf("  %s getselitems\n", who);
    if (m == LB_SETTABSTOPS) printf("  %s settabstops\n", who);
}

static LRESULT CALLBACK Proc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    see("window", m);
    if (m == WM_GETTEXT && invent && w > 8) { lstrcpyW((WCHAR *)l, L"invented"); return 8; }
    if (m == WM_COPYDATA) {
        const COPYDATASTRUCT *c = (const COPYDATASTRUCT *)l;
        printf("  copydata %d %d %d %.*s\n", w != 0, (int)c->dwData, (int)c->cbData, (int)c->cbData, c->lpData ? (const char *)c->lpData : "");
        return 9;
    }
    if (m == LB_GETITEMRECT) { SetRect((RECT *)l, 1, 2, 3, (int)w); return 4; }
    if (m == LB_GETSELITEMS) { int i; for (i = 0; i < (int)w; i++) ((int *)l)[i] = 10 * i; return w; }
    if (m == LB_SETTABSTOPS) { printf("  stops %d %d\n", ((int *)l)[0], ((int *)l)[1]); return 1; }
    if (m == EM_GETSEL) { *(DWORD *)w = 3; *(DWORD *)l = 70000; return 6; }
    if (m == EM_GETRECT) { SetRect((RECT *)l, 5, 6, 7, 8); return 0; }
    if (m == EM_GETLINE) { printf("  room %d\n", *(WORD *)l); lstrcpyW((WCHAR *)l, L"line"); return 4; }
    if (m == WM_USER) { invent = (int)w; return 1; }
    if (m == WM_COMMAND) { if (noisy) printf("  command %d %d\n", LOWORD(w), HIWORD(w)); return 0; }
    if (m == WM_CLOSE) { PostQuitMessage(0); return 0; }
    return DefWindowProcW(h, m, w, l);
}

static INT_PTR CALLBACK Dialog(HWND h, UINT m, WPARAM w, LPARAM l)
{
    (void)h; (void)l;
    if (m == WM_COMMAND) printf("  dialog command %d %d\n", LOWORD(w), HIWORD(w));
    if (m == WM_INITDIALOG) puts("  init");
    return FALSE;
}

#pragma pack(push, 2)
static struct { DLGTEMPLATE t; WORD menu, klass, title; DLGITEMTEMPLATE i; WORD atom[2]; WCHAR text[3]; WORD extra; } template =
    { { WS_POPUP | WS_CAPTION, 0, 1, 0, 0, 100, 50 }, 0, 0, 0, { WS_CHILD | WS_VISIBLE, 0, 1, 1, 50, 12, 21 }, { 0xFFFF, 0x81 }, L"ab", 0 };
#pragma pack(pop)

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
    HWND edit;
    HANDLE ready = OpenEventW(EVENT_MODIFY_STATE, FALSE, L"OtherTextReady");
    make(instance, L"OtherText", &edit);
    before = (WNDPROC)SetWindowLongPtrW(edit, GWLP_WNDPROC, (LONG_PTR)Sub);
    noisy = 1; SetEvent(ready);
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
    LRESULT n;
    DWORD from, to;
    RECT rect;
    int items[3];
    COPYDATASTRUCT data;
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
    puts("addresses");
    from = to = 99; n = SendMessageW(h, EM_GETSEL, (WPARAM)&from, (LPARAM)&to); printf("sel %d %lu %lu\n", (int)n, from, to);
    n = SendMessageW(h, EM_GETRECT, 0, (LPARAM)&rect); printf("rect %d %ld %ld\n", (int)n, rect.left, rect.bottom);
    memset(b, 0, sizeof b); *(WORD *)b = 20; n = SendMessageW(h, EM_GETLINE, 0, (LPARAM)b); wide("line", n, b);
    n = SendMessageW(h, LB_GETITEMRECT, 11, (LPARAM)&rect); printf("item rect %d %ld %ld\n", (int)n, rect.left, rect.bottom);
    n = SendMessageW(h, LB_GETSELITEMS, 3, (LPARAM)items); printf("items %d %d %d\n", (int)n, items[1], items[2]);
    n = SendMessageW(h, LB_SETTABSTOPS, 2, (LPARAM)items); printf("tab stops %d\n", (int)n);
    data.dwData = 17; data.cbData = 5; data.lpData = "bytes"; n = SendMessageW(h, WM_COPYDATA, (WPARAM)h, (LPARAM)&data); printf("copied %d\n", (int)n);
    data.cbData = 0; data.lpData = NULL; n = SendMessageW(h, WM_COPYDATA, (WPARAM)h, (LPARAM)&data); printf("copied %d\n", (int)n);
    from = to = 99; n = SendMessageW(edit, EM_GETSEL, (WPARAM)&from, (LPARAM)&to); printf("edit sel %d\n", from != 99 && to != 99);
    SendMessageW(h, WM_CLOSE, 0, 0);
    printf("ended %lu\n", WaitForSingleObject(pi.hProcess, 10000));

    puts("id");
    noisy = 1; h = make(instance, L"Mine", &edit); noisy = 0;
    puts("dialog"); CreateDialogIndirectParamW(instance, &template.t, NULL, Dialog, 0);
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
