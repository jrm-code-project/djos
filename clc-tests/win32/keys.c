/* keys.c: what a program sees of the keyboard (D198): each key's and character's message as its loop gets it, an accelerator,
   and an edit control.  F2 gives the edit control the focus, Alt+F4 closes the window, and then it prints the edit's text
   and what its windows heard of the keyboard's coming and going (D200), each with GetFocus's answer then.
   With an argument its title is that, so that two can run at once.  Its loop looks with PM_NOREMOVE first, as MFC's does.

   cl:   rc /nologo keys.rc
         cl /nologo /W4 /O2 /MT keys.c keys.res /link user32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>
#include <string.h>

static HWND edit;
static const char *title = "keys";
static WNDPROC edits;
static char heard[600];                 /* what the windows heard of the keyboard's coming and going */

static void hear(HWND h, UINT m, WPARAM w)
{
    HWND focus = GetFocus();
    const char *what = m == WM_ACTIVATEAPP ? "app" : m == WM_NCACTIVATE ? "frame" : m == WM_ACTIVATE ? "active" : m == WM_SETFOCUS ? "focus"
        : m == WM_KILLFOCUS ? "unfocus" : NULL;
    size_t n = strlen(heard);
    if (what == NULL) return;
    if (m == WM_SETFOCUS || m == WM_KILLFOCUS) snprintf(heard + n, sizeof heard - n, " %s-%s", h == edit ? "edit" : "main", what);
    else snprintf(heard + n, sizeof heard - n, " %s%d", what, LOWORD(w) != 0);
    n = strlen(heard);
    snprintf(heard + n, sizeof heard - n, "/%s", focus == NULL ? "none" : focus == edit ? "edit" : "main");
}

static LRESULT CALLBACK EditProc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    hear(h, m, w);
    return CallWindowProcW(edits, h, m, w, l);
}

static LRESULT CALLBACK Proc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    hear(h, m, w);
    if (m == WM_KEYDOWN && w == VK_F2) { SetFocus(edit); return 0; }
    if (m == WM_COMMAND && l == 0) { printf("%s: command %d\n", title, LOWORD(w)); return 0; }
    if (m == WM_DESTROY) {
        char text[100];
        GetWindowTextA(edit, text, sizeof text);
        printf("%s: edit \"%s\"\n%s: heard%s\n", title, text, title, heard);
        PostQuitMessage(3);
        return 0;
    }
    return DefWindowProcW(h, m, w, l);
}

static void report(const MSG *msg)
{
    const char *what = msg->message == WM_KEYDOWN ? "down" : msg->message == WM_KEYUP ? "up" : msg->message == WM_CHAR ? "char"
        : msg->message == WM_SYSKEYDOWN ? "sysdown" : msg->message == WM_SYSKEYUP ? "sysup" : msg->message == WM_SYSCHAR ? "syschar" : NULL;
    if (what == NULL) return;
    printf("%s: %s %s %d scan %d%s%s\n", title, msg->hwnd == edit ? "edit" : "main", what, (int)msg->wParam,
           (int)(msg->lParam >> 16 & 0x1FF), GetKeyState(VK_SHIFT) < 0 ? " shift" : "", GetKeyState(VK_CONTROL) < 0 ? " ctrl" : "");
}

int main(int argc, char **argv)
{
    WNDCLASSW wc; MSG msg; HWND h; HACCEL table; wchar_t wide[40];
    int at = argc > 1 ? 330 : 0;
    if (argc > 1) title = argv[1];
    setvbuf(stdout, NULL, _IONBF, 0);
    MultiByteToWideChar(CP_ACP, 0, title, -1, wide, 40);
    ZeroMemory(&wc, sizeof wc);
    wc.lpfnWndProc = Proc; wc.hInstance = GetModuleHandleW(NULL); wc.lpszClassName = L"KeysWindow";
    wc.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1); wc.hCursor = LoadCursorW(NULL, (LPCWSTR)IDC_ARROW);
    RegisterClassW(&wc);
    h = CreateWindowExW(0, L"KeysWindow", wide, WS_OVERLAPPEDWINDOW | WS_VISIBLE, 20 + at, 40, 300, 160, NULL, NULL, wc.hInstance, NULL);
    edit = CreateWindowExW(0, L"EDIT", L"", WS_CHILD | WS_VISIBLE | WS_BORDER, 10, 10, 200, 24, h, (HMENU)5, wc.hInstance, NULL);
    edits = (WNDPROC)SetWindowLongPtrW(edit, GWLP_WNDPROC, (LONG_PTR)EditProc);
    table = LoadAcceleratorsW(wc.hInstance, L"KEYS");
    printf("%s: ready\n", title);
    for (;;) {
        PeekMessageW(&msg, NULL, 0, 0, PM_NOREMOVE);
        if (GetMessageW(&msg, NULL, 0, 0) <= 0) break;
        report(&msg);
        if (TranslateAcceleratorW(h, table, &msg)) continue;
        TranslateMessage(&msg);
        DispatchMessageW(&msg);
    }
    return (int)msg.wParam;
}
