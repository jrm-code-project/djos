// Child windows of a registered class (DJOS D157): a main window with two panels of the class DjosPanel, the
// first holding a smaller panel and the second a BUTTON.  Clicks and keys reach the panel under the pointer and the
// one with the focus; the button moves the first panel, whose child moves with it; Escape destroys everything,
// children after their parent.  DJOS's CLC-QEMU test win32-child-windows (clc/clc-programs-win32-controls.lisp) runs it,
// clicks and types at it, and checks what it prints.  build.bat makes children.exe.
#include <windows.h>
#include <stdio.h>

enum { ID_LEFT = 21, ID_RIGHT = 22, ID_INNER = 23, ID_PRESS = 24 };

static HWND main_window, left, right, inner;
static bool painted[32];

static void say(const char *format, ...) {
    char line[512];
    va_list arguments;
    va_start(arguments, format);
    int n = vsnprintf(line, sizeof line, format, arguments);
    va_end(arguments);
    DWORD written;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), line, n, &written, nullptr);
}

// Where WINDOW's corner is in its parent's client coordinates.
static POINT position(HWND window) {
    RECT r;
    GetWindowRect(window, &r);
    POINT p = {r.left, r.top};
    ScreenToClient(GetParent(window), &p);
    return p;
}

static BOOL CALLBACK count_child(HWND, LPARAM count) {
    ++*(int *)count;
    return TRUE;
}

static LRESULT CALLBACK panel_proc(HWND panel, UINT message, WPARAM wparam, LPARAM lparam) {
    int id = GetDlgCtrlID(panel);
    switch (message) {
    case WM_CREATE:
        if (id == ID_RIGHT)
            CreateWindowExW(0, L"BUTTON", L"&Press", WS_CHILD | WS_VISIBLE | BS_PUSHBUTTON, 10, 10, 100, 28, panel,
                            (HMENU)ID_PRESS, nullptr, nullptr);
        return 0;
    case WM_PAINT: {
        PAINTSTRUCT ps;
        BeginPaint(panel, &ps);
        EndPaint(panel, &ps);
        if (!painted[id]) {
            painted[id] = true;
            say("PAINTED %d\n", id);
        }
        return 0;
    }
    case WM_LBUTTONDOWN:
        say("CLICK %d %d %d\n", id, (short)LOWORD(lparam), (short)HIWORD(lparam));
        SetFocus(panel);
        return 0;
    case WM_SETFOCUS:
        say("FOCUS %d\n", id);
        return 0;
    case WM_KILLFOCUS:
        say("UNFOCUS %d\n", id);
        return 0;
    case WM_CHAR:
        say("CHAR %d %c focus %d\n", id, (char)wparam, GetFocus() == panel);
        return 0;
    case WM_KEYDOWN:
        if (wparam == VK_ESCAPE) DestroyWindow(main_window);
        return 0;
    case WM_COMMAND:
        if (LOWORD(wparam) == ID_PRESS) {
            say("PRESSED %d\n", id);
            MoveWindow(left, 10, 120, 140, 100, TRUE);
            POINT l = position(left), i = position(inner);
            say("MOVED %ld %ld INNER %ld %ld\n", l.x, l.y, i.x, i.y);
        }
        return 0;
    case WM_DESTROY:
        say("DESTROY %d %d\n", id, IsWindow(main_window));
        return 0;
    }
    return DefWindowProcW(panel, message, wparam, lparam);
}

static LRESULT CALLBACK main_proc(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_CREATE: {
        HINSTANCE instance = ((CREATESTRUCTW *)lparam)->hInstance;
        main_window = window;
        DWORD style = WS_CHILD | WS_VISIBLE | WS_BORDER;
        left = CreateWindowExW(0, L"DjosPanel", L"", style, 10, 10, 140, 100, window, (HMENU)ID_LEFT, instance, nullptr);
        right = CreateWindowExW(0, L"DjosPanel", L"", style, 160, 10, 140, 100, window, (HMENU)ID_RIGHT, instance, nullptr);
        inner = CreateWindowExW(0, L"DjosPanel", L"", style, 20, 20, 60, 40, left, (HMENU)ID_INNER, instance, nullptr);
        int children = 0;
        EnumChildWindows(window, count_child, (LPARAM)&children);
        POINT p = position(inner);
        say("CREATED %d %d %d %d %d %ld %ld %d\n", GetDlgCtrlID(inner), GetParent(inner) == left,
            GetDlgItem(window, ID_RIGHT) == right, IsChild(window, inner), GetAncestor(inner, GA_ROOT) == window,
            p.x, p.y, children);
        return 0;
    }
    case WM_PAINT: {
        PAINTSTRUCT ps;
        BeginPaint(window, &ps);
        EndPaint(window, &ps);
        if (!painted[0]) {
            painted[0] = true;
            say("PAINTED 0\n");
        }
        return 0;
    }
    case WM_DESTROY:
        say("DESTROY 0 %d\n", IsWindow(inner));
        PostQuitMessage(0);
        return 0;
    }
    return DefWindowProcW(window, message, wparam, lparam);
}

int WINAPI wWinMain(HINSTANCE instance, HINSTANCE, PWSTR, int) {
    WNDCLASSEXW wc = {sizeof wc};
    wc.lpfnWndProc = main_proc;
    wc.hInstance = instance;
    wc.hbrBackground = (HBRUSH)(COLOR_BTNFACE + 1);
    wc.lpszClassName = L"DjosChildren";
    RegisterClassExW(&wc);
    wc.lpfnWndProc = panel_proc;
    wc.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1);
    wc.lpszClassName = L"DjosPanel";
    RegisterClassExW(&wc);
    CreateWindowExW(0, L"DjosChildren", L"Children", WS_OVERLAPPEDWINDOW | WS_VISIBLE, CW_USEDEFAULT, CW_USEDEFAULT,
                    340, 280, nullptr, nullptr, instance, nullptr);
    MSG msg;
    while (GetMessageW(&msg, nullptr, 0, 0) > 0) {
        TranslateMessage(&msg);
        DispatchMessageW(&msg);
    }
    say("GONE %d %d\n", IsWindow(left), IsWindow(inner));
    return 0;
}
