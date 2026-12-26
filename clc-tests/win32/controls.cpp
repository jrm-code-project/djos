// An ordinary window with child controls made by CreateWindowExW (DJOS D156): a label, an edit field subclassed
// with SetWindowLongPtrW and CallWindowProcW, a check box, a list box and two buttons, with IsDialogMessageW in the
// message loop for Tab, Enter and mnemonics.  DJOS's CLC-QEMU test win32-controls (clc/clc-programs-win32-controls.lisp) runs
// it, clicks and types at it, and checks what it prints.  build.bat makes controls.exe.
#include <windows.h>
#include <stdio.h>
#include <wctype.h>

enum { ID_NAME = 10, ID_LOUD = 11, ID_GO = 12, ID_LIST = 13, ID_HIDE = 14, ID_LABEL = 15 };

static WNDPROC edit_proc;
static int typed;
static HWND go;

static void say(const char *format, ...) {
    char line[512];
    va_list arguments;
    va_start(arguments, format);
    int n = vsnprintf(line, sizeof line, format, arguments);
    va_end(arguments);
    DWORD written;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), line, n, &written, nullptr);
}

// The edit field's subclass: '!' is swallowed, and with Loud checked, letters are upper-cased on their way in.
static LRESULT CALLBACK shouting_edit(HWND edit, UINT message, WPARAM wparam, LPARAM lparam) {
    if (message == WM_CHAR) {
        typed++;
        if (wparam == L'!') return 0;
        if (IsDlgButtonChecked(GetParent(edit), ID_LOUD)) wparam = towupper((wint_t)wparam);
    }
    return CallWindowProcW(edit_proc, edit, message, wparam, lparam);
}

static LRESULT CALLBACK window_proc(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_CREATE: {
        HINSTANCE instance = ((CREATESTRUCTW *)lparam)->hInstance;
        CreateWindowExW(0, L"STATIC", L"&Name:", WS_CHILD | WS_VISIBLE, 10, 12, 60, 20, window, (HMENU)ID_LABEL, instance, nullptr);
        HWND edit = CreateWindowExW(WS_EX_CLIENTEDGE, L"EDIT", L"", WS_CHILD | WS_VISIBLE | WS_TABSTOP | ES_AUTOHSCROLL,
                                    80, 10, 200, 24, window, (HMENU)ID_NAME, instance, nullptr);
        CreateWindowExW(0, L"BUTTON", L"&Loud", WS_CHILD | WS_VISIBLE | WS_TABSTOP | BS_AUTOCHECKBOX, 80, 44, 100, 20, window,
                        (HMENU)ID_LOUD, instance, nullptr);
        HWND list = CreateWindowExW(0, L"LISTBOX", nullptr, WS_CHILD | WS_VISIBLE | WS_TABSTOP | WS_BORDER | LBS_NOTIFY,
                                    80, 74, 200, 70, window, (HMENU)ID_LIST, instance, nullptr);
        CreateWindowExW(0, L"BUTTON", L"&Hide list", WS_CHILD | WS_VISIBLE | WS_TABSTOP, 80, 154, 100, 28, window,
                        (HMENU)ID_HIDE, instance, nullptr);
        go = CreateWindowExW(0, L"BUTTON", L"&Go", WS_CHILD | WS_VISIBLE | WS_TABSTOP | BS_DEFPUSHBUTTON, 190, 154, 90, 28,
                             window, (HMENU)ID_GO, instance, nullptr);
        static const wchar_t *const colours[] = {L"red", L"green", L"blue"};
        for (const wchar_t *colour : colours) SendMessageW(list, LB_ADDSTRING, 0, (LPARAM)colour);
        edit_proc = (WNDPROC)SetWindowLongPtrW(edit, GWLP_WNDPROC, (LONG_PTR)shouting_edit);
        SetFocus(edit);
        say("CREATED %d %d %d %d %d\n", GetDlgCtrlID(edit), (int)GetWindowLongPtrW(go, GWLP_ID), GetParent(edit) == window,
            edit_proc != nullptr && edit_proc != shouting_edit, (WNDPROC)GetWindowLongPtrW(edit, GWLP_WNDPROC) == shouting_edit);
        return 0;
    }
    case WM_COMMAND:
        switch (LOWORD(wparam)) {
        case ID_LIST:
            if (HIWORD(wparam) == LBN_SELCHANGE) say("PICKED %d\n", (int)SendMessageW((HWND)lparam, LB_GETCURSEL, 0, 0));
            return 0;
        case ID_HIDE:
            ShowWindow(GetDlgItem(window, ID_LIST), SW_HIDE);
            say("HIDDEN %d\n", IsWindowVisible(GetDlgItem(window, ID_LIST)));
            return 0;
        case ID_GO: {
            wchar_t name[64];
            RECT r;
            GetWindowTextW(GetDlgItem(window, ID_NAME), name, 64);
            GetClientRect(go, &r);
            say("GO %ls typed %d loud %d go %ldx%ld\n", name, typed, IsDlgButtonChecked(window, ID_LOUD), r.right, r.bottom);
            DestroyWindow(window);
            return 0;
        }
        }
        break;
    case WM_PAINT: {
        PAINTSTRUCT ps;
        BeginPaint(window, &ps);
        EndPaint(window, &ps);
        return 0;
    }
    case WM_DESTROY:
        say("DESTROYED %d\n", IsWindow(go));
        PostQuitMessage(0);
        return 0;
    }
    return DefWindowProcW(window, message, wparam, lparam);
}

int WINAPI wWinMain(HINSTANCE instance, HINSTANCE, PWSTR, int show) {
    WNDCLASSEXW wc = {sizeof wc};
    wc.lpfnWndProc = window_proc;
    wc.hInstance = instance;
    wc.hbrBackground = (HBRUSH)(COLOR_BTNFACE + 1);
    wc.lpszClassName = L"DjosControls";
    RegisterClassExW(&wc);
    HWND window = CreateWindowExW(0, L"DjosControls", L"Controls", WS_OVERLAPPEDWINDOW | WS_VISIBLE, CW_USEDEFAULT, CW_USEDEFAULT,
                                  320, 240, nullptr, nullptr, instance, nullptr);
    MSG msg;
    while (GetMessageW(&msg, nullptr, 0, 0) > 0)
        if (!IsDialogMessageW(window, &msg)) {
            TranslateMessage(&msg);
            DispatchMessageW(&msg);
        }
    say("CHILD GONE %d\n", IsWindow(go));
    return 0;
}
