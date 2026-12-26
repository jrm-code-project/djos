// Clipping, colors, adoption and the dialog manager across child windows (DJOS D158).  The main window
// (WS_CLIPCHILDREN) paints itself red; panel A (WS_EX_CONTROLPARENT, WS_CLIPSIBLINGS) paints green and writes "Hi"
// in blue with TextOut, and holds a label, an edit field and a check box whose WM_CTLCOLORSTATIC it answers with
// yellow; panel B, above A and overlapping it, paints blue.  Adopt makes B A's child with SetParent; Dialog runs a
// modal dialog from a template in memory whose first item is a panel of the program's own class and whose
// WM_CTLCOLORDLG answer is cyan.  IsDialogMessageW in the loop gives Tab, Space, Enter, Alt and Escape their dialog
// meanings across A's controls and the main window's buttons.  DJOS's CLC-QEMU test win32-family
// (clc/clc-programs-win32-controls.lisp) runs it, looks at the screen, clicks and types, and checks what it prints.
// build.bat makes family.exe.
#include <windows.h>
#include <stdio.h>

enum { ID_A = 41, ID_B = 42, ID_ADOPT = 43, ID_DIALOG = 44, ID_LABEL = 45, ID_EDIT = 46, ID_OK = 47, ID_PANE = 51 };

static HWND main_window, a, b;
static HINSTANCE instance;
static HBRUSH red, green, blue, yellow, magenta, cyan;
static bool painted[64];

static void say(const char *format, ...) {
    char line[512];
    va_list arguments;
    va_start(arguments, format);
    int n = vsnprintf(line, sizeof line, format, arguments);
    va_end(arguments);
    DWORD written;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), line, n, &written, nullptr);
}

static void painted_once(int id) {
    if (!painted[id]) {
        painted[id] = true;
        say("PAINTED %d\n", id);
    }
}

// Where WINDOW's corner is in its parent's client coordinates.
static POINT position(HWND window) {
    RECT r;
    GetWindowRect(window, &r);
    POINT p = {r.left, r.top};
    ScreenToClient(GetParent(window), &p);
    return p;
}

static LRESULT CALLBACK pane_proc(HWND pane, UINT message, WPARAM wparam, LPARAM lparam) {
    int id = GetDlgCtrlID(pane);
    switch (message) {
    case WM_CREATE:
        if (id == ID_A) {
            CreateWindowExW(0, L"STATIC", L"&Label", WS_CHILD | WS_VISIBLE, 10, 10, 60, 20, pane, (HMENU)ID_LABEL, instance, nullptr);
            CreateWindowExW(0, L"EDIT", L"", WS_CHILD | WS_VISIBLE | WS_TABSTOP | WS_BORDER, 80, 10, 100, 24, pane,
                            (HMENU)ID_EDIT, instance, nullptr);
            CreateWindowExW(0, L"BUTTON", L"&Ok", WS_CHILD | WS_VISIBLE | WS_TABSTOP | BS_AUTOCHECKBOX, 10, 40, 100, 20, pane,
                            (HMENU)ID_OK, instance, nullptr);
        }
        return 0;
    case WM_PAINT: {
        PAINTSTRUCT ps;
        HDC dc = BeginPaint(pane, &ps);
        RECT r;
        GetClientRect(pane, &r);
        FillRect(dc, &r, id == ID_A ? green : id == ID_B ? blue : magenta);
        if (id == ID_A) {
            SetTextColor(dc, RGB(0, 0, 255));
            SetBkMode(dc, TRANSPARENT);
            TextOutW(dc, 10, 80, L"Hi", 2);
        }
        EndPaint(pane, &ps);
        painted_once(id);
        return 0;
    }
    case WM_CTLCOLORSTATIC:
        SetTextColor((HDC)wparam, RGB(0, 0, 255));
        return (LRESULT)yellow;
    case WM_LBUTTONDOWN:
        say("CLICK %d %d %d\n", id, (short)LOWORD(lparam), (short)HIWORD(lparam));
        return 0;
    case WM_COMMAND:
        if (LOWORD(wparam) == ID_OK && HIWORD(wparam) == BN_CLICKED) say("OK %d\n", IsDlgButtonChecked(pane, ID_OK));
        return 0;
    }
    return DefWindowProcW(pane, message, wparam, lparam);
}

// A modal dialog: a panel of the program's class, and OK.
static INT_PTR CALLBACK dialog_proc(HWND dialog, UINT message, WPARAM wparam, LPARAM) {
    switch (message) {
    case WM_INITDIALOG:
        say("DIALOG INIT %d\n", GetDlgCtrlID(GetDlgItem(dialog, ID_PANE)));
        return TRUE;
    case WM_CTLCOLORDLG:
        return (INT_PTR)cyan;
    case WM_COMMAND:
        if (LOWORD(wparam) == IDOK || LOWORD(wparam) == IDCANCEL) EndDialog(dialog, LOWORD(wparam));
        return TRUE;
    }
    return FALSE;
}

static WORD template_words[256];

static const DLGTEMPLATE *dialog_template() {
    WORD *p = template_words;
    auto word = [&](WORD w) { *p++ = w; };
    auto dword = [&](DWORD d) { word(LOWORD(d)); word(HIWORD(d)); };
    auto text = [&](const wchar_t *s) { do word(*s); while (*s++); };
    auto align = [&] { if ((p - template_words) & 1) word(0); };
    dword(WS_POPUP | WS_CAPTION | WS_SYSMENU | DS_MODALFRAME); dword(0);
    word(2); word(0); word(0); word(125); word(80);
    word(0); word(0); text(L"Family");                       // no menu, the dialog class, the title
    align();
    dword(WS_CHILD | WS_VISIBLE); dword(0);
    word(10); word(10); word(60); word(30); word(ID_PANE);
    text(L"DjosPane"); word(0); word(0);                     // the program's class, no title, no data
    align();
    dword(WS_CHILD | WS_VISIBLE | WS_TABSTOP | BS_DEFPUSHBUTTON); dword(0);
    word(75); word(60); word(40); word(14); word(IDOK);
    word(0xFFFF); word(0x80); text(L"OK"); word(0);
    return (const DLGTEMPLATE *)template_words;
}

static LRESULT CALLBACK main_proc(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_CREATE: {
        main_window = window;
        a = CreateWindowExW(WS_EX_CONTROLPARENT, L"DjosPane", L"", WS_CHILD | WS_VISIBLE | WS_CLIPSIBLINGS, 10, 10, 200, 120,
                            window, (HMENU)ID_A, instance, nullptr);
        b = CreateWindowExW(0, L"DjosPane", L"", WS_CHILD | WS_VISIBLE | WS_CLIPSIBLINGS, 150, 60, 150, 100, window,
                            (HMENU)ID_B, instance, nullptr);
        CreateWindowExW(0, L"BUTTON", L"&Adopt", WS_CHILD | WS_VISIBLE | WS_TABSTOP, 10, 200, 100, 28, window,
                        (HMENU)ID_ADOPT, instance, nullptr);
        CreateWindowExW(0, L"BUTTON", L"&Dialog", WS_CHILD | WS_VISIBLE | WS_TABSTOP, 120, 200, 100, 28, window,
                        (HMENU)ID_DIALOG, instance, nullptr);
        say("CREATED %d %d %08lx\n", GetDlgCtrlID(a), GetDlgCtrlID(b), (unsigned long)GetSysColor(COLOR_WINDOW));
        return 0;
    }
    case WM_PAINT: {
        PAINTSTRUCT ps;
        HDC dc = BeginPaint(window, &ps);
        RECT r;
        GetClientRect(window, &r);
        FillRect(dc, &r, red);
        EndPaint(window, &ps);
        painted_once(0);
        return 0;
    }
    case WM_COMMAND:
        switch (LOWORD(wparam)) {
        case ID_ADOPT: {
            HWND old = SetParent(b, a);
            POINT p = position(b);
            say("ADOPTED %d %d %ld %ld\n", old == main_window, GetParent(b) == a, p.x, p.y);
            return 0;
        }
        case ID_DIALOG:
            say("DIALOG %d\n", (int)DialogBoxIndirectParamW(instance, dialog_template(), window, dialog_proc, 0));
            return 0;
        case IDCANCEL:
            say("CANCEL\n");
            DestroyWindow(window);
            return 0;
        }
        break;
    case WM_DESTROY:
        PostQuitMessage(0);
        return 0;
    }
    return DefWindowProcW(window, message, wparam, lparam);
}

int WINAPI wWinMain(HINSTANCE hinstance, HINSTANCE, PWSTR, int) {
    instance = hinstance;
    red = CreateSolidBrush(RGB(255, 0, 0));
    green = CreateSolidBrush(RGB(0, 255, 0));
    blue = CreateSolidBrush(RGB(0, 0, 255));
    yellow = CreateSolidBrush(RGB(255, 255, 0));
    magenta = CreateSolidBrush(RGB(255, 0, 255));
    cyan = CreateSolidBrush(RGB(0, 255, 255));
    WNDCLASSEXW wc = {sizeof wc};
    wc.lpfnWndProc = main_proc;
    wc.hInstance = instance;
    wc.lpszClassName = L"DjosFamily";
    RegisterClassExW(&wc);
    wc.lpfnWndProc = pane_proc;
    wc.lpszClassName = L"DjosPane";
    RegisterClassExW(&wc);
    HWND window = CreateWindowExW(0, L"DjosFamily", L"Family", WS_OVERLAPPEDWINDOW | WS_CLIPCHILDREN | WS_VISIBLE,
                                  CW_USEDEFAULT, CW_USEDEFAULT, 360, 320, nullptr, nullptr, instance, nullptr);
    MSG msg;
    while (GetMessageW(&msg, nullptr, 0, 0) > 0)
        if (!IsDialogMessageW(window, &msg)) {
            TranslateMessage(&msg);
            DispatchMessageW(&msg);
        }
    say("GONE %d %d\n", IsWindow(a), IsWindow(b));
    return 0;
}
