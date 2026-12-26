// A DLL linked for the GUI subsystem (/SUBSYSTEM:WINDOWS) that Lisp on DJOS calls through CFFI (D153;
// clc/clc-programs-win32-libraries.lisp test win32-gui-library, programs/win32-gui-library-test.lisp).  It runs in ring 3 in
// a Win32 process of its own, registers a window class with a procedure of its own, opens a window and pumps its
// messages with GetMessage and PeekMessage, sets a timer, draws in a memory DC, enumerates and finds windows with
// a Lisp callback, asks a question with MessageBox, and takes its window and class down again.  Built by build.bat
// as guilib.dll.
#include <windows.h>

#define EXPORT extern "C" __declspec(dllexport)

static HINSTANCE self;
static int created = 0, painted = 0, ticks = 0;
static char text[256];

static LRESULT CALLBACK procedure(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_CREATE: created++; return 0;
    case WM_USER: return (LRESULT)(wparam * 2 + lparam);
    case WM_TIMER:
        if (++ticks == 3) KillTimer(window, wparam);
        return 0;
    case WM_PAINT: {
        PAINTSTRUCT paint;
        BeginPaint(window, &paint);
        painted++;
        EndPaint(window, &paint);
        return 0;
    }
    case WM_DESTROY: PostQuitMessage(7); return 0;
    }
    return DefWindowProcW(window, message, wparam, lparam);
}

BOOL WINAPI DllMain(HINSTANCE instance, DWORD reason, LPVOID) {
    if (reason == DLL_PROCESS_ATTACH) self = instance;
    return TRUE;
}

// the subsystem in the DLL's own header, times 10, plus 1 for the DLL bit: 21 for a GUI DLL
EXPORT int subsystem() {
    BYTE *base = (BYTE *)self;
    IMAGE_NT_HEADERS *headers = (IMAGE_NT_HEADERS *)(base + ((IMAGE_DOS_HEADER *)base)->e_lfanew);
    return headers->OptionalHeader.Subsystem * 10 + ((headers->FileHeader.Characteristics & IMAGE_FILE_DLL) ? 1 : 0);
}

static void widen(const char *from, wchar_t *to, int room) { MultiByteToWideChar(CP_UTF8, 0, from, -1, to, room); }

EXPORT HWND open_window(const char *title) {
    WNDCLASSW type = {};
    type.lpfnWndProc = procedure;
    type.hInstance = self;
    type.lpszClassName = L"DjosGuiLibrary";
    type.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1);
    type.hCursor = LoadCursorW(nullptr, (LPCWSTR)IDC_ARROW);
    if (!RegisterClassW(&type)) return nullptr;
    wchar_t wide[128];
    widen(title, wide, 128);
    return CreateWindowExW(0, L"DjosGuiLibrary", wide, WS_OVERLAPPEDWINDOW | WS_VISIBLE, 40, 40, 240, 120, nullptr, nullptr, self, nullptr);
}

EXPORT int created_count() { return created; }

EXPORT long long send_value(HWND window, int a, int b) { return (long long)SendMessageW(window, WM_USER, (WPARAM)a, (LPARAM)b); }

// three posted messages taken back without waiting: 1000 when PM_NOREMOVE (filtered to WM_APP: Windows posts
// messages of its own to a new window) left the first in the queue, plus their wparams in the order they came (123);
// WM_PAINT and anything else dispatched on the way
EXPORT int pump(HWND window) {
    for (int i = 1; i <= 3; i++) PostMessageW(window, WM_APP, (WPARAM)i, 0);
    MSG message;
    int result = 0;
    BOOL peeked = PeekMessageW(&message, window, WM_APP, WM_APP, PM_NOREMOVE);
    if (peeked && message.message == WM_APP && message.wParam == 1) result += 1000;
    int order = 0;
    while (PeekMessageW(&message, nullptr, 0, 0, PM_REMOVE)) {
        if (message.message == WM_APP) order = order * 10 + (int)message.wParam;
        else DispatchMessageW(&message);
    }
    return result + order;
}

EXPORT int painted_count() { return painted; }

// a 20 ms timer's WM_TIMER through GetMessage until the procedure has seen three and killed it
EXPORT int tick(HWND window) {
    ticks = 0;
    SetTimer(window, 5, 20, nullptr);
    MSG message;
    while (ticks < 3 && GetMessageW(&message, nullptr, 0, 0)) DispatchMessageW(&message);
    return ticks;
}

// an 8 by 8 bitmap in a memory DC: filled, one pixel set, two read back as COLORREFs, the fill's in the high half
EXPORT unsigned long long draw() {
    HDC screen = GetDC(nullptr);
    HDC dc = CreateCompatibleDC(screen);
    HBITMAP bitmap = CreateCompatibleBitmap(screen, 8, 8);
    HGDIOBJ old = SelectObject(dc, bitmap);
    RECT all = {0, 0, 8, 8};
    HBRUSH brush = CreateSolidBrush(RGB(10, 20, 30));
    FillRect(dc, &all, brush);
    SetPixel(dc, 3, 3, RGB(200, 100, 50));
    unsigned long long fill = GetPixel(dc, 1, 1), point = GetPixel(dc, 3, 3);
    SelectObject(dc, old);
    DeleteObject(brush);
    DeleteObject(bitmap);
    DeleteDC(dc);
    ReleaseDC(nullptr, screen);
    return (fill << 32) | point;
}

// EnumWindows with the caller's procedure, which may be a Lisp callback
EXPORT int each_window(WNDENUMPROC each, LPARAM context) { return EnumWindows(each, context); }

EXPORT const char *title_of(HWND window) {
    wchar_t wide[128];
    int n = GetWindowTextW(window, wide, 128);
    WideCharToMultiByte(CP_UTF8, 0, wide, n + 1, text, sizeof text, nullptr, nullptr);
    return text;
}

EXPORT HWND find(const char *title) {
    wchar_t wide[128];
    widen(title, wide, 128);
    return FindWindowW(L"DjosGuiLibrary", wide);
}

EXPORT int ask(HWND window, const char *question) {
    wchar_t wide[128];
    widen(question, wide, 128);
    return MessageBoxW(window, wide, L"Library asks", MB_YESNO | MB_ICONQUESTION);
}

// DestroyWindow's WM_DESTROY posts WM_QUIT 7, which GetMessage then returns once; the class unregistered, and a
// second time refused: OUT gets the quit's code, GetMessage's next answer to a posted message, UnregisterClass's two
// answers and the last error
EXPORT void close_window(HWND window, int *out) {
    DestroyWindow(window);
    MSG message;
    while (GetMessageW(&message, nullptr, 0, 0)) DispatchMessageW(&message);
    out[0] = (int)message.wParam;
    PostMessageW(nullptr, WM_APP, 9, 0);                 // the quit is gone: GetMessage sees this one
    out[1] = GetMessageW(&message, nullptr, 0, 0) ? (int)message.wParam : -1;
    out[2] = UnregisterClassW(L"DjosGuiLibrary", self);
    out[3] = UnregisterClassW(L"DjosGuiLibrary", self);
    out[4] = (int)GetLastError();
}
