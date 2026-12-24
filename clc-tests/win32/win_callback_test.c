/* win_callback_test.c: a minimal GDI program that tests user-mode callbacks, the system calling WndProc.

   cl:   cl /nologo /W4 /O2 /MT win_callback_test.c /link /SUBSYSTEM:WINDOWS user32.lib gdi32.lib
   tcc:  tcc -mwindows -o win_callback_test.exe win_callback_test.c

   The rectangle (20,20)-(220,120) is red; each left click switches it between red and blue.
   WndProc is entered both from inside CreateWindowExA (WM_CREATE) and from DispatchMessageA.
   Exit code: 0 after the window is closed, 1-3 if that step of the setup failed, 4 if GetMessageA did. */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>

#define INITIAL_STATE 0x1234            /* passed through CreateWindowExA's last argument */

static const char class_name[] = "DjosCallbackTest";
static int created;                     /* WM_CREATE saw the right argument */
static int toggled;                     /* 0: red, 1: blue */

static LRESULT CALLBACK WndProc(HWND hwnd, UINT message, WPARAM wParam, LPARAM lParam)
{
    switch (message) {
    case WM_CREATE: {
        const CREATESTRUCTA *cs = (const CREATESTRUCTA *)lParam;
        if ((INT_PTR)cs->lpCreateParams != INITIAL_STATE)
            return -1;                  /* CreateWindowExA then fails */
        created = 1;
        toggled = 0;
        return 0;
    }
    case WM_PAINT: {
        static const char red_text[] = "State: RED - click to toggle";
        static const char blue_text[] = "State: BLUE - click to toggle";
        PAINTSTRUCT ps;
        RECT box = { 20, 20, 220, 120 };
        HDC dc = BeginPaint(hwnd, &ps);
        HBRUSH brush = CreateSolidBrush(toggled ? RGB(0, 0, 255) : RGB(255, 0, 0));
        FillRect(dc, &box, brush);
        DeleteObject(brush);
        if (toggled)
            TextOutA(dc, 20, 140, blue_text, sizeof blue_text - 1);
        else
            TextOutA(dc, 20, 140, red_text, sizeof red_text - 1);
        EndPaint(hwnd, &ps);
        return 0;
    }
    case WM_LBUTTONDOWN:
        toggled = !toggled;
        InvalidateRect(hwnd, NULL, TRUE);
        return 0;
    case WM_DESTROY:
        PostQuitMessage(0);
        return 0;
    }
    return DefWindowProcA(hwnd, message, wParam, lParam);
}

int WINAPI WinMain(HINSTANCE instance, HINSTANCE previous, LPSTR command_line, int show)
{
    WNDCLASSEXA wc;
    HWND hwnd;
    MSG msg;
    BOOL got;

    (void)previous;
    (void)command_line;

    ZeroMemory(&wc, sizeof wc);
    wc.cbSize = sizeof wc;
    wc.style = CS_HREDRAW | CS_VREDRAW;
    wc.lpfnWndProc = WndProc;
    wc.hInstance = instance;
    wc.hCursor = LoadCursorA(NULL, (LPCSTR)IDC_ARROW);
    wc.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1);
    wc.lpszClassName = class_name;
    if (!RegisterClassExA(&wc))
        return 1;

    hwnd = CreateWindowExA(0, class_name, "DJOS callback test", WS_OVERLAPPEDWINDOW,
                           CW_USEDEFAULT, CW_USEDEFAULT, 400, 240,
                           NULL, NULL, instance, (LPVOID)(INT_PTR)INITIAL_STATE);
    if (!hwnd)
        return 2;
    if (!created)                       /* a window, but WndProc was never called for WM_CREATE */
        return 3;

    ShowWindow(hwnd, show);
    UpdateWindow(hwnd);

    while ((got = GetMessageA(&msg, NULL, 0, 0)) != 0) {
        if (got == -1)
            return 4;
        TranslateMessage(&msg);
        DispatchMessageA(&msg);
    }
    return (int)msg.wParam;
}
