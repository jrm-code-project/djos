/* subclass.c: PeekMessageA, UnregisterClassA, and SetWindowLongPtr(GWLP_WNDPROC) making a window narrow or wide.
   Prints one line for each case; DJOS must print what Windows does.

   cl:   cl /nologo /W4 /O2 /MT subclass.c /link user32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>

static WNDPROC before;

static LRESULT CALLBACK First(HWND hwnd, UINT message, WPARAM wParam, LPARAM lParam)
{
    if (message == WM_CHAR) printf("  first %x unicode %d\n", (unsigned)wParam, IsWindowUnicode(hwnd));
    return DefWindowProcW(hwnd, message, wParam, lParam);
}

static LRESULT CALLBACK SecondA(HWND hwnd, UINT message, WPARAM wParam, LPARAM lParam)
{
    if (message == WM_CHAR) printf("  second A %x unicode %d\n", (unsigned)wParam, IsWindowUnicode(hwnd));
    return CallWindowProcA(before, hwnd, message, wParam, lParam);
}

static LRESULT CALLBACK SecondW(HWND hwnd, UINT message, WPARAM wParam, LPARAM lParam)
{
    if (message == WM_CHAR) printf("  second W %x unicode %d\n", (unsigned)wParam, IsWindowUnicode(hwnd));
    return CallWindowProcW(before, hwnd, message, wParam, lParam);
}

static void send(const char *how, HWND hwnd, WPARAM code)
{
    MSG msg;
    printf("%s\n", how);
    PostMessageW(hwnd, WM_CHAR, code, 1);
    GetMessageW(&msg, hwnd, WM_CHAR, WM_CHAR);
    DispatchMessageW(&msg);
}

int main(void)
{
    WNDCLASSA a;
    WNDCLASSW w;
    HWND narrow, wide;
    MSG msg;
    int k;
    HINSTANCE instance = GetModuleHandleW(NULL);
    ZeroMemory(&a, sizeof a);
    a.lpfnWndProc = First; a.hInstance = instance; a.lpszClassName = "Narrow";
    ZeroMemory(&w, sizeof w);
    w.lpfnWndProc = First; w.hInstance = instance; w.lpszClassName = L"Wide";
    RegisterClassA(&a); RegisterClassW(&w);
    narrow = CreateWindowExA(0, "Narrow", "N", WS_OVERLAPPED, 0, 0, 200, 100, NULL, NULL, instance, NULL);
    wide = CreateWindowExW(0, L"Wide", L"W", WS_OVERLAPPED, 0, 0, 200, 100, NULL, NULL, instance, NULL);
    printf("UNICODE %d %d\n", IsWindowUnicode(narrow), IsWindowUnicode(wide));

    k = PeekMessageA(&msg, wide, WM_CHAR, WM_CHAR, PM_REMOVE);
    printf("PEEK none %d\n", k);
    PostMessageW(wide, WM_CHAR, 0x4E2D, 1);
    k = PeekMessageA(&msg, wide, WM_CHAR, WM_CHAR, PM_NOREMOVE);
    printf("PEEK A keep %d %x\n", k, (unsigned)msg.wParam);
    k = PeekMessageW(&msg, wide, WM_CHAR, WM_CHAR, PM_NOREMOVE);
    printf("PEEK W keep %d %x\n", k, (unsigned)msg.wParam);
    k = PeekMessageA(&msg, wide, WM_CHAR, WM_CHAR, PM_REMOVE);
    printf("PEEK A take %d %x\n", k, (unsigned)msg.wParam);
    k = PeekMessageA(&msg, wide, WM_CHAR, WM_CHAR, PM_REMOVE);
    printf("PEEK gone %d\n", k);

    send("wide", wide, 0x4E2D);
    before = (WNDPROC)SetWindowLongPtrA(wide, GWLP_WNDPROC, (LONG_PTR)SecondA);
    printf("SET A on wide, unicode %d\n", IsWindowUnicode(wide));
    send("wide, procedure set by A", wide, 0x4E2D);
    SetWindowLongPtrW(wide, GWLP_WNDPROC, (LONG_PTR)before);
    printf("RESTORED by W, unicode %d\n", IsWindowUnicode(wide));
    send("wide again", wide, 0x4E2D);
    before = (WNDPROC)SetWindowLongPtrW(narrow, GWLP_WNDPROC, (LONG_PTR)SecondW);
    printf("SET W on narrow, unicode %d\n", IsWindowUnicode(narrow));
    send("narrow, procedure set by W", narrow, 0x4E2D);
    SetWindowLongPtrA(narrow, GWLP_USERDATA, 5);
    printf("USERDATA by A, unicode %d\n", IsWindowUnicode(narrow));

    SetLastError(0);
    k = UnregisterClassA("Narrow", instance);
    printf("UNREGISTER with a window %d %lu\n", k, GetLastError());
    DestroyWindow(narrow); DestroyWindow(wide);
    k = UnregisterClassA("NARROW", instance);
    printf("UNREGISTER %d\n", k);
    SetLastError(0);
    k = UnregisterClassA("Narrow", instance);
    printf("UNREGISTER again %d %lu\n", k, GetLastError());
    k = UnregisterClassA("Wide", instance);
    printf("UNREGISTER wide by A %d\n", k);
    puts("SUBCLASS-END");
    return 0;
}
