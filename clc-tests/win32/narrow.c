/* narrow.c: which text a window procedure gets, by how its class was registered (RegisterClassA or W) and which
   function made the window or the message.  Prints one line for each case; DJOS must print what Windows does.

   cl:   cl /nologo /W4 /O2 /MT narrow.c /link user32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>
#include <string.h>
#include <wchar.h>

static int same_a(const char *s, const char *t) { return s && !strcmp(s, t); }
static int same_w(const wchar_t *s, const wchar_t *t) { return s && !wcscmp(s, t); }

static LRESULT CALLBACK NarrowProc(HWND hwnd, UINT message, WPARAM wParam, LPARAM lParam)
{
    if (message == WM_NCCREATE || message == WM_CREATE) {
        const CREATESTRUCTA *cs = (const CREATESTRUCTA *)lParam;
        printf("  narrow %04x name %d class %d\n", message, same_a(cs->lpszName, "Title"), same_a(cs->lpszClass, "Narrow"));
    }
    if (message == WM_CHAR)
        printf("  narrow char %x\n", (unsigned)wParam);
    return DefWindowProcA(hwnd, message, wParam, lParam);
}

static LRESULT CALLBACK WideProc(HWND hwnd, UINT message, WPARAM wParam, LPARAM lParam)
{
    if (message == WM_NCCREATE || message == WM_CREATE) {
        const CREATESTRUCTW *cs = (const CREATESTRUCTW *)lParam;
        printf("  wide %04x name %d class %d\n", message, same_w(cs->lpszName, L"Title"), same_w(cs->lpszClass, L"Wide"));
    }
    if (message == WM_CHAR)
        printf("  wide char %x\n", (unsigned)wParam);
    return DefWindowProcW(hwnd, message, wParam, lParam);
}

static void type(const char *how, HWND hwnd, WPARAM code, int narrow_loop)
{
    MSG msg;
    printf("%s\n", how);
    PostMessageW(hwnd, WM_CHAR, code, 1);
    if (narrow_loop) { GetMessageA(&msg, hwnd, WM_CHAR, WM_CHAR); printf("  got %x\n", (unsigned)msg.wParam); DispatchMessageA(&msg); }
    else { GetMessageW(&msg, hwnd, WM_CHAR, WM_CHAR); printf("  got %x\n", (unsigned)msg.wParam); DispatchMessageW(&msg); }
}

static void title(const char *how, HWND hwnd)
{
    char a[20] = "";
    wchar_t w[20] = L"";
    int na = GetWindowTextA(hwnd, a, 20), nw = GetWindowTextW(hwnd, w, 20);
    printf("%s %d %d %d %d\n", how, na, same_a(a, "Title"), nw, same_w(w, L"Title"));
}

int main(void)
{
    WNDCLASSA a;
    WNDCLASSW w;
    HWND windows[4];
    int k;
    ZeroMemory(&a, sizeof a);
    a.lpfnWndProc = NarrowProc; a.hInstance = GetModuleHandleW(NULL); a.lpszClassName = "Narrow";
    ZeroMemory(&w, sizeof w);
    w.lpfnWndProc = WideProc; w.hInstance = GetModuleHandleW(NULL); w.lpszClassName = L"Wide";
    printf("REGISTER %d %d\n", RegisterClassA(&a) != 0, RegisterClassW(&w) != 0);
    puts("A of narrow"); windows[0] = CreateWindowExA(0, "Narrow", "Title", WS_OVERLAPPED, 0, 0, 200, 100, NULL, NULL, a.hInstance, NULL);
    puts("W of narrow"); windows[1] = CreateWindowExW(0, L"NARROW", L"Title", WS_OVERLAPPED, 0, 0, 200, 100, NULL, NULL, a.hInstance, NULL);
    puts("A of wide"); windows[2] = CreateWindowExA(0, "Wide", "Title", WS_OVERLAPPED, 0, 0, 200, 100, NULL, NULL, a.hInstance, NULL);
    puts("W of wide"); windows[3] = CreateWindowExW(0, L"Wide", L"Title", WS_OVERLAPPED, 0, 0, 200, 100, NULL, NULL, a.hInstance, NULL);
    SetLastError(0);
    k = CreateWindowExA(0, "Missing", "Title", 0, 0, 0, 1, 1, NULL, NULL, a.hInstance, NULL) != NULL;
    printf("MISSING %d %lu\n", k, GetLastError());
    for (k = 0; k < 4; k++)
        title("TITLE", windows[k]);
    type("narrow window, narrow loop", windows[0], 'A', 1);
    type("narrow window, narrow loop, U+4E2D", windows[0], 0x4E2D, 1);
    type("narrow window, wide loop, U+4E2D", windows[0], 0x4E2D, 0);
    type("wide window, wide loop, U+4E2D", windows[3], 0x4E2D, 0);
    type("wide window, narrow loop", windows[3], 'A', 1);
    for (k = 0; k < 4; k++)
        DestroyWindow(windows[k]);
    puts("NARROW-END");
    return 0;
}
