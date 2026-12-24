/* raise.c: the order of a thread's top-level windows, which SetFocus and the like change by activating one, and a combo
   box's list, which is a window over the others, whose coming and going has nothing painted.  Prints one line for each step;
   DJOS must print what Windows 11 does.

   cl:   cl /nologo /W4 /O2 /MT raise.c /link user32.lib gdi32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>

static HWND a, b, c, owned, edit, combo;
static int paints[4], changes[3];

static const char *name(HWND h)
{
    return h == NULL ? "none" : h == a ? "a" : h == b ? "b" : h == c ? "c" : h == owned ? "owned" : h == edit ? "edit" : h == combo ? "combo" : "other";
}

static LRESULT CALLBACK Proc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    if (m == WM_PAINT) {
        PAINTSTRUCT ps; RECT r; HDC dc = BeginPaint(h, &ps);
        GetClientRect(h, &r); FillRect(dc, &r, (HBRUSH)GetStockObject(h == a ? BLACK_BRUSH : WHITE_BRUSH));
        EndPaint(h, &ps);
        paints[h == a ? 0 : h == b ? 1 : h == c ? 2 : 3]++;
        return 0;
    }
    if (m == WM_COMMAND && (HWND)l == combo) {
        if (HIWORD(w) == CBN_DROPDOWN) changes[0]++;
        if (HIWORD(w) == CBN_CLOSEUP) changes[1]++;
        if (HIWORD(w) == CBN_SELCHANGE) changes[2]++;
    }
    return DefWindowProcW(h, m, w, l);
}

static BOOL CALLBACK list(HWND h, LPARAM l)
{
    (void)l;
    if (IsWindowVisible(h) && (h == a || h == b || h == c || h == owned)) printf(" %s", name(h));
    return TRUE;
}

static void step(const char *what)
{
    MSG msg; int k, quiet = 0;
    while (quiet < 5) {
        if (PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE)) { DispatchMessageW(&msg); quiet = 0; }
        else { Sleep(10); quiet++; }
    }
    printf("%s:", what);
    EnumWindows(list, 0);
    printf(", focus %s, paints", name(GetFocus()));
    for (k = 0; k < 4; k++) printf(" %d", paints[k]);
    puts("");
    ZeroMemory(paints, sizeof paints);
}

static void state(const char *what)
{
    HDC dc = GetDC(a); RECT r;
    GetWindowRect(combo, &r);
    printf("%s: down %d, dropdown %d closeup %d change %d, pixel %06lx, size %s\n", what, (int)SendMessageW(combo, CB_GETDROPPEDSTATE, 0, 0),
           changes[0], changes[1], changes[2], GetPixel(dc, 50, 60), r.bottom - r.top < 40 ? "field" : "list");
    ReleaseDC(a, dc);
    ZeroMemory(changes, sizeof changes);
}

static HWND make(const WCHAR *klass, DWORD style, int x, int y, int w, int h, HWND parent)
{
    return CreateWindowExW(0, klass, L"", style, x, y, w, h, parent, NULL, GetModuleHandleW(NULL), NULL);
}

/* A window below another and a list longer than its window, for DJOS's test to click on: the step is the title. */
static int longlist(void)
{
    MSG msg; int k;
    b = make(L"Raise", WS_POPUP | WS_VISIBLE, 60, 80, 100, 50, NULL);
    a = make(L"Raise", WS_POPUP | WS_VISIBLE | WS_CLIPCHILDREN, 100, 100, 200, 60, NULL);
    step("two"); SetWindowTextW(a, L"click");
    while (GetFocus() != b && GetMessageW(&msg, NULL, 0, 0) > 0) { TranslateMessage(&msg); DispatchMessageW(&msg); }
    step("clicked"); SetFocus(a);
    combo = make(L"COMBOBOX", WS_CHILD | WS_VISIBLE | CBS_DROPDOWNLIST, 20, 20, 100, 200, a);
    for (k = 0; k < 6; k++) SendMessageW(combo, CB_ADDSTRING, 0, (LPARAM)L"item");
    step("made");
    SetFocus(combo); SendMessageW(combo, CB_SHOWDROPDOWN, TRUE, 0); step("down");
    SetWindowTextW(a, L"down");
    while (!changes[1] && GetMessageW(&msg, NULL, 0, 0) > 0) { TranslateMessage(&msg); DispatchMessageW(&msg); }
    printf("chosen %d\n", (int)SendMessageW(combo, CB_GETCURSEL, 0, 0)); step("up"); state("up");
    DestroyWindow(a); DestroyWindow(b);
    return 0;
}

int main(int argc, char **argv)
{
    WNDCLASSW w; HWND before; int k;
    setvbuf(stdout, NULL, _IONBF, 0);
    ZeroMemory(&w, sizeof w); w.lpfnWndProc = Proc; w.hInstance = GetModuleHandleW(NULL); w.lpszClassName = L"Raise";
    w.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1); RegisterClassW(&w);
    if (argc > 1) return (void)argv, longlist();
    a = make(L"Raise", WS_POPUP | WS_VISIBLE | WS_CLIPCHILDREN, 100, 100, 200, 160, NULL);
    b = make(L"Raise", WS_POPUP | WS_VISIBLE, 120, 120, 200, 160, NULL);
    c = make(L"Raise", WS_POPUP | WS_VISIBLE, 140, 140, 200, 160, NULL);
    edit = make(L"EDIT", WS_CHILD | WS_VISIBLE, 10, 10, 50, 20, b);
    step("made");
    before = SetFocus(a); printf("was %s\n", name(before)); step("focus a");
    before = SetFocus(edit); printf("was %s\n", name(before)); step("focus edit");
    before = SetFocus(b); printf("was %s\n", name(before)); step("focus b");
    ShowWindow(c, SW_HIDE); step("c hidden"); ShowWindow(c, SW_SHOWNA); step("c shown inactive");
    ShowWindow(a, SW_HIDE); step("a hidden"); ShowWindow(a, SW_SHOW); step("a shown");
    ShowWindow(c, SW_SHOW); step("c shown again");
    BringWindowToTop(b); step("b to the top");
    before = SetActiveWindow(a); printf("was %s, active %s\n", name(before), name(GetActiveWindow())); step("a active");
    SetForegroundWindow(c); step("c foreground");
    owned = make(L"Raise", WS_POPUP | WS_VISIBLE, 160, 160, 100, 80, a); step("owned made");
    SetFocus(b); step("focus b");
    SetFocus(a); step("focus owner");
    SetFocus(c); step("focus c");
    SetFocus(owned); step("focus owned");
    SetFocus(a); step("focus owner again");
    EnableWindow(b, FALSE); before = SetFocus(b); printf("disabled %s\n", name(before)); step("focus disabled"); EnableWindow(b, TRUE);
    DestroyWindow(owned); owned = NULL; step("owned gone");
    SetWindowPos(b, HWND_TOP, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE | SWP_NOACTIVATE); step("b on top");
    SetWindowPos(b, HWND_BOTTOM, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE | SWP_NOACTIVATE); step("b at the bottom");
    SetWindowPos(b, a, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE | SWP_NOACTIVATE); step("b under a");
    SetWindowPos(c, HWND_TOP, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE); step("c on top and active");
    SetWindowPos(b, NULL, 125, 125, 0, 0, SWP_NOSIZE | SWP_NOZORDER); step("b moved");
    SetWindowPos(a, b, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE); step("a under b");
    SetWindowPos(a, HWND_BOTTOM, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE); step("a at the bottom");
    ShowWindow(c, SW_HIDE); step("active hidden"); ShowWindow(c, SW_SHOWNOACTIVATE); step("c shown inactive");
    SetWindowPos(c, NULL, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE | SWP_NOZORDER | SWP_NOACTIVATE | SWP_HIDEWINDOW); step("c hidden");
    SetWindowPos(c, NULL, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE | SWP_NOZORDER | SWP_NOACTIVATE | SWP_SHOWWINDOW); step("c shown");

    puts("combo"); SetFocus(c); SetFocus(b);
    SetFocus(a);
    combo = make(L"COMBOBOX", WS_CHILD | WS_VISIBLE | CBS_DROPDOWNLIST, 20, 20, 100, 200, a);
    for (k = 0; k < 6; k++) SendMessageW(combo, CB_ADDSTRING, 0, (LPARAM)L"item");
    step("made"); state("made");
    SendMessageW(combo, CB_SHOWDROPDOWN, TRUE, 0); step("down"); state("down");
    SendMessageW(combo, CB_SETCURSEL, 3, 0); step("selected"); state("selected");
    SendMessageW(combo, CB_SHOWDROPDOWN, FALSE, 0); step("up"); state("up");
    SendMessageW(combo, CB_SHOWDROPDOWN, TRUE, 0); step("down"); state("down");
    MoveWindow(a, 60, 60, 200, 160, TRUE); step("moved"); state("moved");
    SetFocus(combo); SendMessageW(combo, CB_SHOWDROPDOWN, TRUE, 0); step("down with focus"); state("down");
    SetFocus(b); step("focus b"); state("focus lost");
    SendMessageW(combo, CB_SHOWDROPDOWN, TRUE, 0); step("down"); state("down");
    ShowWindow(combo, SW_HIDE); step("combo hidden"); state("combo hidden");
    ShowWindow(combo, SW_SHOWNA); SendMessageW(combo, CB_SHOWDROPDOWN, TRUE, 0); step("down");
    DestroyWindow(combo); step("combo gone");
    DestroyWindow(a); DestroyWindow(b); DestroyWindow(c);
    puts("RAISE-END");
    return 0;
}
